"""Tests for the vault's provisioning document: what the deployment states.

Run::

    python3 -m pytest projects/ores.compass/tests/test_vault_provision.py
"""
import base64
import sys
from pathlib import Path

sys.path.insert(0, str(Path(__file__).resolve().parents[1] / "src"))

import vault_provision  # noqa: E402

KEY_LEN = 32

IAM = {
    "name": "ores.iam.service",
    "psql_var": "iam_service",
    "env_key": "IAM_SERVICE",
    "email": "iam_service@system.ores",
}
REFDATA = {
    "name": "ores.refdata.service",
    "psql_var": "refdata_service",
    "env_key": "REFDATA_SERVICE",
    "email": "refdata_service@system.ores",
}
DQ = {
    "name": "ores.dq.service",
    "psql_var": "dq_service",
    "env_key": "DQ_SERVICE",
    "email": "dq_service@system.ores",
}
VAULT = {
    "name": "ores.vault.service",
    "psql_var": "vault_service",
    "env_key": "VAULT_SERVICE",
    "email": "vault_service@system.ores",
}
# The adapter that reads the public publishers holds no database. It still is a
# consumer, because a publisher's key is sealed to the account it acts for.
OFFICIAL = {
    "name": "ores.marketdata.official",
    "email": "marketdata_service@system.ores",
    "vault_consumer": "marketdata_official",
}


def build(services, tmp_path, environment="development", placed_dir=None):
    """The document for @p services, with the keys and the store kept apart.

    A caller that names no store reads the same directory for both, which is
    what a checkout with nothing configured does; a caller that names one is
    exercising the separation."""
    return vault_provision.build_document(services, tmp_path,
                                          placed_dir or tmp_path,
                                          announce=lambda _: None,
                                          environment=environment)


def test_one_consumer_and_one_secret_per_resolving_service(tmp_path):
    document, roles = build([REFDATA, DQ], tmp_path)

    _, refdata_public = vault_provision.consumer_key_paths(tmp_path, "refdata_service")
    assert document["consumers"][0] == {
        "name": "refdata_service@system.ores",
        "actor": "refdata_service@system.ores",
        "public_key": base64.b64encode(refdata_public.read_bytes()).decode("ascii"),
    }
    assert [c["name"] for c in document["consumers"]] == [
        "refdata_service@system.ores",
        "dq_service@system.ores",
    ]
    assert [r["psql_var"] for r in roles] == ["refdata_service", "dq_service"]
    assert [s["name"] for s in document["secrets"]] == [
        "services/refdata_service_password",
        "services/dq_service_password",
    ]
    assert [s["owner"] for s in document["secrets"]] == [
        "refdata_service@system.ores",
        "dq_service@system.ores",
    ]


def test_each_consumer_carries_a_public_key_of_the_length_the_box_takes(tmp_path):
    document, _ = build([REFDATA], tmp_path)

    raw = base64.b64decode(document["consumers"][0]["public_key"])

    assert len(raw) == KEY_LEN


def test_each_role_is_given_the_value_its_secret_holds(tmp_path):
    document, roles = build([REFDATA, DQ], tmp_path)

    assert [r["value"] for r in roles] == [s["value"] for s in document["secrets"]]
    assert [r["user"] for r in roles] == [
        "{ORES_REFDATA_SERVICE_DB_USER}",
        "{ORES_DQ_SERVICE_DB_USER}",
    ]
    assert all(len(r["value"]) >= 32 for r in roles)


def test_a_run_invents_a_new_password_every_time(tmp_path):
    first, _ = build([REFDATA], tmp_path)
    second, _ = build([REFDATA], tmp_path)

    assert first["secrets"][0]["value"] != second["secrets"][0]["value"]


def test_each_secret_says_what_it_is_for_a_person_to_read(tmp_path):
    document, _ = build([REFDATA], tmp_path)

    # A name says where a secret lives, and a label says what it is and never
    # repeats the path: every provisioned value is a database password, and the
    # path already names the service it belongs to.
    assert document["secrets"][0]["name"] == "services/refdata_service_password"
    assert document["secrets"][0]["labels"] == {
        "kind": "database",
        "environment": "development",
    }


def test_a_secret_is_named_by_a_path(tmp_path):
    document, _ = build([REFDATA], tmp_path, environment="staging")

    # One folder and the key under it: a screen walks a folder at a time, and a
    # namespace three levels deep turns a list into a walk.
    name = document["secrets"][0]["name"]
    assert name.split("/") == ["services", "refdata_service_password"]
    assert document["secrets"][0]["labels"]["environment"] == "staging"


def test_the_two_that_cannot_ask_are_roles_but_not_secrets(tmp_path):
    document, roles = build([IAM, REFDATA, VAULT], tmp_path)

    assert [c["name"] for c in document["consumers"]] == ["refdata_service@system.ores"]
    assert [s["name"] for s in document["secrets"]] == ["services/refdata_service_password"]
    # Their value is written where the unit reads it, by the caller, and never
    # becomes a vault entry they could not ask for.
    assert [r["psql_var"] for r in roles] == [
        "iam_service", "refdata_service", "vault_service"]
    assert not (tmp_path / "iam_service.vault.key").exists()
    assert not (tmp_path / "vault_service.vault.key").exists()


def test_a_key_pair_is_written_once_and_identifies_the_consumer(tmp_path):
    private, public = vault_provision.consumer_key_paths(tmp_path, "refdata_service")

    first, _ = build([REFDATA], tmp_path)
    before = private.read_bytes()

    second, _ = build([REFDATA], tmp_path)

    assert private.read_bytes() == before
    assert first["consumers"] == second["consumers"]
    assert private.stat().st_mode & 0o777 == 0o600
    assert public.stat().st_mode & 0o777 == 0o644
    assert len(private.read_bytes()) == KEY_LEN


def test_a_unit_that_holds_no_database_is_a_consumer_and_nothing_else(tmp_path):
    document, roles = build([OFFICIAL], tmp_path)

    assert [c["name"] for c in document["consumers"]] == ["marketdata_official"]
    # The account it acts for owns the publisher keys, so the unit proves itself
    # under a name of its own and the vault answers what that account owns.
    assert document["consumers"][0]["actor"] == "marketdata_service@system.ores"
    assert document["secrets"] == []
    assert roles == []

    private, public = vault_provision.consumer_key_paths(tmp_path, "marketdata_official")
    assert private.exists() and public.exists()
    assert len(base64.b64decode(document["consumers"][0]["public_key"])) == KEY_LEN


def test_a_unit_the_registry_does_not_name_is_left_alone(tmp_path):
    document, roles = build([{"name": "ores.telemetry"}], tmp_path)

    assert document == {"consumers": [], "secrets": []}
    assert roles == []


def place_publisher_key(keys_dir: Path, name: str, value: str) -> Path:
    directory = keys_dir / vault_provision.PUBLISHER_KEY_DIRECTORY
    directory.mkdir(parents=True, exist_ok=True)
    path = directory / name
    path.write_text(value + "\n", encoding="utf-8")
    path.chmod(0o600)
    return path


PUBLISHING = {
    "name": "ores.marketdata.official",
    "email": "marketdata_service@system.ores",
    "vault_consumer": "marketdata_official",
    "publisher_keys": "banxico_api_key, riksbank_api_key",
}


def test_a_publisher_key_a_person_placed_is_stored_for_the_account(tmp_path):
    store = tmp_path / "store"
    place_publisher_key(store, "banxico_api_key", "issued-token")

    document, _ = build([PUBLISHING], tmp_path, placed_dir=store)

    stored = {s["name"]: s for s in document["secrets"]}
    assert stored["publishers/banxico_api_key"]["value"] == "issued-token"
    assert stored["publishers/banxico_api_key"]["owner"] == "marketdata_service@system.ores"
    assert stored["publishers/banxico_api_key"]["labels"] == {"kind": "api_key"}


HTTP_GATEWAY = {
    "name": "ores.http.server",
    "email": "http_user@system.ores",
    "vault_consumer": "http_gateway",
    "placed_secrets": "identity_providers",
}


def test_the_placed_folders_are_read_from_the_store_not_the_keys_directory(tmp_path):
    """One copy of a secret serves every checkout.

    The provider's secret is in the store a person fills and not under the
    checkout's keys, which is the whole point of stating the two separately."""
    store = tmp_path / "store"
    (store / "identity_providers").mkdir(parents=True)
    (store / "identity_providers" / "google").write_text("issued-by-google")
    keys = tmp_path / "keys"
    keys.mkdir()
    said = []

    document, _ = vault_provision.build_document(
        [HTTP_GATEWAY], keys, store, announce=said.append)

    placed = [s for s in document["secrets"]
              if s["name"] == "identity_providers/google"]
    assert len(placed) == 1
    assert placed[0]["value"] == "issued-by-google"
    assert not (keys / "identity_providers").exists()


def test_the_store_is_chosen_by_the_flag_then_the_environment(tmp_path, monkeypatch):
    """The four steps of the resolution, in the order they win.

    A flag beats the variable, the variable beats the convention, and a checkout
    with none of the three reads its own keys."""
    monkeypatch.setenv("HOME", str(tmp_path))
    keys = tmp_path / "keys"
    store = tmp_path / "store"
    home = tmp_path / ".config" / "ores" / "secrets"

    assert vault_provision.placed_directory(str(store), str(home), keys) == store
    assert vault_provision.placed_directory(None, str(home), keys) == home
    assert vault_provision.placed_directory(None, "", keys) == keys

    home.mkdir(parents=True)
    assert vault_provision.placed_directory(None, "", keys) == home


def test_the_store_defaults_to_the_persons_config_home(tmp_path, monkeypatch):
    """A checkout that states nothing reads the person's store when it exists.

    The directory is a convention rather than a setting, so a new environment
    gets the pattern by having it, and a checkout with neither keeps reading
    the folders under its own keys."""
    monkeypatch.setenv("HOME", str(tmp_path))
    assert vault_provision.default_placed_secrets_dir() is None

    store = tmp_path / ".config" / "ores" / "secrets"
    store.mkdir(parents=True)
    assert vault_provision.default_placed_secrets_dir() == store


def test_a_declared_key_with_no_file_is_named_rather_than_invented(tmp_path):
    store = tmp_path / "store"
    place_publisher_key(store, "banxico_api_key", "issued-token")
    said = []
    document, _ = vault_provision.build_document([PUBLISHING], tmp_path, store,
                                                 announce=said.append)

    # The Riksbank's key was never placed, so the run says so: a deployment that
    # stored a made-up value would read the publisher with a key that is wrong.
    assert [s["name"] for s in document["secrets"]] == ["publishers/banxico_api_key"]
    assert any("riksbank_api_key" in line and "no file" in line for line in said)


MISSING = ["boe\thttps://www.bankofengland.co.uk/legal", "ecb\thttps://www.ecb.europa.eu/"]


def test_a_database_awaiting_its_bootstrap_asks_for_no_manual_acceptance():
    lines, warns = vault_provision.acceptance_advice(MISSING, awaiting_bootstrap=True)

    text = "\n".join(lines)
    assert not warns
    assert "2 publisher(s)" in text and "bootstrap setup" in text
    assert "accept-provider-terms" not in text and "accept-all" not in text


def test_a_bootstrapped_database_names_each_publisher_and_the_manual_route():
    lines, warns = vault_provision.acceptance_advice(MISSING, awaiting_bootstrap=False)

    text = "\n".join(lines)
    assert warns
    assert "boe" in text and "https://www.ecb.europa.eu/" in text
    assert "accept-provider-terms <publisher>" in text and "accept-all" in text


def test_nothing_missing_reports_every_publisher_accepted():
    lines, warns = vault_provision.acceptance_advice([], awaiting_bootstrap=True)

    assert not warns
    assert lines == ["  accepts every publisher whose terms are stated has accepted them"]


def answers(*replies):
    """A stand-in for psql that gives each query, in turn, a reply of (code, out, err)."""
    queue = list(replies)

    def run(argv, **_):
        code, out, err = queue.pop(0)
        return vault_provision.subprocess.CompletedProcess(argv, code, out, err)
    return run


def test_the_reader_sends_the_bootstrap_note_to_stdout(monkeypatch, capsys):
    monkeypatch.setattr(vault_provision.subprocess, "run",
                        answers((0, "\n".join(MISSING) + "\n", ""), (0, "True\n", "")))

    vault_provision.report_missing_acceptances({"ORES_TEST_DB_DATABASE": "db"})

    said = capsys.readouterr()
    assert "bootstrap setup" in said.out and said.err == ""


def test_an_unreadable_flag_is_named_and_the_manual_route_given(monkeypatch, capsys):
    monkeypatch.setattr(vault_provision.subprocess, "run",
                        answers((0, "\n".join(MISSING) + "\n", ""), (1, "", "no such table")))

    vault_provision.report_missing_acceptances({"ORES_TEST_DB_DATABASE": "db"})

    said = capsys.readouterr()
    assert "bootstrap flag could not be read: no such table" in said.err
    assert "accept-all" in said.err and said.out == ""


def _provider_store(document):
    """A placed store holding one provider document, for the loader to read."""
    import json
    import tempfile

    root = Path(tempfile.mkdtemp())
    definitions = root / "provider_definitions"
    definitions.mkdir()
    (definitions / f"{document['code']}.json").write_text(json.dumps(document))
    return root


def test_a_provider_definition_states_what_the_run_cannot_invent(tmp_path):
    """The client id names a client somebody registered, so it is stated and
    never made up; the fields the document may omit are derived."""
    definitions = tmp_path / "provider_definitions"
    definitions.mkdir()
    (definitions / "google.json").write_text(
        '{"code": "google", "tenant": "acme_corporation",'
        ' "issuer": "https://accounts.google.com", "client_id": "the-client"}')

    providers = vault_provision.load_provider_definitions(
        tmp_path, announce=lambda _: None)

    assert len(providers) == 1
    assert providers[0]["display_name"] == "Google"
    assert providers[0]["client_secret_ref"] == "identity_providers/google"
    assert providers[0]["scopes"] == "openid email profile"


def test_a_definition_without_a_client_id_is_named_rather_than_written(tmp_path):
    """A row with an empty client id is a door that refuses every person who
    tries it, so the run says which document is short and leaves it alone."""
    definitions = tmp_path / "provider_definitions"
    definitions.mkdir()
    (definitions / "google.json").write_text(
        '{"code": "google", "tenant": "acme_corporation",'
        ' "issuer": "https://accounts.google.com"}')
    said = []

    providers = vault_provision.load_provider_definitions(tmp_path, said.append)

    assert providers == []
    assert any("client_id" in line for line in said)


def test_a_provider_row_is_written_once_and_left_alone_afterwards(monkeypatch):
    """Provisioning puts the row back after a recreate and does not overwrite an
    administrator's edit on the next run."""
    statements = []
    answers = iter(["0", "1", "1"])

    def database(_env):
        def psql(*args):
            if args[:2] == ("-t", "-A"):
                return next(answers)
            statements.append(args[-1])
            return ""
        return psql

    monkeypatch.setattr(vault_provision, "database", database)
    provider = {"code": "google", "tenant": "acme_corporation",
                "display_name": "Google", "issuer": "https://accounts.google.com",
                "client_id": "the-client",
                "client_secret_ref": "identity_providers/google",
                "scopes": "openid email profile", "allowed_email_domains": ""}

    vault_provision.apply_providers({}, [provider], announce=lambda _: None)
    assert len(statements) == 1
    assert "'the-client'" in statements[0]
    assert "'identity_providers/google'" in statements[0]
    assert "ores_iam_identity_providers_tbl" in statements[0]

    vault_provision.apply_providers({}, [provider], announce=lambda _: None)
    assert len(statements) == 1, "an existing row is not rewritten"


def test_a_provider_row_for_a_tenant_the_deployment_lacks_is_named(monkeypatch):
    said = []

    def database(_env):
        def psql(*args):
            if args[:2] == ("-t", "-A"):
                return "0" if "identity_providers" in args[-1] else "0"
            raise AssertionError("nothing is written for a tenant that is not there")
        return psql

    monkeypatch.setattr(vault_provision, "database", database)
    vault_provision.apply_providers(
        {}, [{"code": "google", "tenant": "nobody", "display_name": "Google",
              "issuer": "https://accounts.google.com", "client_id": "c",
              "client_secret_ref": "identity_providers/google",
              "scopes": "openid email profile", "allowed_email_domains": ""}],
        said.append)

    assert any("no tenant nobody" in line for line in said)

def test_a_provider_naming_two_tenants_is_written_for_both(monkeypatch):
    """One client, offered by the demonstration tenant and by the system tenant,
    which is the one a browser reaches at localhost: a row per tenant, and the
    second is not skipped because the first exists."""
    written = []

    def database(_env):
        def psql(*args):
            if args[:2] == ("-t", "-A"):
                # No provider row yet for either tenant; both tenants exist.
                return "0" if "from ores_iam_identity_providers_tbl" in args[-1] else "1"
            written.append(args[-1])
            return ""
        return psql

    monkeypatch.setattr(vault_provision, "database", database)
    providers = vault_provision.load_provider_definitions(
        _provider_store({"code": "test", "tenant": ["acme_corporation", "system"],
                         "issuer": "http://127.0.0.1:20520",
                         "client_id": "test-client"}),
        announce=lambda _: None)

    vault_provision.apply_providers({}, providers, announce=lambda _: None)

    assert len(written) == 2
    assert all("ores_iam_identity_providers_tbl" in statement for statement in written)
