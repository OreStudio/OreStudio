"""Tests for the credentials a remote container deploy stages per service.

A container reads its keys from CREDENTIALS_DIRECTORY just as a systemd unit
does, so these cases hold that each service's directory carries the files under
the names the service reads, private to its owner, with the environment beside
it, and that a service whose material was never provisioned is given nothing.

Run::

    python3 -m pytest projects/ores.compass/tests/test_env_deploy_credentials.py
"""
import stat
import sys
from pathlib import Path

sys.path.insert(0, str(Path(__file__).resolve().parents[1] / "src"))

import env_deploy  # noqa: E402


def row(service_name, psql_var="", email="", vault_consumer="", password_secret=""):
    return {"service_name": service_name, "psql_var": psql_var, "email": email,
            "vault_consumer": vault_consumer, "password_secret": password_secret}


def place(keys, name, content):
    keys.mkdir(parents=True, exist_ok=True)
    (keys / name).write_text(content, encoding="utf-8")


def test_each_service_reads_its_keys_under_the_names_a_unit_is_given(tmp_path):
    keys = tmp_path / "keys"
    place(keys, "vault.transport.pub", "transport-public")
    place(keys, "refdata_service.vault.key", "refdata-private")
    place(keys, "vault.transport.key", "transport-private")
    place(keys, "vault.kek.1", "kek-one")
    place(keys, "vault.kek.version", "1")
    place(keys, "vault_service.db-password", "vault-password")
    defs = [
        row("ores.refdata.service", psql_var="refdata_service",
            email="refdata_service@system.ores"),
        row("ores.vault.service", psql_var="vault_service",
            email="vault_service@system.ores"),
    ]
    stage = tmp_path / "stage"

    staged = env_deploy._stage_credentials(defs, keys, stage)

    assert staged == 2
    refdata = stage / "ores.refdata.service"
    assert (refdata / "vault-consumer.key").read_text() == "refdata-private"
    assert (refdata / "vault-transport.pub").read_text() == "transport-public"
    assert (stage / "ores.refdata.service.env").read_text() == (
        "ORES_VAULT_CONSUMER=refdata_service@system.ores\n"
        "ORES_VAULT_PASSWORD_SECRET=services/refdata_service_password\n")
    vault = stage / "ores.vault.service"
    assert sorted(p.name for p in vault.iterdir()) == [
        "db-password", "vault.kek.1", "vault.kek.version", "vault.transport.key"]
    assert (vault / "db-password").read_text() == "vault-password"
    # The vault cannot ask itself, so it reads a placed password and has no
    # consumer to name.
    assert not (stage / "ores.vault.service.env").exists()


def test_the_staged_keys_are_private_to_their_owner(tmp_path):
    keys = tmp_path / "keys"
    place(keys, "iam_service.db-password", "iam-password")
    stage = tmp_path / "stage"

    env_deploy._stage_credentials(
        [row("ores.iam.service", psql_var="iam_service", email="iam_service@system.ores")],
        keys, stage)

    for path in [stage, stage / "ores.iam.service",
                 stage / "ores.iam.service" / "db-password"]:
        assert stat.S_IMODE(path.stat().st_mode) & 0o077 == 0, path


def test_a_service_whose_material_was_never_provisioned_is_given_nothing(tmp_path):
    stage = tmp_path / "stage"
    place(stage, "ores.retired.service.env", "left over from an earlier run")

    staged = env_deploy._stage_credentials(
        [row("ores.refdata.service", psql_var="refdata_service",
             email="refdata_service@system.ores")],
        tmp_path / "keys", stage)

    assert staged == 0
    assert list(stage.iterdir()) == []
