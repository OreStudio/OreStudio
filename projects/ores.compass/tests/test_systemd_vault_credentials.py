"""Tests for the vault material a generated unit is given.

The unit is the only place that says which consumer a process proves itself to
be, so these cases hold that a unit which holds a database states its password,
a unit which holds none states the consumer alone, and a checkout that never
provisioned anything states neither.

Run::

    python3 -m pytest projects/ores.compass/tests/test_systemd_vault_credentials.py
"""
import sys
from pathlib import Path

sys.path.insert(0, str(Path(__file__).resolve().parents[1] / "src"))

import systemd_generate  # noqa: E402

PASSWORD = "services/refdata_service_password"


def place_keys(keys_dir: Path, stem: str):
    """The three files a provisioning run leaves for one consumer."""
    keys_dir.mkdir(parents=True, exist_ok=True)
    (keys_dir / "vault.transport.pub").write_bytes(b"t" * 32)
    (keys_dir / f"{stem}.vault.key").write_bytes(b"k" * 32)


def lines(unit, checkout_root):
    return systemd_generate._vault_credential_lines(unit, str(checkout_root))


def service_unit(**overrides):
    unit = {
        "service_name": "ores.refdata.service",
        "psql_var": "refdata_service",
        "email": "refdata_service@system.ores",
        "vault_consumer": "",
    }
    unit.update(overrides)
    return unit


def test_a_unit_with_a_database_states_its_consumer_and_its_password(tmp_path):
    place_keys(tmp_path / "build" / "keys", "refdata_service")

    credentials, environment = lines(service_unit(), tmp_path)

    assert "LoadCredential=vault-consumer.key:" in credentials
    assert "LoadCredential=vault-transport.pub:" in credentials
    assert environment == ("Environment=ORES_VAULT_CONSUMER=refdata_service@system.ores\n"
                           f"Environment=ORES_VAULT_PASSWORD_SECRET={PASSWORD}\n")


def test_a_unit_with_no_database_states_only_the_consumer_it_runs_as(tmp_path):
    place_keys(tmp_path / "build" / "keys", "marketdata_official")
    unit = service_unit(psql_var="", email="marketdata_service@system.ores",
                        vault_consumer="marketdata_official")

    credentials, environment = lines(unit, tmp_path)

    # Its key pair is filed under the consumer, not under a role it does not
    # hold, and there is no password to name.
    assert "marketdata_official.vault.key" in credentials
    assert environment == "Environment=ORES_VAULT_CONSUMER=marketdata_official\n"


def test_a_unit_whose_key_pair_was_not_placed_states_nothing(tmp_path):
    credentials, environment = lines(service_unit(), tmp_path)

    # A checkout that never provisioned anything starts from its environment
    # file exactly as before.
    assert credentials == ""
    assert environment == ""


def test_a_unit_that_cannot_ask_the_vault_reads_the_password_placed_for_it(tmp_path):
    keys = tmp_path / "build" / "keys"
    keys.mkdir(parents=True)
    (keys / "iam_service.db-password").write_text("from-the-file", encoding="utf-8")

    credentials, environment = lines(
        service_unit(psql_var="iam_service", email="iam_service@system.ores"), tmp_path)

    assert "LoadCredential=db-password:" in credentials
    assert environment == ""
