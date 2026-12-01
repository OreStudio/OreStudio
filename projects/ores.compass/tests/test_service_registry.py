"""Tests for the service registry reader: the DB-access and deployment
aspects of projects/modeling/service_registry.org.

Run::

    python3 -m pytest projects/ores.compass/tests/test_service_registry.py
"""
import sys
from pathlib import Path

import pytest

REPO_ROOT = Path(__file__).resolve().parents[3]
sys.path.insert(0, str(REPO_ROOT / "projects/ores.compass/src"))

from service_registry import load_service_registry  # noqa: E402


@pytest.fixture(scope="module")
def services():
    return {s["name"]: s for s in load_service_registry(REPO_ROOT)}


def test_every_entry_has_the_deployment_aspect(services):
    for name, svc in services.items():
        assert isinstance(svc["replicas"], int), name
        assert isinstance(svc["enabled"], bool), name
        assert isinstance(svc["depends_on"], list), name
        assert isinstance(svc["extra_args"], list), name


def test_db_access_aspect_is_optional(services):
    # ores.iam.service has its own NATS-domain-service role.
    assert "psql_var" in services["ores.iam.service"]
    # ores.http.server/ores.compute.wrapper do not.
    for name in ("ores.http.server", "ores.compute.wrapper"):
        assert "psql_var" not in services[name], name


def test_compute_wrapper_has_five_replicas(services):
    assert services["ores.compute.wrapper"]["replicas"] == 5


def test_dependent_services_depend_on_iam(services):
    assert services["ores.iam.service"]["depends_on"] == []
    assert services["ores.refdata.service"]["depends_on"] == ["ores.iam.service"]


def test_extra_args_round_trip_multiple_flags(services):
    # The wrapper gained --package-dir when the engine packages moved to one
    # digest-named tree per host, and the expectation was not updated with it.
    assert services["ores.compute.wrapper"]["extra_args"] == [
        "--host-id {host_id}",
        "--tenant-id {tenant_id}",
        "--work-dir {work_dir}",
        "--package-dir ../run/packages",
        "--http-base-url http://localhost:{http_port}",
    ]


def test_no_stale_controller_entry(services):
    assert "controller" not in services
    assert "ores.controller.service" not in services


def test_twenty_two_fleet_processes(services):
    # ores.workspace.service went with the ores.workspace component, and the
    # official rates adapter, ores.marketdata.official, joined the fleet;
    # ores.vault.service joined it with the custody of ORE's secrets, so the
    # registry names twenty-two fleet processes. The test provider the suites
    # prove a sign-in through is in the registry and is not one of them: it
    # admits anyone who asks, so it is disabled and only an environment that
    # starts it runs it.
    enabled = [name for name, row in services.items() if row.get("enabled", True)]
    assert len(enabled) == 22
    assert "ores.test.provider" in services
    assert services["ores.test.provider"]["enabled"] is False


def test_storage_service_shares_the_http_server_storage_root(services):
    # The two processes are two front doors onto one set of objects, so they
    # have to be pointed at one tree; their defaults do not coincide.
    assert services["ores.storage.service"]["extra_args"] == ["--storage-dir ../storage"]
    assert "--storage-dir ../storage" in services["ores.http.server"]["extra_args"]


def test_node_service_carries_its_entry_point(services):
    node = services["ores.web.service"]
    assert node["runtime"] == "node"
    assert node["entry_point"] == "packages/bff/dist/main.js"


def test_db_grant_prefixes_still_round_trip(services):
    syn = services["ores.synthetic.service"]
    assert {"prefix": "ores_synthetic_"} in syn["dml_prefixes"]
    assert {"prefix": "ores_synthetic_publish_"} in syn["execute_prefixes"]
    # The reads the simulator needs, and no others: a prefix it does not use is
    # a grant it does not need. Naming the set rather than counting it makes the
    # failure say which prefix moved.
    assert {p["prefix"] for p in syn["select_prefixes"]} == {
        "ores_iam_",
        "ores_marketdata_",
        "ores_dq_",
        "ores_trading_",
        "ores_variability_",
        "ores_assets_",
        "ores_reporting_",
        "ores_scheduler_",
        "ores_compute_",
        "ores_telemetry_",
    }


def test_every_entry_says_what_it_does(services):
    """The services roster shows each service's summary, so none is blank."""
    for name, svc in services.items():
        assert svc.get("summary", "").strip(), name


def test_every_entry_has_a_display_name(services):
    """Service accounts and roster rows show this name, not the binary's."""
    for name, svc in services.items():
        assert svc.get("display_name", "").strip(), name
