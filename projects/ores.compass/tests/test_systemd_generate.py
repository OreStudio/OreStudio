"""
Tests for systemd_generate.py's TypeScript service rendering.

Run with:  python -m pytest projects/ores.compass/tests/test_systemd_generate.py -v
No live database or systemd access required: the renderer is a pure function.
"""

import sys
from pathlib import Path
from types import SimpleNamespace

# Allow importing from the src directory without installing the package.
sys.path.insert(0, str(Path(__file__).parent.parent / "src"))

import systemd_generate
import systemctl_bus

PRESET = "linux-clang-debug-make"
TARGET = "ores-eager-maxwell.target"


def _node_def():
    return {
        "service_name": "ores.web.service",
        "binary_name": "ores.web.service",
        "desired_replicas": 1,
        "enabled": True,
        "args_template": "",
        "runtime": "node",
        "entry_point": "packages/bff/dist/main.js",
    }


def _render(deps_on=()):
    return systemd_generate.render_node_unit(
        _node_def(), list(deps_on), "/checkout", "eager_maxwell", TARGET, PRESET)


class TestRenderNodeUnit:
    def test_runs_the_entry_point_from_the_component_directory(self):
        unit = _render()
        assert "Type=simple" in unit
        assert "WorkingDirectory=/checkout/projects/ores.web" in unit
        assert "/checkout/projects/ores.web/packages/bff/dist/main.js" in unit
        assert "EnvironmentFile=/checkout/.env" in unit

    def test_per_service_certificate_overrides_the_shared_one(self):
        unit = _render()
        assert ('export ORES_NATS_TLS_CERT='
                '"/checkout/build/keys/nats/ores.web.service.crt"') in unit
        assert ('export ORES_NATS_TLS_KEY='
                '"/checkout/build/keys/nats/ores.web.service.key"') in unit

    def test_the_node_unit_is_left_to_the_journal(self):
        """The fleet logs to the console and systemd captures it.

        Redirecting this unit to a file is what made ores.web the second of
        three logging mechanisms, so the absence of both lines is the point:
        systemd's own default is the journal."""
        unit = _render()
        assert "StandardOutput" not in unit
        assert "StandardError" not in unit
        assert "Type=simple" in unit

    def test_requires_nats_and_the_declared_dependencies(self):
        unit = _render(deps_on=["ores.iam.service"])
        assert ("Requires=nats-server-eager_maxwell.service "
                "ores.iam.service-eager_maxwell.service") in unit
        assert f"PartOf={TARGET}" in unit
        assert f"WantedBy={TARGET}" in unit


REPO = Path(__file__).resolve().parents[2]


def _provider_row(enabled=False):
    """The registry's own row for the test provider, as the generator reads it.

    The arguments are the registry's, not a fixture's: a test that states its
    own flag list proves the renderer against itself and not against the unit
    the fleet is handed."""
    return {"name": "ores.test.provider", "replicas": 1, "enabled": enabled,
            "runtime": "script",
            "entry_point": "build/scripts/test_oidc_provider.py",
            "extra_args": ["--port {provider_port}",
                           "--subject test-subject",
                           "--email person@example.com"]}


def _script_def(enabled=False):
    defs = systemd_generate.fetch_service_definitions([_provider_row(enabled)])
    return defs[0]


class TestRenderScriptUnit:
    def test_runs_the_entry_point_from_the_checkout_root(self):
        unit = systemd_generate.render_script_unit(
            _script_def(), [], "/checkout", "brave_hopper", TARGET)
        assert "Type=simple" in unit
        assert "WorkingDirectory=/checkout" in unit
        assert "EnvironmentFile=/checkout/.env" in unit
        assert f"PartOf={TARGET}" in unit

    def test_the_arguments_are_the_registry_s_own(self):
        """The ExecStart is the registry's three flags and nothing else.

        An interpreter refuses the logging and NATS flags the default template
        states, so the line is asserted whole: a later edit that adds one of
        them, or repeats a flag, changes it and fails here."""
        unit = systemd_generate.render_script_unit(
            _script_def(), [], "/checkout", "brave_hopper", TARGET)
        expected = (
            'ExecStart=/bin/sh -c \'exec "/usr/bin/python3" '
            '"/checkout/build/scripts/test_oidc_provider.py" '
            "--port ${ORES_TEST_OIDC_PORT} --subject test-subject "
            "--email person@example.com\'")
        lines = [line for line in unit.splitlines() if line.startswith("ExecStart=")]
        assert len(lines) == 1
        assert lines[0].replace(systemd_generate.shutil.which("python3"),
                                "/usr/bin/python3") == expected

    def test_a_script_that_nothing_feeds_states_no_ordering(self):
        """The provider speaks to no other unit, so it orders against none.

        The compiled and node units order against nats-server because they use
        the bus; a unit that does not should not claim it does."""
        unit = systemd_generate.render_script_unit(
            _script_def(), [], "/checkout", "brave_hopper", TARGET)
        assert "After=" not in unit
        assert "Requires=" not in unit

    def test_a_declared_dependency_is_ordered_against(self):
        unit = systemd_generate.render_script_unit(
            _script_def(), ["ores.iam.service"], "/checkout", "brave_hopper", TARGET)
        assert "After=ores.iam.service-brave_hopper.service" in unit
        assert "Requires=ores.iam.service-brave_hopper.service" in unit


class TestRenderTarget:
    def _defs(self, enabled):
        return systemd_generate.fetch_service_definitions([
            {"name": "ores.web.service", "replicas": 1, "enabled": True,
             "runtime": "node", "entry_point": "packages/bff/dist/main.js"},
            _provider_row(enabled)])

    def test_a_disabled_unit_is_generated_and_the_target_does_not_want_it(self):
        """The unit exists for an environment that asks for it; the fleet's
        target does not start it, which is what keeps an open door out of a
        deployment."""
        defs = self._defs(enabled=False)
        target = systemd_generate.render_target(defs, "brave_hopper")
        wants = [line for line in target.splitlines() if line.startswith("Wants=")][0]
        assert "ores.web.service" in wants
        assert "ores.test.provider" not in wants

    def test_an_enabled_unit_is_wanted(self):
        defs = self._defs(enabled=True)
        target = systemd_generate.render_target(defs, "brave_hopper")
        wants = [line for line in target.splitlines() if line.startswith("Wants=")][0]
        assert "ores.test.provider" in wants


class TestFetchServiceDefinitions:
    def test_native_is_the_default_runtime(self):
        defs = systemd_generate.fetch_service_definitions(
            [{"name": "ores.iam.service", "replicas": 1, "enabled": True}])
        assert defs[0]["runtime"] == "native"

    def test_node_runtime_and_entry_point_survive(self):
        defs = systemd_generate.fetch_service_definitions(
            [{"name": "ores.web.service", "replicas": 1, "enabled": True,
              "runtime": "node", "entry_point": "packages/bff/dist/main.js"}])
        assert defs[0]["runtime"] == "node"
        assert defs[0]["entry_point"] == "packages/bff/dist/main.js"


class TestTransportSelection:
    """Where the busctl choice comes from.

    compass reads .env into a dict and never writes os.environ, so a value
    that lives only in the file is invisible to use_busctl() unless it is
    handed over. These cases drive run() against a real env file, which is
    the only way to catch that; the transport global is reset around each."""

    def _selection(self, tmp_path, env_text, argv, monkeypatch):
        monkeypatch.delenv("ORES_USE_BUSCTL", raising=False)
        (tmp_path / ".env").write_text(env_text)
        systemctl_bus.set_use_busctl(None)
        try:
            systemd_generate.run(list(argv), tmp_path)
            return systemctl_bus.use_busctl()
        finally:
            systemctl_bus.set_use_busctl(None)

    def test_the_checkout_file_selects_the_bus(self, tmp_path, monkeypatch):
        assert self._selection(
            tmp_path, "ORES_USE_BUSCTL=1\n", ["deploy"], monkeypatch) is True

    def test_a_word_form_in_the_file_is_accepted(self, tmp_path, monkeypatch):
        assert self._selection(
            tmp_path, "ORES_USE_BUSCTL=yes\n", ["deploy"], monkeypatch) is True

    def test_the_file_saying_off_keeps_plain_systemctl(
            self, tmp_path, monkeypatch):
        assert self._selection(
            tmp_path, "ORES_USE_BUSCTL=0\n", ["deploy"], monkeypatch) is False

    def test_no_file_value_keeps_plain_systemctl(
            self, tmp_path, monkeypatch):
        assert self._selection(tmp_path, "", ["deploy"], monkeypatch) is False


class TestAdoptTransportSetting:
    """The handover itself, independent of any command's argument parsing."""

    def setup_method(self):
        systemctl_bus.set_use_busctl(None)

    def teardown_method(self):
        systemctl_bus.set_use_busctl(None)

    def test_a_true_file_value_turns_the_bus_on(self, monkeypatch):
        monkeypatch.delenv("ORES_USE_BUSCTL", raising=False)
        systemctl_bus.adopt_transport_setting({"ORES_USE_BUSCTL": "1"})
        assert systemctl_bus.use_busctl() is True

    def test_a_false_file_value_leaves_it_off(self, monkeypatch):
        monkeypatch.delenv("ORES_USE_BUSCTL", raising=False)
        systemctl_bus.adopt_transport_setting({"ORES_USE_BUSCTL": "0"})
        assert systemctl_bus.use_busctl() is False

    def test_a_missing_key_leaves_it_off(self, monkeypatch):
        monkeypatch.delenv("ORES_USE_BUSCTL", raising=False)
        systemctl_bus.adopt_transport_setting({})
        assert systemctl_bus.use_busctl() is False

    def test_the_environment_turns_it_on_with_no_file_value(self, monkeypatch):
        monkeypatch.setenv("ORES_USE_BUSCTL", "1")
        systemctl_bus.adopt_transport_setting({})
        assert systemctl_bus.use_busctl() is True

    def test_the_environment_turns_it_off_over_a_true_file_value(
            self, monkeypatch):
        monkeypatch.setenv("ORES_USE_BUSCTL", "0")
        systemctl_bus.adopt_transport_setting({"ORES_USE_BUSCTL": "1"})
        assert systemctl_bus.use_busctl() is False

    def test_an_empty_environment_value_is_no_opinion(self, monkeypatch):
        monkeypatch.setenv("ORES_USE_BUSCTL", "")
        systemctl_bus.adopt_transport_setting({"ORES_USE_BUSCTL": "1"})
        assert systemctl_bus.use_busctl() is True


class TestReloadSystemd:
    """A failed reload must not pass as a successful deploy.

    systemd never reads units it has not reloaded, so swallowing the failure
    left an undeployed fleet looking deployed."""

    @staticmethod
    def _result(returncode, stdout="", stderr=""):
        return SimpleNamespace(returncode=returncode, stdout=stdout,
                               stderr=stderr)

    def test_a_successful_reload_says_nothing(self, monkeypatch, capsys):
        monkeypatch.setattr(systemd_generate.systemctl_bus, "run",
                            lambda *a, **k: self._result(0))
        assert systemd_generate._reload_systemd() == 0
        assert capsys.readouterr().err == ""

    def test_a_failed_reload_reports_the_reason_and_fails(
            self, monkeypatch, capsys):
        monkeypatch.setattr(
            systemd_generate.systemctl_bus, "run",
            lambda *a, **k: self._result(
                1, stderr="Failed to connect to user scope bus\n"))
        assert systemd_generate._reload_systemd() == 1
        err = capsys.readouterr().err
        assert "did not reload" in err
        assert "Failed to connect to user scope bus" in err

    def test_a_failed_reload_without_busctl_points_at_the_sandbox(
            self, monkeypatch, capsys):
        monkeypatch.setattr(systemd_generate.systemctl_bus, "run",
                            lambda *a, **k: self._result(1, stderr="boom\n"))
        monkeypatch.setattr(systemd_generate.systemctl_bus, "use_busctl",
                            lambda: False)
        monkeypatch.setattr(systemd_generate.systemctl_bus, "sandbox_hint",
                            lambda: "  set ORES_USE_BUSCTL=1")
        assert systemd_generate._reload_systemd() == 1
        assert "set ORES_USE_BUSCTL=1" in capsys.readouterr().err

    def test_a_failed_reload_through_the_bus_omits_the_sandbox_hint(
            self, monkeypatch, capsys):
        monkeypatch.setattr(systemd_generate.systemctl_bus, "run",
                            lambda *a, **k: self._result(1, stderr="boom\n"))
        monkeypatch.setattr(systemd_generate.systemctl_bus, "use_busctl",
                            lambda: True)
        assert systemd_generate._reload_systemd() == 1
        assert "set ORES_USE_BUSCTL=1" not in capsys.readouterr().err


def _native_def(service_name="ores.marketdata.service", replicas=1):
    return {
        "service_name": service_name,
        "binary_name": service_name,
        "desired_replicas": replicas,
        "enabled": True,
        "args_template": "",
        "runtime": "native",
    }


def _fleet_units():
    wrapper = _native_def("ores.compute.wrapper", replicas=2)
    units = [
        systemd_generate.render_singleton_unit(
            _native_def(), [], "/checkout", "eager_maxwell", TARGET),
        _render(),
        systemd_generate.render_nats_unit(
            "/checkout", "eager_maxwell", TARGET, 4222),
        systemd_generate.render_quadlet_singleton_unit(
            _native_def(), [], "/checkout", "eager_maxwell", TARGET),
        systemd_generate.render_quadlet_nats_unit(
            "/checkout", "eager_maxwell", TARGET),
    ]
    units += [u for _, u in systemd_generate.render_wrapper_units(
        wrapper, [], "/checkout", "eager_maxwell", TARGET)]
    units += [u for _, u in systemd_generate.render_quadlet_wrapper_units(
        wrapper, [], "/checkout", "eager_maxwell", TARGET)]
    return units


def _service_section(unit):
    return unit.split("[Service]", 1)[1].split("\n[", 1)[0]


class TestFleetMemoryCap:
    """A leaking service must die alone in its own cgroup.

    Without a cap the kernel OOM killer waits until RAM and swap are both
    full, and the machine thrashes swap until it stops responding."""

    def test_every_fleet_unit_caps_memory_and_swap(self):
        for unit in _fleet_units():
            section = _service_section(unit)
            assert "MemoryMax=8G" in section, unit
            assert "MemorySwapMax=1G" in section, unit

    def test_no_fleet_unit_throttles_a_leak_short_of_the_kill(self):
        """MemoryHigh throttles a leak so hard that it never reaches
        MemoryMax: the service hangs instead of dying and restarting."""
        for unit in _fleet_units():
            assert "MemoryHigh" not in unit, unit

    def test_the_site_preview_unit_is_not_part_of_the_fleet_cap(self):
        unit = systemd_generate.render_site_unit("/checkout", "eager_maxwell", 8000)
        assert "MemoryMax" not in unit


class TestServiceLogFile:
    """The journal drops lines under load, so each process also writes a file."""

    def test_the_file_sink_is_on_unless_the_checkout_turns_it_off(self):
        assert systemd_generate.service_log_to_file({})
        assert systemd_generate.service_log_to_file({"ORES_SERVICE_LOG_TO_FILE": "true"})
        for off in ("0", "false", "No"):
            assert not systemd_generate.service_log_to_file(
                {"ORES_SERVICE_LOG_TO_FILE": off})

    def test_a_singleton_writes_its_file_under_publish_log(self):
        unit = systemd_generate.render_singleton_unit(
            _native_def(), [], "/checkout", "eager_maxwell", TARGET, log_to_file=True)
        assert ("--log-directory ../log --log-filename ores.marketdata.service.log"
                " --log-replica-index 0") in unit

    def test_each_wrapper_replica_writes_its_own_file(self):
        units = [u for _, u in systemd_generate.render_wrapper_units(
            _native_def("ores.compute.wrapper", replicas=2), [], "/checkout",
            "eager_maxwell", TARGET, log_to_file=True)]
        assert "--log-replica-index 1" in units[0]
        assert "--log-replica-index 2" in units[1]

    def test_only_the_first_wrapper_replica_is_given_the_opencl_device(self):
        device = "OpenCL/NVIDIA CUDA/NVIDIA GeForce RTX 2080 Ti"
        units = [u for _, u in systemd_generate.render_wrapper_units(
            _native_def("ores.compute.wrapper", replicas=2), [], "/checkout",
            "eager_maxwell", TARGET, opencl_device=device)]
        assert f'--opencl-device "{device}"' in units[0]
        assert "--opencl-device" not in units[1]

    def test_no_wrapper_replica_names_a_device_when_none_is_set(self):
        for _, unit in systemd_generate.render_wrapper_units(
                _native_def("ores.compute.wrapper", replicas=2), [], "/checkout",
                "eager_maxwell", TARGET):
            assert "--opencl-device" not in unit

    def test_no_file_sink_when_it_is_off(self):
        unit = systemd_generate.render_singleton_unit(
            _native_def(), [], "/checkout", "eager_maxwell", TARGET)
        assert "--log-directory" not in unit

    def test_quadlet_units_add_no_file_sink(self):
        unit = systemd_generate.render_quadlet_singleton_unit(
            _native_def(), [], "/checkout", "eager_maxwell", TARGET)
        assert "--log-directory" not in unit


class TestServiceLogToTelemetry:
    """The store is shared and pruned on a schedule, so it is off by default."""

    def test_the_store_sink_is_off_unless_the_checkout_turns_it_on(self):
        assert not systemd_generate.service_log_to_telemetry({})
        for on in ("1", "true", "Yes", "on"):
            assert systemd_generate.service_log_to_telemetry(
                {"ORES_SERVICE_LOG_TO_TELEMETRY": on})
        for off in ("0", "false", "no", ""):
            assert not systemd_generate.service_log_to_telemetry(
                {"ORES_SERVICE_LOG_TO_TELEMETRY": off})

    def test_a_singleton_publishes_when_the_checkout_asks(self):
        unit = systemd_generate.render_singleton_unit(
            _native_def(), [], "/checkout", "eager_maxwell", TARGET,
            log_to_telemetry=True)
        assert "--log-telemetry" in unit

    def test_no_store_sink_when_it_is_off(self):
        unit = systemd_generate.render_singleton_unit(
            _native_def(), [], "/checkout", "eager_maxwell", TARGET)
        assert "--log-telemetry" not in unit

    def test_the_service_that_writes_the_store_is_never_asked(self):
        unit = systemd_generate.render_singleton_unit(
            _native_def("ores.telemetry.service"), [], "/checkout",
            "eager_maxwell", TARGET, log_to_telemetry=True)
        assert "--log-telemetry" not in unit

    def test_each_wrapper_replica_publishes(self):
        units = [u for _, u in systemd_generate.render_wrapper_units(
            _native_def("ores.compute.wrapper", replicas=2), [], "/checkout",
            "eager_maxwell", TARGET, log_to_telemetry=True)]
        assert all("--log-telemetry" in u for u in units)


def _section_of(unit, key):
    """The [Section] a key is written under; systemd ignores a key in the wrong one."""
    section = None
    for line in unit.splitlines():
        if line.startswith("[") and line.endswith("]"):
            section = line
        elif line.startswith(key + "="):
            return section
    return None


class TestStartBudget:
    """How long a unit's start job may run before systemd kills it."""

    def test_the_budget_is_a_service_setting(self):
        """TimeoutStartSec= belongs to [Service]; under [Unit] systemd logs
        "Unknown key" and starts the unit with its 90 second default."""
        units = [
            systemd_generate.render_singleton_unit(
                _native_def(), [], "/checkout", "eager_maxwell", TARGET),
            systemd_generate.render_nats_unit("/checkout", "eager_maxwell", TARGET, 4222),
            systemd_generate.render_pooler_unit("/checkout", "eager_maxwell", TARGET, 6432)[1],
        ]
        units += [u for _, u in systemd_generate.render_wrapper_units(
            _native_def("ores.compute.wrapper", replicas=2), [], "/checkout",
            "eager_maxwell", TARGET)]
        for unit in units:
            assert _section_of(unit, "TimeoutStartSec") == "[Service]"

    def test_a_unit_that_waits_for_readiness_states_the_budget(self):
        unit = systemd_generate.render_singleton_unit(
            _native_def(), [], "/checkout", "eager_maxwell", TARGET)
        assert unit.count("TimeoutStartSec=300") == 1
        assert "Type=notify" in unit

    def test_a_simple_unit_with_a_port_probe_states_the_budget(self):
        unit = systemd_generate.render_nats_unit(
            "/checkout", "eager_maxwell", TARGET, 4222)
        assert unit.count("TimeoutStartSec=300") == 1
        assert "ExecStartPost=" in unit

    def test_the_node_unit_states_no_budget(self):
        """Type=simple with no ExecStartPost=: systemd marks the unit started
        when the process forks, so a budget would bound nothing."""
        assert "TimeoutStartSec" not in _render()
