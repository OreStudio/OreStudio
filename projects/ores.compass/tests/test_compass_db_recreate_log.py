"""A recreate keeps its torrent in tmp/ and states the reason when it fails."""
import subprocess
import sys
from pathlib import Path

import pytest

sys.path.insert(0, str(Path(__file__).parent.parent / "src"))
import compass_db


def test_the_log_sits_under_tmp_and_carries_the_checkouts_label(tmp_path):
    path = compass_db._log_path(tmp_path,
                                {"ORES_CHECKOUT_LABEL": "brave_hopper"},
                                "db_recreate")
    assert path == tmp_path / "tmp" / "brave_hopper_db_recreate.log"


def test_a_checkout_with_no_label_still_names_its_log(tmp_path):
    path = compass_db._log_path(tmp_path, {}, "db_recreate")
    assert path.name == "checkout_db_recreate.log"


def run(monkeypatch, tmp_path, body):
    """Runs the command with its body replaced, so no database is touched."""
    monkeypatch.setattr(compass_db, "_recreate", body)
    env = {"ORES_CHECKOUT_LABEL": "brave_hopper"}
    return compass_db.cmd_recreate(tmp_path, env, None)


def test_the_stream_goes_to_the_log_and_the_terminal_states_where(
        monkeypatch, tmp_path, capsys):
    def body(project_root, env, args, log_path):
        compass_db._say("=== ORE Studio Database Recreation ===")
        compass_db._LOG.write("CREATE TABLE ores_refdata_parties_tbl\n")
        return 0

    assert run(monkeypatch, tmp_path, body) == 0

    log = (tmp_path / "tmp" / "brave_hopper_db_recreate.log").read_text()
    # The narration and the scripts' own stream are one record.
    assert "=== ORE Studio Database Recreation ===" in log
    assert "ores_refdata_parties_tbl" in log

    out = capsys.readouterr().out
    assert "Database recreation log" in out
    assert str(tmp_path / "tmp" / "brave_hopper_db_recreate.log") in out
    assert "CREATE TABLE" not in out


def test_a_failure_states_the_end_of_the_log(monkeypatch, tmp_path, capsys):
    def body(project_root, env, args, log_path):
        compass_db._LOG.write("BEGIN\n")
        compass_db._LOG.write("ERROR:  relation \"ores_parties_tbl\" already exists\n")
        raise subprocess.CalledProcessError(1, ["psql", "-f", "setup.sql"])

    assert run(monkeypatch, tmp_path, body) == 1

    err = capsys.readouterr().err
    assert "Database recreation failed" in err
    assert 'ERROR:  relation "ores_parties_tbl" already exists' in err
    assert "brave_hopper_db_recreate.log" in err


def test_only_the_end_of_a_long_log_reaches_the_screen(monkeypatch, tmp_path,
                                                       capsys):
    def body(project_root, env, args, log_path):
        for i in range(200):
            compass_db._LOG.write(f"CREATE TABLE t{i}\n")
        raise subprocess.CalledProcessError(1, ["psql"])

    assert run(monkeypatch, tmp_path, body) == 1

    err = capsys.readouterr().err
    assert "Last 40 lines" in err
    assert "CREATE TABLE t199" in err
    assert "CREATE TABLE t158" not in err


def test_the_log_is_closed_when_the_command_returns(monkeypatch, tmp_path):
    assert run(monkeypatch, tmp_path, lambda *a: 0) == 0
    assert compass_db._LOG is None
