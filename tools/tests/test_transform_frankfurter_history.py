# -*- mode: python; tab-width: 4; indent-tabs-mode: nil -*-
#
# Copyright (C) 2026 Marco Craveiro <marco.craveiro@gmail.com>
#
# This program is free software; you can redistribute it and/or modify it under
# the terms of the GNU General Public License as published by the Free Software
# Foundation; either version 3 of the License, or (at your option) any later
# version.
#
# This program is distributed in the hope that it will be useful, but WITHOUT
# ANY WARRANTY; without even the implied warranty of MERCHANTABILITY or FITNESS
# FOR A PARTICULAR PURPOSE. See the GNU General Public License for more
# details.
#
# You should have received a copy of the GNU General Public License along with
# this program; if not, write to the Free Software Foundation, Inc., 51
# Franklin Street, Fifth Floor, Boston, MA 02110-1301, USA.
#
"""The transform reads a stored response, so no test reaches the network."""

from __future__ import annotations

import json
import subprocess
import sys
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
SCRIPT = ROOT / "tools" / "transform_frankfurter_history.py"
FIXTURES = Path(__file__).resolve().parent / "fixtures"


def transform(fixture: str, dataset: str = "marketdata.public_history_ecb"):
    return subprocess.run(
        [sys.executable, str(SCRIPT),
         "--input", str(FIXTURES / fixture),
         "--dataset", dataset],
        capture_output=True, text=True, check=False)


def test_the_values_the_publisher_sent_are_the_values_written():
    result = transform("frankfurter_ecb_sample.json")
    assert result.returncode == 0, result.stderr
    assert "1.1634" in result.stdout
    assert "1.1651" in result.stdout
    assert "0.8752" in result.stdout
    assert "0.8764" in result.stdout


def test_every_row_names_its_series_by_the_publishers_own_base():
    result = transform("frankfurter_ecb_sample.json")
    assert result.returncode == 0, result.stderr
    assert "'oresmd://fx/EUR?type=fixing&index=fx&source=ECB&ccy=USD'" in result.stdout
    assert "'oresmd://fx/EUR?type=fixing&index=fx&source=ECB&ccy=GBP'" in result.stdout


def test_the_run_states_the_dataset_its_row_count_and_its_range():
    result = transform("frankfurter_ecb_sample.json")
    assert result.returncode == 0, result.stderr
    assert result.stderr.strip() == (
        "marketdata.public_history_ecb: 4 row(s), 2026-11-30 to 2026-12-01")


def test_the_same_input_yields_the_same_file(tmp_path: Path):
    first = tmp_path / "first.sql"
    second = tmp_path / "second.sql"
    for out in (first, second):
        result = subprocess.run(
            [sys.executable, str(SCRIPT),
             "--input", str(FIXTURES / "frankfurter_ecb_sample.json"),
             "--dataset", "marketdata.public_history_ecb",
             "--out", str(out)],
            capture_output=True, text=True, check=False)
        assert result.returncode == 0, result.stderr
    assert first.read_bytes() == second.read_bytes()


def test_the_header_carries_the_datasets_purpose_its_source_and_its_terms():
    result = transform("frankfurter_ecb_sample.json")
    assert result.returncode == 0, result.stderr
    assert "not published onward" in result.stdout
    assert "Source:   ECB, quoted against EUR." in result.stdout
    assert "the licence 'ecb'" in result.stdout


def test_a_malformed_row_stops_the_run_and_writes_no_file(tmp_path: Path):
    out = tmp_path / "never.sql"
    result = subprocess.run(
        [sys.executable, str(SCRIPT),
         "--input", str(FIXTURES / "frankfurter_ecb_malformed.json"),
         "--dataset", "marketdata.public_history_ecb",
         "--out", str(out)],
        capture_output=True, text=True, check=False)
    assert result.returncode == 1
    assert "is not a number for USD on 2026-11-30" in result.stderr
    assert "line " in result.stderr
    assert not out.exists()
    assert list(tmp_path.iterdir()) == []


def test_a_dataset_the_script_does_not_know_is_refused():
    result = transform("frankfurter_ecb_sample.json",
                       dataset="marketdata.not_a_dataset")
    assert result.returncode == 2
    assert "unknown dataset" in result.stderr


def test_a_value_keeps_every_digit_the_publisher_sent(tmp_path: Path):
    response = tmp_path / "precise.json"
    response.write_text(json.dumps({"rates": {"2026-11-30": {"USD": 1.1634123456789112}}}),
                        encoding="utf-8")
    result = subprocess.run(
        [sys.executable, str(SCRIPT), "--input", str(response),
         "--dataset", "marketdata.public_history_ecb"],
        capture_output=True, text=True, check=False)
    assert result.returncode == 0, result.stderr
    assert "1.1634123456789112" in result.stdout
    assert "1.16341234567891 " not in result.stdout


def test_the_line_reported_is_the_line_of_the_fault(tmp_path: Path):
    response = tmp_path / "late_fault.json"
    response.write_text(
        '{\n  "rates": {\n'
        '    "2026-11-30": { "USD": 1.1 },\n'
        '    "2026-12-01": { "USD": "not-a-rate" }\n'
        '  }\n}\n', encoding="utf-8")
    result = subprocess.run(
        [sys.executable, str(SCRIPT), "--input", str(response),
         "--dataset", "marketdata.public_history_ecb"],
        capture_output=True, text=True, check=False)
    assert result.returncode == 1
    assert "line 4:" in result.stderr, result.stderr
