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
"""The pack tool keeps each body byte for byte, and refuses one its manifest does not name."""

from __future__ import annotations

import hashlib
import json
import sys
from pathlib import Path

import pytest

sys.path.insert(0, str(Path(__file__).resolve().parents[1]))

import pack_public_history as pack  # noqa: E402


def download(tmp_path: Path, bodies: dict[str, bytes], digests: dict[str, str] | None = None):
    """A download of one provider: the bodies by year, and a manifest that names each."""
    years = {}
    for year, body in bodies.items():
        (tmp_path / "rates").mkdir(exist_ok=True)
        (tmp_path / "rates" / f"{year}.json").write_bytes(body)
        years[year] = {
            "url": f"https://example.org/{year}",
            "fetched_at": "2026-12-06T00:00:00+00:00",
            "sha256": (digests or {}).get(year, hashlib.sha256(body).hexdigest()),
            "first_date": f"{year}-01-02",
            "last_date": f"{year}-12-31",
            "rows": 1,
        }
    (tmp_path / "manifest.json").write_text(json.dumps({"years": years}), encoding="utf-8")
    return tmp_path


def test_each_body_is_kept_as_the_publisher_sent_it(tmp_path):
    body = b'[{"date":"2025-01-02","base":"EUR","quote":"USD","rate":1.0353}]\n'
    answers = pack.answers(download(tmp_path, {"2025": body}))
    assert len(answers) == 1
    assert answers[0]["body"].encode("utf-8") == body


def test_answers_are_packed_oldest_first(tmp_path):
    answers = pack.answers(download(tmp_path, {"2025": b"[2025]", "2024": b"[2024]"}))
    assert [a["first_date"] for a in answers] == ["2024-01-02", "2025-01-02"]


def test_a_body_that_changed_after_its_fetch_is_refused(tmp_path):
    directory = download(tmp_path, {"2025": b"[2025]"}, {"2025": "0" * 64})
    with pytest.raises(pack.PackError, match="the body changed after it was fetched"):
        pack.answers(directory)


def test_a_download_with_no_manifest_is_refused(tmp_path):
    with pytest.raises(pack.PackError, match="no manifest"):
        pack.answers(tmp_path)


def test_an_answer_that_names_its_file_is_read_from_it(tmp_path):
    body = b"observation_date,DGS10\n1990-01-02,7.94\n"
    (tmp_path / "rates").mkdir()
    (tmp_path / "rates" / "1990.csv").write_bytes(body)
    (tmp_path / "manifest.json").write_text(json.dumps({"years": {"1990": {
        "url": "https://example.org/curve",
        "file": "rates/1990.csv",
        "fetched_at": "2026-12-06T00:00:00+00:00",
        "sha256": hashlib.sha256(body).hexdigest(),
        "first_date": "1990-01-02",
        "last_date": "1990-01-02",
        "rows": 1,
    }}}), encoding="utf-8")

    rows = pack.answers(tmp_path)

    assert [row["body"] for row in rows] == [body.decode("utf-8")]
