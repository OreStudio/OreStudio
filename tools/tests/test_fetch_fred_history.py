# -*- mode: python; tab-width: 4; indent-tabs-mode: nil -*-
#
# Copyright (C) 2026 Marco Craveiro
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
"""Tests of the download of the Treasury's par yield history from the Fed."""

from __future__ import annotations

import datetime as dt
import sys
from pathlib import Path

import pytest

sys.path.insert(0, str(Path(__file__).resolve().parents[1]))

import fetch_fred_history as fred  # noqa: E402

ROOT = Path(__file__).resolve().parents[2]
FETCHER_TESTS = (ROOT / "projects" / "ores.marketdata" / "official" / "tests"
                 / "domain_fred_tests.cpp")

SERIES = ["DGS1MO", "DGS3MO", "DGS6MO", "DGS1", "DGS2", "DGS3", "DGS5", "DGS7", "DGS10",
          "DGS20", "DGS30"]
CURVE = (b"observation_date,DGS1MO,DGS3MO,DGS6MO,DGS1,DGS2,DGS3,DGS5,DGS7,DGS10,DGS20,DGS30\n"
         b"2026-11-27,4.27,4.35,4.46,4.61,4.69,4.72,4.74,4.82,4.94,5.36,5.33\n"
         b"2026-11-30,4.28,4.32,4.50,4.64,4.74,4.74,4.76,4.83,4.93,5.35,5.31\n")


def test_the_series_are_the_ones_the_catalogue_gives_the_source():
    assert fred.catalogue_series() == SERIES


def test_the_request_is_the_one_the_live_feed_asks():
    # The fetcher's own test states the address a window of the live feed asks. The download
    # asks the same one, so an answer the cache keeps is an answer the feed can receive.
    url = fred.request("https://fred.stlouisfed.org", SERIES,
                       dt.date(2026, 11, 30), dt.date(2026, 12, 3))

    days = ",".join(["2026-11-30"] * 11), ",".join(["2026-12-03"] * 11)
    assert url == ("https://fred.stlouisfed.org/graph/fredgraph.csv?"
                   "id=DGS1MO,DGS3MO,DGS6MO,DGS1,DGS2,DGS3,DGS5,DGS7,DGS10,DGS20,DGS30"
                   f"&cosd={days[0]}&coed={days[1]}")
    stated = FETCHER_TESTS.read_text(encoding="utf-8")
    assert ('"id=DGS1MO,DGS3MO,DGS6MO,DGS1,DGS2,DGS3,DGS5,DGS7,DGS10,DGS20,DGS30&cosd="'
            in stated)
    assert '"https://fred.stlouisfed.org/graph/fredgraph.csv?"' in stated


def test_a_body_states_its_range_and_the_values_of_each_series():
    facts = fred.describe(CURVE, SERIES, dt.date(2026, 11, 27), dt.date(2026, 12, 3))

    assert facts["first_date"] == "2026-11-27"
    assert facts["last_date"] == "2026-11-30"
    assert facts["days"] == 2
    assert facts["rows"] == 22
    assert facts["values"]["DGS10"] == 2


def test_a_body_with_a_day_outside_its_window_is_refused():
    with pytest.raises(fred.FetchError, match="outside the window"):
        fred.describe(CURVE, SERIES, dt.date(2026, 11, 30), dt.date(2026, 12, 3))


def test_a_body_that_leaves_out_a_series_is_refused():
    with pytest.raises(fred.FetchError, match="DGS1MO"):
        fred.describe(b"observation_date,DGS10\n2026-11-27,4.94\n", SERIES,
                      dt.date(2026, 11, 27), dt.date(2026, 12, 3))


def test_a_series_with_no_value_in_the_window_is_refused():
    silent = (b"observation_date,DGS1MO,DGS3MO,DGS6MO,DGS1,DGS2,DGS3,DGS5,DGS7,DGS10,DGS20,"
              b"DGS30\n1990-01-02,,7.83,7.89,7.81,7.87,7.90,7.87,7.98,7.94,.,8.00\n")

    with pytest.raises(fred.FetchError, match="DGS1MO, DGS20"):
        fred.describe(silent, SERIES, dt.date(1990, 1, 1), dt.date(1990, 12, 31))
