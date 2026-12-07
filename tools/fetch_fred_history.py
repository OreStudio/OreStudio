#!/usr/bin/env python3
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
"""Download the US Treasury's par yield history from the Federal Reserve.

Asks the request the official adapter's ustreasury-par-yield source asks: every
series of the curve in one document, /graph/fredgraph.csv, with one first and
one last day for each series. The series are read from the catalogue, so the
cache holds the series the live feed reads and nothing else.

    ./tools/fetch_fred_history.py

The layout, under --out (default build/public_history/fred):

    ustreasury/rates/<year>.csv   the response, byte for byte, under the year
                                  its window starts in
    ustreasury/manifest.json      the URL, when, bytes, sha256, the first and
                                  last date, days, and the values of each series
    report.md                     per series: range, days and the longest gap

The history is one answer and not one a calendar year. The Fed answers a series
that states no day of a window with that series' whole history, and the one
month rate starts in 2001, so a window of one early year cannot be asked for
without it. One window from the first day to the last holds a day of every
series, and it is the window a feed with no history asks for.

The answer is fetched again on every run, because its window ends at the last
day. The body is never edited; the snapshot is packed from it as it arrived.
"""

from __future__ import annotations

import argparse
import datetime as dt
import hashlib
import json
import re
import sys
from pathlib import Path

sys.path.insert(0, str(Path(__file__).resolve().parent))

from fetch_frankfurter_history import (  # noqa: E402
    GAP_DAYS, FetchError, read_url, write_atomically, write_json)

ROOT = Path(__file__).resolve().parents[1]
DEFAULT_OUT = ROOT / "build" / "public_history" / "fred"
DEFAULT_URL = "https://fred.stlouisfed.org"
CATALOGUE = (ROOT / "projects" / "ores.sql" / "populate" / "marketdata"
             / "marketdata_treasury_par_yields_catalogue_populate.sql")
PROVIDER = "ustreasury"
SOURCE = "ustreasury-par-yield"
ID_SCHEME = "fred_cmt"
DATE_COLUMN = "observation_date"
# The story of the curve backfills it to 1990.
FIRST_DAY = dt.date(1990, 1, 1)


def catalogue_series() -> list[str]:
    """The series the catalogue gives the source, in the order it states them."""
    found = re.findall(rf"\('{PROVIDER}', '{ID_SCHEME}', '([A-Z0-9]+)',",
                       CATALOGUE.read_text(encoding="utf-8"))
    series = list(dict.fromkeys(found))
    if not series:
        raise FetchError(f"the catalogue names no series for the source {SOURCE}")
    return series


def request(base_url: str, series: list[str], first: dt.date, last: dt.date) -> str:
    """The address the live feed asks for the days from @p first to @p last.

    Each series states its own first and last day: a request that states one
    pair for the list is answered with the whole history of every series.
    """
    count = len(series)
    return (f"{base_url}/graph/fredgraph.csv?id={','.join(series)}"
            f"&cosd={','.join([first.isoformat()] * count)}"
            f"&coed={','.join([last.isoformat()] * count)}")


def rows_of(body: bytes, series: list[str]) -> list[tuple[str, dict[str, str]]]:
    """Each day of a body with the cells of its series. Refuses a body that is not the curve."""
    lines = [line for line in body.decode("utf-8").splitlines() if line.strip()]
    if not lines:
        raise FetchError("the answer is empty")
    header = lines[0].split(",")
    if DATE_COLUMN not in header:
        raise FetchError(f"the answer names no {DATE_COLUMN} column")
    missing = [one for one in series if one not in header]
    if missing:
        raise FetchError(f"the answer does not list {', '.join(missing)}")
    out = []
    for number, line in enumerate(lines[1:], start=1):
        cells = line.split(",")
        if len(cells) != len(header):
            raise FetchError(f"row {number} has {len(cells)} cells where its header "
                             f"has {len(header)}")
        named = dict(zip(header, cells))
        out.append((named[DATE_COLUMN], {one: named[one] for one in series}))
    return out


def describe(body: bytes, series: list[str], first: dt.date, last: dt.date) -> dict:
    """What a body holds, for the manifest. Refuses a day outside the window asked for."""
    rows = rows_of(body, series)
    values = {one: sum(1 for _, cells in rows if cells[one] not in ("", ".")) for one in series}
    silent = [one for one in series if values[one] == 0]
    if silent:
        raise FetchError(f"the answer holds no value of {', '.join(silent)}")
    dates = sorted(day for day, _ in rows)
    outside = [day for day in dates if not first.isoformat() <= day <= last.isoformat()]
    if outside:
        raise FetchError(f"the answer holds {len(outside)} day(s) outside the window, the "
                         f"first {outside[0]}: a series stated no day of the window, so the "
                         f"Fed sent its whole history")
    return {
        "first_date": dates[0],
        "last_date": dates[-1],
        "days": len(dates),
        "rows": sum(values.values()),
        "values": values,
    }


def fetch(base_url: str, out: Path, last: dt.date) -> dict:
    series = catalogue_series()
    directory = out / PROVIDER
    year = str(FIRST_DAY.year)
    name = f"rates/{year}.csv"
    url = request(base_url, series, FIRST_DAY, last)
    body = read_url(url)
    try:
        facts = describe(body, series, FIRST_DAY, last)
    except (ValueError, FetchError) as error:
        raise FetchError(f"{url}: {error}") from error
    write_atomically(directory / name, body)
    manifest = {
        "provider": PROVIDER,
        "source": SOURCE,
        "series": series,
        "years": {
            year: {
                "url": url,
                "file": name,
                "fetched_at": dt.datetime.now(dt.timezone.utc).isoformat(timespec="seconds"),
                "bytes": len(body),
                "sha256": hashlib.sha256(body).hexdigest(),
                **facts,
            },
        },
    }
    write_json(directory / "manifest.json", manifest)
    print(f"{PROVIDER}: {facts['rows']} value(s), {facts['days']} day(s), "
          f"{facts['first_date']} to {facts['last_date']}", file=sys.stderr)
    return manifest


def write_report(out: Path) -> Path:
    """Writes the report of the download under @p out, and answers its path."""
    directory = out / PROVIDER
    manifest = json.loads((directory / "manifest.json").read_text(encoding="utf-8"))
    series = manifest["series"]
    per_series: dict[str, list[str]] = {}
    for facts in manifest["years"].values():
        for day, cells in rows_of((directory / facts["file"]).read_bytes(), series):
            for one in series:
                if cells[one] not in ("", "."):
                    per_series.setdefault(one, []).append(day)
    lines = [
        "# The US Treasury's par yields downloaded from the Federal Reserve",
        "",
        f"Written {dt.datetime.now(dt.timezone.utc).isoformat(timespec='seconds')} from "
        f"{out}. A gap marked ! is a silence longer than {GAP_DAYS} calendar days inside a "
        "series' own range.",
        "",
        f"- Request: `/graph/fredgraph.csv`, one for the {len(series)} series of the "
        f"source {SOURCE}",
        f"- Answers: {len(manifest['years'])}, last fetched "
        f"{max((y['fetched_at'] for y in manifest['years'].values()), default='never')}",
        f"- Series with no value: "
        f"{', '.join(s for s in series if s not in per_series) or 'none'}",
        "",
        "| Series | First | Last | Days | Longest gap (days) |",
        "|---|---|---|---|---|",
    ]
    for one in series:
        days = sorted(per_series.get(one, []))
        if not days:
            continue
        longest = max((
            (dt.date.fromisoformat(b) - dt.date.fromisoformat(a)).days
            for a, b in zip(days, days[1:])), default=0)
        flag = f"{longest} !" if longest > GAP_DAYS else str(longest)
        lines.append(f"| {one} | {days[0]} | {days[-1]} | {len(days)} | {flag} |")
    lines.append("")
    path = out / "report.md"
    write_atomically(path, "\n".join(lines).encode("utf-8"))
    return path


def main(argv: list[str]) -> int:
    parser = argparse.ArgumentParser(description=__doc__,
                                     formatter_class=argparse.RawDescriptionHelpFormatter)
    parser.add_argument("--out", type=Path, default=DEFAULT_OUT,
                        help="the directory the download is written under")
    parser.add_argument("--url", default=DEFAULT_URL, help="the Federal Reserve's base URL")
    parser.add_argument("--last-day", type=dt.date.fromisoformat, default=dt.date.today(),
                        help="the last day to ask for, as YYYY-MM-DD. Default: today")
    parser.add_argument("--report-only", action="store_true",
                        help="write the report of what is on disk, and fetch nothing")
    args = parser.parse_args(argv)

    if not args.report_only:
        try:
            manifest = fetch(args.url.rstrip("/"), args.out, args.last_day)
        except FetchError as error:
            print(f"{PROVIDER}: {error}", file=sys.stderr)
            return 1
        rows = sum(year["rows"] for year in manifest["years"].values())
        print(f"{PROVIDER}: {rows} value(s) of {len(manifest['series'])} series in "
              f"{args.out / PROVIDER}", file=sys.stderr)
    print(f"report: {write_report(args.out)}", file=sys.stderr)
    return 0


if __name__ == "__main__":
    raise SystemExit(main(sys.argv[1:]))
