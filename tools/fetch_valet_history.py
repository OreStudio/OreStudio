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
"""Download the Bank of Canada's exchange rate history from its Valet API.

Asks the request the official adapter's boc-fx source asks: every series its
key names, in one document, /valet/observations/<key>/json. The key is read
from the catalogue, so the cache holds the series the live feed reads and
nothing else.

    ./tools/fetch_valet_history.py

The layout, under --out (default build/public_history/valet):

    boc/rates/<year>.json   one response per calendar year, byte for byte
    boc/manifest.json       per year: the URL, when, bytes, sha256, the first
                            and last date, days, and the values of each series
    report.md               per series: range, days and the longest gap

A year already on disk is kept unless it is the last one or --refresh is given.
The bodies are never edited; the snapshot is packed from them as they arrived.
"""

from __future__ import annotations

import argparse
import datetime as dt
import hashlib
import json
import re
import sys
import time
from pathlib import Path

sys.path.insert(0, str(Path(__file__).resolve().parent))

from fetch_frankfurter_history import (  # noqa: E402
    GAP_DAYS, FetchError, read_url, write_atomically, write_json)

ROOT = Path(__file__).resolve().parents[1]
DEFAULT_OUT = ROOT / "build" / "public_history" / "valet"
DEFAULT_URL = "https://www.bankofcanada.ca"
CATALOGUE = (ROOT / "projects" / "ores.sql" / "populate" / "marketdata"
             / "marketdata_official_catalogue_populate.sql")
SOURCE = "boc-fx"
# The Bank's daily exchange rates start on the first business day of 2017.
FIRST_YEAR = 2017


def catalogue_key(source: str) -> str:
    """The key the catalogue gives @p source: the list of series it reads."""
    for line in CATALOGUE.read_text(encoding="utf-8").splitlines():
        if f"'{source}'" in line:
            found = re.search(r"'(FX[A-Z]{6}(?:,FX[A-Z]{6})*)'", line)
            if found:
                return found.group(1)
    raise FetchError(f"the catalogue names no series for the source {source}")


def describe(body: bytes, series: list[str]) -> dict:
    """What a year's body holds, for the manifest. Refuses a body that is not observations."""
    document = json.loads(body)
    observations = document.get("observations")
    if not isinstance(observations, list):
        raise FetchError("the answer holds no list of observations")
    missing = [one for one in series if one not in document.get("seriesDetail", {})]
    if missing:
        raise FetchError(f"the answer does not list {', '.join(missing)}")
    dates = sorted(row["d"] for row in observations)
    values = {one: sum(1 for row in observations if row.get(one, {}).get("v")) for one in series}
    return {
        "first_date": dates[0] if dates else None,
        "last_date": dates[-1] if dates else None,
        "days": len(dates),
        "rows": sum(values.values()),
        "values": values,
    }


def fetch(base_url: str, key: str, out: Path, refresh: bool, pause: float) -> dict:
    series = key.split(",")
    directory = out / "boc"
    manifest_path = directory / "manifest.json"
    manifest = {"provider": "boc", "source": SOURCE, "key": key, "years": {}}
    if manifest_path.exists() and not refresh:
        held = json.loads(manifest_path.read_text(encoding="utf-8"))
        if held.get("key") == key:
            manifest["years"] = held.get("years", {})

    today = dt.date.today()
    for year in range(FIRST_YEAR, today.year + 1):
        path = directory / "rates" / f"{year}.json"
        if path.exists() and str(year) in manifest["years"] and not refresh \
                and year != today.year:
            continue
        end = min(today, dt.date(year, 12, 31))
        url = (f"{base_url}/valet/observations/{key}/json"
               f"?start_date={year}-01-01&end_date={end.isoformat()}")
        body = read_url(url)
        try:
            facts = describe(body, series)
        except (ValueError, KeyError, FetchError) as error:
            raise FetchError(f"{url}: {error}") from error
        write_atomically(path, body)
        manifest["years"][str(year)] = {
            "url": url,
            "fetched_at": dt.datetime.now(dt.timezone.utc).isoformat(timespec="seconds"),
            "bytes": len(body),
            "sha256": hashlib.sha256(body).hexdigest(),
            **facts,
        }
        write_json(manifest_path, manifest)
        print(f"boc {year}: {facts['rows']} value(s), {facts['days']} day(s), "
              f"{facts['first_date']} to {facts['last_date']}", file=sys.stderr)
        time.sleep(pause)
    write_json(manifest_path, manifest)
    return manifest


def write_report(out: Path) -> Path:
    """Writes the report of the download under @p out, and answers its path."""
    directory = out / "boc"
    manifest = json.loads((directory / "manifest.json").read_text(encoding="utf-8"))
    per_series: dict[str, list[str]] = {}
    for path in sorted((directory / "rates").glob("*.json")):
        for row in json.loads(path.read_text(encoding="utf-8"))["observations"]:
            for one in manifest["key"].split(","):
                if row.get(one, {}).get("v"):
                    per_series.setdefault(one, []).append(row["d"])
    lines = [
        "# The Bank of Canada's exchange rates downloaded from Valet",
        "",
        f"Written {dt.datetime.now(dt.timezone.utc).isoformat(timespec='seconds')} from "
        f"{out}. A gap marked ! is a silence longer than {GAP_DAYS} calendar days inside a "
        "series' own range.",
        "",
        f"- Request: `/valet/observations/<key>/json`, one per calendar year, for the "
        f"{len(manifest['key'].split(','))} series of the source {SOURCE}",
        f"- Years: {len(manifest['years'])}, last fetched "
        f"{max((y['fetched_at'] for y in manifest['years'].values()), default='never')}",
        f"- Series with no value: "
        f"{', '.join(s for s in manifest['key'].split(',') if s not in per_series) or 'none'}",
        "",
        "| Series | First | Last | Days | Longest gap (days) |",
        "|---|---|---|---|---|",
    ]
    for one in sorted(per_series):
        days = sorted(per_series[one])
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
    parser.add_argument("--url", default=DEFAULT_URL, help="the Bank of Canada's base URL")
    parser.add_argument("--refresh", action="store_true",
                        help="fetch every year again, not only the last")
    parser.add_argument("--pause", type=float, default=2.0,
                        help="seconds between requests, to spare the publisher")
    parser.add_argument("--report-only", action="store_true",
                        help="write the report of what is on disk, and fetch nothing")
    args = parser.parse_args(argv)

    if not args.report_only:
        try:
            key = catalogue_key(SOURCE)
            manifest = fetch(args.url.rstrip("/"), key, args.out, args.refresh, args.pause)
        except FetchError as error:
            print(f"boc: {error}", file=sys.stderr)
            return 1
        rows = sum(year["rows"] for year in manifest["years"].values())
        print(f"boc: {rows} value(s) of {len(key.split(','))} series in {args.out / 'boc'}",
              file=sys.stderr)
    print(f"report: {write_report(args.out)}", file=sys.stderr)
    return 0


if __name__ == "__main__":
    raise SystemExit(main(sys.argv[1:]))
