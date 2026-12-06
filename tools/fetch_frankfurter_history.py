#!/usr/bin/env python3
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
"""Download a Frankfurter provider's whole history, one directory per provider.

Asks the request the official adapter asks, /v2/providers/{key}/rates with the
provider's own pivot as the base, so the snapshot holds what the live feed reads
and nothing else. A request names a provider; the legacy /v1 range has no
provider and answers the ECB's rates rebased, whatever base it is given.

    ./tools/fetch_frankfurter_history.py --provider imf
    ./tools/fetch_frankfurter_history.py            # every provider the cache holds

The layout, under --out (default build/public_history/frankfurter):

    providers.json            the provider list, as Frankfurter sent it
    <key>/provider.json       the provider's own entry: pivot, range, currencies
    <key>/rates/<year>.json   one response per calendar year, byte for byte
    <key>/manifest.json       per year: the URL, when, bytes, sha256, rows,
                              first and last date, currencies, rows off the pivot
    report.md                 per provider and currency: range, days, longest
                              gap, and what the download lacks against the
                              catalogue the live feeds read

A year already on disk is kept unless it is the provider's last year or
--refresh is given, so a failed run resumes where it stopped. The bodies are
never edited; the snapshot is packed from them as they arrived.
"""

from __future__ import annotations

import argparse
import datetime as dt
import hashlib
import json
import os
import sys
import time
import urllib.error
import urllib.request
from pathlib import Path

ROOT = Path(__file__).resolve().parents[1]
DEFAULT_OUT = ROOT / "build" / "public_history" / "frankfurter"
DEFAULT_URL = "https://api.frankfurter.dev"

# The providers whose history the cache holds through Frankfurter, by the key Frankfurter lists
# them under. The Bank of Canada is cached from its own Valet API, as its live feed reads it.
CACHED_PROVIDERS = ("ecb", "imf", "tcmb")


class FetchError(Exception):
    """A request that did not answer with a body the snapshot can hold."""


def read_url(url: str, attempts: int = 6, pause: float = 5.0) -> bytes:
    """The body of @p url, retried on a transient failure.

    A 429 waits as long as the publisher's Retry-After asks, or longer each time
    when it states none, because asking again sooner only extends the refusal.
    """
    last = ""
    for attempt in range(1, attempts + 1):
        wait = pause * attempt
        try:
            with urllib.request.urlopen(url, timeout=120) as response:
                return response.read()
        except urllib.error.HTTPError as error:
            last = f"HTTP {error.code}"
            if error.code < 500 and error.code != 429:
                break
            if error.code == 429:
                stated = error.headers.get("Retry-After", "")
                wait = float(stated) if stated.isdigit() else 30.0 * attempt
        except (urllib.error.URLError, TimeoutError) as error:
            last = str(error)
        if attempt < attempts:
            print(f"{last} from {url}; waiting {wait:.0f}s", file=sys.stderr)
            time.sleep(wait)
    raise FetchError(f"{url}: {last}")


def write_atomically(path: Path, data: bytes) -> None:
    path.parent.mkdir(parents=True, exist_ok=True)
    partial = path.with_suffix(path.suffix + ".partial")
    partial.write_bytes(data)
    os.replace(partial, path)


def write_json(path: Path, value: dict) -> None:
    write_atomically(path, (json.dumps(value, indent=2, sort_keys=True) + "\n").encode("utf-8"))


def describe(body: bytes, pivot: str) -> dict:
    """What a year's body holds, for the manifest. Refuses a body that is not rows."""
    rows = json.loads(body)
    if not isinstance(rows, list):
        raise FetchError(f"the answer is a {type(rows).__name__}, not a list of rates")
    dates = sorted({row["date"] for row in rows})
    return {
        "rows": len(rows),
        "first_date": dates[0] if dates else None,
        "last_date": dates[-1] if dates else None,
        "days": len(dates),
        "currencies": sorted({row["quote"] for row in rows}),
        "rows_off_pivot": sum(1 for row in rows if row.get("base") != pivot),
    }


def fetch_provider(base_url: str, entry: dict, out: Path, refresh: bool, pause: float) -> dict:
    key = entry["key"].lower()
    pivot = entry["pivot_currency"]
    first = dt.date.fromisoformat(entry["start_date"])
    last = dt.date.fromisoformat(entry["end_date"])
    directory = out / key
    write_json(directory / "provider.json", entry)

    manifest_path = directory / "manifest.json"
    manifest = {"provider": key, "pivot": pivot, "start_date": entry["start_date"],
                "end_date": entry["end_date"], "years": {}}
    if manifest_path.exists() and not refresh:
        manifest["years"] = json.loads(manifest_path.read_text(encoding="utf-8")).get("years", {})

    for year in range(first.year, last.year + 1):
        start = max(first, dt.date(year, 1, 1))
        end = min(last, dt.date(year, 12, 31))
        path = directory / "rates" / f"{year}.json"
        held = path.exists() and str(year) in manifest["years"]
        if held and not refresh and year != last.year:
            continue
        url = (f"{base_url}/v2/providers/{key}/rates"
               f"?from={start.isoformat()}&to={end.isoformat()}&base={pivot}")
        body = read_url(url)
        try:
            facts = describe(body, pivot)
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
        print(f"{key} {year}: {facts['rows']} row(s), {facts['days']} day(s), "
              f"{facts['first_date']} to {facts['last_date']}, "
              f"{facts['rows_off_pivot']} off the pivot", file=sys.stderr)
        time.sleep(pause)

    write_json(manifest_path, manifest)
    return manifest


# The catalogue that states which items each provider's live feed reads, so the report can
# say what the download lacks against it and what it holds that no feed reads.
CATALOGUE = (ROOT / "projects" / "ores.sql" / "populate" / "marketdata"
             / "marketdata_official_catalogue_populate.sql")

# A publisher fixes on its own business days, so a weekend and the longest holiday closure fit
# inside a week; a longer silence inside a currency's range is worth a reader's eye.
GAP_DAYS = 7


def catalogue_currencies(source: str) -> set[str]:
    """The currencies the catalogue's items name for the URI source tag @p source."""
    if not CATALOGUE.exists():
        return set()
    marker = f"&source={source}&ccy="
    found = set()
    for line in CATALOGUE.read_text(encoding="utf-8").splitlines():
        at = line.find(marker)
        if at >= 0:
            found.add(line[at + len(marker):at + len(marker) + 3])
    return found


def provider_report(directory: Path) -> list[str]:
    """The report section of one downloaded provider, as markdown lines."""
    entry = json.loads((directory / "provider.json").read_text(encoding="utf-8"))
    manifest_path = directory / "manifest.json"
    manifest = (json.loads(manifest_path.read_text(encoding="utf-8"))
                if manifest_path.exists() else {"years": {}})
    pivot = entry["pivot_currency"]
    key = entry["key"]

    per_currency: dict[str, set[str]] = {}
    off_pivot = 0
    self_quoted = 0
    rows = 0
    for path in sorted((directory / "rates").glob("*.json")):
        for row in json.loads(path.read_text(encoding="utf-8")):
            rows += 1
            if row.get("base") != pivot:
                off_pivot += 1
                continue
            if row["quote"] == pivot:
                self_quoted += 1
                continue
            per_currency.setdefault(row["quote"], set()).add(row["date"])

    all_days = sorted(set().union(*per_currency.values())) if per_currency else []
    listed = set(entry.get("currencies", [])) - {pivot}
    catalogue = catalogue_currencies(key.split(".")[0].upper())
    held = set(per_currency)
    lines = [
        f"## {key}: {entry.get('name', '')}",
        "",
        f"- Request: `/v2/providers/{key.lower()}/rates?base={pivot}`, one per calendar year",
        f"- Pivot: {pivot}; rate type: {entry.get('rate_type', '')}",
        f"- Frankfurter states {entry['start_date']} to {entry['end_date']}; "
        f"the download holds {all_days[0] if all_days else 'nothing'} to "
        f"{all_days[-1] if all_days else 'nothing'}, {len(all_days)} day(s)",
        f"- Rows: {rows} read, {off_pivot} off the pivot, {self_quoted} the pivot against itself",
        f"- Years: {len(manifest['years'])}, last fetched "
        f"{max((y['fetched_at'] for y in manifest['years'].values()), default='never')}",
        f"- Currencies: {len(held)} held; listed by Frankfurter but not held: "
        f"{', '.join(sorted(listed - held)) or 'none'}",
        f"- Against the catalogue: {len(catalogue)} item(s); missing from the download: "
        f"{', '.join(sorted(catalogue - held)) or 'none'}; held but read by no feed: "
        f"{', '.join(sorted(held - catalogue)) or 'none'}",
        "",
        "| Currency | First | Last | Days | Longest gap (days) |",
        "|---|---|---|---|---|",
    ]
    for currency in sorted(per_currency):
        days = sorted(per_currency[currency])
        longest = 0
        previous = None
        for day in days:
            current = dt.date.fromisoformat(day)
            if previous is not None:
                longest = max(longest, (current - previous).days)
            previous = current
        flag = f"{longest} !" if longest > GAP_DAYS else str(longest)
        lines.append(f"| {currency} | {days[0]} | {days[-1]} | {len(days)} | {flag} |")
    lines.append("")
    return lines


def write_report(out: Path) -> Path:
    """Writes the report of every provider under @p out, and answers its path."""
    lines = [
        "# The public history downloaded from Frankfurter",
        "",
        f"Written {dt.datetime.now(dt.timezone.utc).isoformat(timespec='seconds')} "
        f"from {out}. A gap marked ! is a silence longer than {GAP_DAYS} calendar days "
        "inside a currency's own range.",
        "",
    ]
    for directory in sorted(p for p in out.iterdir() if (p / "provider.json").exists()):
        lines += provider_report(directory)
    path = out / "report.md"
    write_atomically(path, "\n".join(lines).encode("utf-8"))
    return path


def main(argv: list[str]) -> int:
    parser = argparse.ArgumentParser(description=__doc__,
                                     formatter_class=argparse.RawDescriptionHelpFormatter)
    parser.add_argument("--provider", action="append", default=None,
                        help="a provider key, such as imf; repeatable. Default: "
                             + ", ".join(CACHED_PROVIDERS))
    parser.add_argument("--out", type=Path, default=DEFAULT_OUT,
                        help="the directory the providers are written under")
    parser.add_argument("--url", default=DEFAULT_URL, help="Frankfurter's base URL")
    parser.add_argument("--refresh", action="store_true",
                        help="fetch every year again, not only the last")
    parser.add_argument("--pause", type=float, default=2.0,
                        help="seconds between requests, to spare the publisher")
    parser.add_argument("--report-only", action="store_true",
                        help="write the report of what is on disk, and fetch nothing")
    args = parser.parse_args(argv)

    if args.report_only:
        print(f"report: {write_report(args.out)}", file=sys.stderr)
        return 0

    base_url = args.url.rstrip("/")
    wanted = [key.lower() for key in (args.provider or CACHED_PROVIDERS)]

    try:
        listing = read_url(f"{base_url}/v2/providers")
        providers = {entry["key"].lower(): entry for entry in json.loads(listing)}
    except (FetchError, ValueError, KeyError) as error:
        print(f"the provider list: {error}", file=sys.stderr)
        return 1
    write_atomically(args.out / "providers.json", listing)

    unknown = [key for key in wanted if key not in providers]
    if unknown:
        print(f"Frankfurter lists no provider {', '.join(unknown)}", file=sys.stderr)
        return 2

    for key in wanted:
        try:
            manifest = fetch_provider(base_url, providers[key], args.out, args.refresh,
                                      args.pause)
        except FetchError as error:
            print(f"{key}: {error}", file=sys.stderr)
            return 1
        rows = sum(year["rows"] for year in manifest["years"].values())
        off = sum(year["rows_off_pivot"] for year in manifest["years"].values())
        print(f"{key}: {rows} row(s) against {manifest['pivot']}, "
              f"{manifest['start_date']} to {manifest['end_date']}, {off} off the pivot, "
              f"in {args.out / key}", file=sys.stderr)
    print(f"report: {write_report(args.out)}", file=sys.stderr)
    return 0


if __name__ == "__main__":
    raise SystemExit(main(sys.argv[1:]))
