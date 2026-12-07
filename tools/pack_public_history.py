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
"""Pack the downloaded answers of each cached publisher into its snapshot SQL.

Reads each answer a download kept, checks its body against the sha256 the
manifest recorded, and writes one row per answer into the cache dataset's
artefact table: the request, the first and last day it holds, the body byte
for byte, the digest and the fetch time. Nothing is parsed, rebased or
rounded; the official adapter replays each body through its own parser.

    ./tools/pack_public_history.py              # every cached publisher
    ./tools/pack_public_history.py --dataset imf

A dataset's file is
projects/ores.sql/populate/marketdata/public_history_<code>_answers_populate.sql.
"""

from __future__ import annotations

import argparse
import hashlib
import json
import sys
from pathlib import Path

ROOT = Path(__file__).resolve().parents[1]
DOWNLOADS = ROOT / "build" / "public_history"
OUT = ROOT / "projects" / "ores.sql" / "populate" / "marketdata"

# Each cache dataset, and the download that holds its answers: the request its live feed asks.
DATASETS = {
    "ecb": DOWNLOADS / "frankfurter" / "ecb",
    "imf": DOWNLOADS / "frankfurter" / "imf",
    "tcmb": DOWNLOADS / "frankfurter" / "tcmb",
    "boc": DOWNLOADS / "valet" / "boc",
    "ustreasury": DOWNLOADS / "fred" / "ustreasury",
}

TAG = "$answer$"

HEADER = """\
/* -*- sql-product: postgres; tab-width: 4; indent-tabs-mode: nil -*-
 *
 * Copyright (C) 2026 Marco Craveiro <marco.craveiro@gmail.com>
 *
 * This program is free software; you can redistribute it and/or modify it under
 * the terms of the GNU General Public License as published by the Free Software
 * Foundation; either version 3 of the License, or (at your option) any later
 * version.
 *
 * This program is distributed in the hope that it will be useful, but WITHOUT
 * ANY WARRANTY; without even the implied warranty of MERCHANTABILITY or FITNESS
 * FOR A PARTICULAR PURPOSE. See the GNU General Public License for more
 * details.
 *
 * You should have received a copy of the GNU General Public License along with
 * this program; if not, write to the Free Software Foundation, Inc., 51
 * Franklin Street, Fifth Floor, Boston, MA 02110-1301, USA.
 *
 */
"""


class PackError(Exception):
    """A download the snapshot cannot hold as it stands."""


def answers(directory: Path) -> list[dict]:
    """The answers of one download, oldest first, each checked against its manifest."""
    manifest_path = directory / "manifest.json"
    if not manifest_path.exists():
        raise PackError(f"{directory} holds no manifest: download it first")
    manifest = json.loads(manifest_path.read_text(encoding="utf-8"))
    out = []
    for year, facts in sorted(manifest["years"].items()):
        # A download whose answers are not one JSON document a year names each one's file.
        path = directory / facts.get("file", f"rates/{year}.json")
        body = path.read_bytes()
        digest = hashlib.sha256(body).hexdigest()
        if digest != facts["sha256"]:
            raise PackError(f"{path}: its sha256 is {digest}, the manifest says "
                            f"{facts['sha256']}: the body changed after it was fetched")
        if not facts.get("first_date"):
            continue
        text = body.decode("utf-8")
        if TAG in text:
            raise PackError(f"{path}: the body holds the quoting tag {TAG}")
        out.append({**facts, "body": text})
    return out


def pack(code: str, directory: Path) -> Path:
    rows = answers(directory)
    if not rows:
        raise PackError(f"{directory} holds no answer with a value")
    dataset = f"marketdata.public_history_{code}"
    first = rows[0]["first_date"]
    last = rows[-1]["last_date"]
    lines = [
        HEADER,
        f"/**",
        f" * Public History Cache: the answers of {dataset}.",
        f" *",
        f" * Packed by tools/pack_public_history.py from {directory.relative_to(ROOT)}.",
        f" * Answers: {len(rows)}; values: {sum(r['rows'] for r in rows)};",
        f" * range: {first} to {last}.",
        f" *",
        f" * Each body is the publisher's answer byte for byte. The table checks it",
        f" * against its sha256 as it loads, and the official adapter replays it",
        f" * through the parser and the ingest a live read uses.",
        f" */",
        "",
        "delete from ores_dq_cached_answers_artefact_tbl",
        "where tenant_id = ores_utility_system_tenant_id_fn()",
        "  and dataset_id = (",
        "    select id from ores_dq_datasets_tbl",
        f"    where code = '{dataset}'",
        "      and tenant_id = ores_utility_system_tenant_id_fn()",
        "      and valid_to = ores_utility_infinity_timestamp_fn());",
        "",
    ]
    for row in rows:
        lines += [
            "insert into ores_dq_cached_answers_artefact_tbl (",
            "    dataset_id, tenant_id, request, first_date, last_date, body, sha256, fetched_at)",
            "select d.id, d.tenant_id,",
            f"    '{row['url']}',",
            f"    date '{row['first_date']}', date '{row['last_date']}',",
            f"    {TAG}{row['body']}{TAG},",
            f"    '{row['sha256']}', timestamptz '{row['fetched_at']}'",
            "from ores_dq_datasets_tbl d",
            f"where d.code = '{dataset}'",
            "  and d.tenant_id = ores_utility_system_tenant_id_fn()",
            "  and d.valid_to = ores_utility_infinity_timestamp_fn();",
            "",
        ]
    path = OUT / f"public_history_{code}_answers_populate.sql"
    path.write_text("\n".join(lines), encoding="utf-8")
    print(f"{dataset}: {len(rows)} answer(s), {first} to {last}, in {path.relative_to(ROOT)}",
          file=sys.stderr)
    return path


def main(argv: list[str]) -> int:
    parser = argparse.ArgumentParser(description=__doc__,
                                     formatter_class=argparse.RawDescriptionHelpFormatter)
    parser.add_argument("--dataset", action="append", choices=sorted(DATASETS),
                        help="a publisher's code; repeatable. Default: every one")
    args = parser.parse_args(argv)
    for code in args.dataset or sorted(DATASETS):
        try:
            pack(code, DATASETS[code])
        except PackError as error:
            print(f"{code}: {error}", file=sys.stderr)
            return 1
    return 0


if __name__ == "__main__":
    raise SystemExit(main(sys.argv[1:]))
