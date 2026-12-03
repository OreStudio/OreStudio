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
"""Transform a Frankfurter history response into SQL inserts.

Reads the JSON Frankfurter answers with and writes the rows the fixing
artefact table stages, one row per currency and business day:

    ./tools/transform_frankfurter_history.py \\
        --input external/frankfurter/ecb_2026.json \\
        --dataset marketdata.public_history_ecb \\
        --out projects/ores.sql/populate/marketdata/public_history_ecb_artefact_populate.sql

The same input yields the same output byte for byte, so the cache is built the
same way on every machine. Values are the publisher's own: the script reorders,
types and names them, and never smooths, fills or rescales them.

A malformed row stops the run with its line number and writes no file.
"""

from __future__ import annotations

import argparse
import json
import os
import sys
from dataclasses import dataclass
from decimal import Decimal, InvalidOperation
from pathlib import Path


@dataclass(frozen=True)
class Publisher:
    """The publisher a dataset carries, and the shape its URIs take.

    The base currency is the publisher's own: it quotes every other currency
    against it. The source tag is the spelling the catalogue's fixing URIs
    already use for it.
    """

    code: str
    base: str
    source: str
    licence: str


DATASETS: dict[str, Publisher] = {
    "marketdata.public_history_ecb": Publisher("ecb", "EUR", "ECB", "ecb"),
    "marketdata.public_history_imf": Publisher("imf", "USD", "IMF", "imf"),
    "marketdata.public_history_boc": Publisher("boc", "CAD", "BOC", "boc"),
    "marketdata.public_history_tcmb": Publisher("tcmb", "TRY", "TCMB", "tcmb"),
}


class TransformError(Exception):
    """A row the publisher sent that cannot become a row of the cache."""


def line_of(raw: str, needle: str) -> int:
    """The 1-based line of the text that contains @p needle, or 0."""
    for number, text in enumerate(raw.splitlines(), start=1):
        if needle in text:
            return number
    return 0


def line_of_value(raw: str, currency: str, value: str) -> int:
    """The 1-based line of @p currency's entry when its value reads @p value.

    A currency can appear on several lines, one per date, so the currency alone
    names the wrong line whenever the fault is in a later date. The value is
    what distinguishes them.
    """
    for number, text in enumerate(raw.splitlines(), start=1):
        if f'"{currency}"' in text and value in text:
            return number
    return line_of(raw, currency)


def read_rates(raw: str) -> list[tuple[str, str, Decimal]]:
    """The rates as (date, currency, value), oldest first and then by currency."""
    try:
        document = json.loads(raw, parse_float=Decimal, parse_int=Decimal)
    except json.JSONDecodeError as error:
        raise TransformError(f"line {error.lineno}: not the JSON Frankfurter sends: {error.msg}")

    rates = document.get("rates")
    if not isinstance(rates, dict) or not rates:
        raise TransformError("line 1: the answer carries no rates")

    rows: list[tuple[str, str, Decimal]] = []
    for date in sorted(rates):
        per_currency = rates[date]
        if not isinstance(per_currency, dict) or not per_currency:
            raise TransformError(
                f"line {line_of(raw, date)}: {date} carries no currency and value")
        parts = date.split("-")
        if len(parts) != 3 or not all(part.isdigit() for part in parts):
            raise TransformError(
                f"line {line_of(raw, date)}: {date} is not a calendar date")
        for currency in sorted(per_currency):
            if len(currency) != 3 or not currency.isalpha() or currency != currency.upper():
                raise TransformError(
                    f"line {line_of(raw, currency)}: {currency} is not a three-letter code")
            text = str(per_currency[currency])
            try:
                value = Decimal(text)
            except InvalidOperation:
                raise TransformError(
                    f"line {line_of_value(raw, currency, text)}: {text} is not a number "
                    f"for {currency} on {date}")
            if value <= 0:
                raise TransformError(
                    f"line {line_of_value(raw, currency, text)}: {text} is not a positive value "
                    f"for {currency} on {date}")
            rows.append((date, currency, value))

    if not rows:
        raise TransformError("line 1: the answer carries no values")
    return rows


def render(dataset: str, publisher: Publisher, rows: list[tuple[str, str, Decimal]]) -> str:
    """The SQL that stages @p rows on @p dataset, and nothing else."""
    first = rows[0][0]
    last = rows[-1][0]
    values = ",\n".join(
        f"        (date '{date}', '{publisher.source}', {value}, "
        f"'oresmd://fx/{publisher.base}?type=fixing&index=fx"
        f"&source={publisher.source}&ccy={currency}')"
        for date, currency, value in rows)

    return f"""/* -*- sql-product: postgres; tab-width: 4; indent-tabs-mode: nil -*-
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
/*
 * AUTO-GENERATED FILE - DO NOT EDIT MANUALLY
 * Generated by: tools/transform_frankfurter_history.py
 *
 * Dataset:  {dataset}
 * Purpose:  cached values, held to spare the publisher's API calls. They are
 *           not published onward and they are not redistributed.
 * Source:   {publisher.source}, quoted against {publisher.base}.
 * Terms:    the licence '{publisher.licence}'. Installing these rows requires
 *           that licence to be accepted; the install refuses otherwise.
 * Range:    {first} to {last}
 * Rows:     {len(rows)}
 */

-- The licence the values come under is checked by the install, not by this
-- script: ores_dq_refuse_unaccepted_licences_fn reads it before a row is written.
delete from ores_dq_market_fixings_artefact_tbl
where dataset_id = (
    select id from ores_dq_datasets_tbl
    where code = '{dataset}'
      and valid_to = ores_utility_infinity_timestamp_fn());

insert into ores_dq_market_fixings_artefact_tbl (
    dataset_id, tenant_id, oresmd_uri, fixing_date, value, source)
select d.id, ores_utility_system_tenant_id_fn(), v.oresmd_uri, v.fixing_date, v.value, v.source
from ores_dq_datasets_tbl d
cross join (values
{values}
) as v(fixing_date, source, value, oresmd_uri)
where d.code = '{dataset}'
  and d.valid_to = ores_utility_infinity_timestamp_fn();

select '{dataset}' as dataset, count(*) as rows,
       min(fixing_date) as first_date, max(fixing_date) as last_date
from ores_dq_market_fixings_artefact_tbl a
where a.dataset_id = (
    select id from ores_dq_datasets_tbl
    where code = '{dataset}'
      and valid_to = ores_utility_infinity_timestamp_fn());
"""


def main(argv: list[str]) -> int:
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--input", required=True, type=Path,
                        help="the Frankfurter response to read")
    parser.add_argument("--dataset", required=True,
                        help="the dataset the rows feed, such as marketdata.public_history_ecb")
    parser.add_argument("--out", type=Path, default=None,
                        help="where to write the SQL; prints to standard output when absent")
    args = parser.parse_args(argv)

    publisher = DATASETS.get(args.dataset)
    if publisher is None:
        known = ", ".join(sorted(DATASETS))
        print(f"unknown dataset: {args.dataset}. Known: {known}", file=sys.stderr)
        return 2

    raw = args.input.read_text(encoding="utf-8")
    try:
        rows = read_rates(raw)
    except TransformError as error:
        print(f"{args.input}: {error}", file=sys.stderr)
        return 1

    sql = render(args.dataset, publisher, rows)

    if args.out is None:
        sys.stdout.write(sql)
    else:
        temporary = args.out.with_suffix(args.out.suffix + ".partial")
        temporary.write_text(sql, encoding="utf-8")
        os.replace(temporary, args.out)

    print(f"{args.dataset}: {len(rows)} row(s), {rows[0][0]} to {rows[-1][0]}", file=sys.stderr)
    return 0


if __name__ == "__main__":
    raise SystemExit(main(sys.argv[1:]))
