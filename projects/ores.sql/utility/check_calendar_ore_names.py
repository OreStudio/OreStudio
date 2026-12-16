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
"""Check the ORE name each platform calendar carries against the names ORE accepts.

A calendar row's ore_name is the one name an export to ORE writes for the calendar. The
store holds both directions of the calendar name map: the ore_name of each row of
refdata.calendars, and every name ORE accepts, with the calendar it resolves to, in the
calendar names seed. An import of the name an export wrote must give the calendar back, so
each ore_name must be one of the accepted names, and must resolve to its own row's code.
A calendar ORE does not construct may carry the name of the calendar ORE gives in its place,
when SUBSTITUTES states which and why; an import of that name gives the other calendar.

A row with no ore_name is a calendar ORE reads no name for; an export of it refuses. The
check lists those rows and does not fail on them: which name a calendar carries, and
whether it carries one, is curated in the seed.

    check_calendar_ore_names.py
"""
import re
import sys
from pathlib import Path

ROOT = Path(__file__).resolve().parents[3]
CALENDAR_SEED = ROOT / "projects/ores.sql/populate/refdata/refdata_calendars_seed_populate.sql"
NAME_SEED = ROOT / "projects/ores.sql/populate/refdata/refdata_calendar_names_populate.sql"

SUBSTITUTES = {
    "Israel.Settlement": (
        "Israel.TASE",
        "ORE constructs Israel only as the TASE calendar."),
    "Indonesia.BEJ": (
        "Indonesia.IDX",
        "QuantLib constructs the BEJ, JSX and IDX markets from one implementation."),
}

CALENDAR_ROW = re.compile(
    r"^\s*\(v_dataset_id, v_tenant_id, '([^']+)', \d+, .*, (null|'[^']*')\)[,;]$", re.M)
NAME_ROW = re.compile(
    r"\(ores_utility_system_tenant_id_fn\(\), '((?:[^']|'')+)', (?:null|'(?:[^']|'')*'), "
    r"(null|'(?:[^']|'')*'), \d+,")


def unquoted(literal):
    return None if literal == "null" else literal[1:-1].replace("''", "'")


SEED_COLUMNS = re.compile(
    r"\(\s*dataset_id, tenant_id, code, version, name, calendar_type, country_code,\s*ore_name\s*\)")


def calendars(text):
    """Each seeded calendar's code, with its ORE name or None.

    The row pattern reads the ORE name as the last value of a row, so the column
    list must end with ore_name for that value to be the ORE name.
    """
    if not SEED_COLUMNS.search(text):
        raise SystemExit(f"the columns of {CALENDAR_SEED.relative_to(ROOT)} no longer end with "
                         "ore_name; its layout changed")
    rows = [(code, unquoted(name)) for code, name in CALENDAR_ROW.findall(text)]
    if not rows:
        raise SystemExit(f"found no calendar in {CALENDAR_SEED.relative_to(ROOT)}; its layout changed")
    return rows


def accepted_names(text):
    """Each name ORE accepts, with the expression it resolves to, or None."""
    rows = {name.replace("''", "'"): unquoted(expression) for name, expression in NAME_ROW.findall(text)}
    if not rows:
        raise SystemExit(f"found no calendar name in {NAME_SEED.relative_to(ROOT)}; its layout changed")
    return rows


def problems(rows, names, substitutes=SUBSTITUTES):
    """Why each ORE name a calendar carries cannot stand for it, one line each."""
    found = []
    codes = {code for code, _ in rows}
    for listed in sorted(set(substitutes) - codes):
        found.append(f"{listed} is listed as a substitute, and the seed holds no such calendar")
    for code, name in rows:
        if name is None:
            continue
        if name not in names:
            found.append(f"{code} carries the ORE name {name!r}, which ORE does not accept")
        elif code in substitutes and names[name] == substitutes[code][0]:
            continue
        elif names[name] != code:
            found.append(f"{code} carries the ORE name {name!r}, which resolves to "
                         f"{names[name] or 'no calendar'}")
    return found


def main():
    rows = calendars(CALENDAR_SEED.read_text())
    found = problems(rows, accepted_names(NAME_SEED.read_text()))
    unnamed = sorted(code for code, name in rows if name is None)
    print(f"{len(rows)} calendars, {len(rows) - len(unnamed)} with an ORE name; "
          f"ORE reads no name for: {', '.join(unnamed) or 'none'}")
    if found:
        sys.exit("\n".join(found))


if __name__ == "__main__":
    main()
