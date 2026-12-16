#!/usr/bin/env python3
"""Move the ORE name of each platform calendar from the generated header into the calendar seed.

Reads the ore_calendar_names table of projects/ores.ore/core/src/domain/ore_calendar_names.hpp
and writes each code's name into the ore_name column of the refdata.calendars seed, null for a
code the table holds no name for. NullCalendar has no row: the platform reserves the code, and
the translation reads it as itself. Run once, before the header is removed.
"""
import re
from pathlib import Path

ROOT = Path(__file__).resolve().parents[7]
HEADER = ROOT / "projects/ores.ore/core/src/domain/ore_calendar_names.hpp"
SEED = ROOT / "projects/ores.sql/populate/refdata/refdata_calendars_seed_populate.sql"

text = HEADER.read_text()
table = text[text.index("ore_calendar_names{{"):text.index("}};")]
names = dict(re.findall(r'\{"([^"]+)", "([^"]+)"\}', table))

seed = SEED.read_text()
columns = "dataset_id, tenant_id, code, version, name, calendar_type, country_code\n"
assert seed.count(columns) == 1, "the column list of the seed changed"
seed = seed.replace(columns, "dataset_id, tenant_id, code, version, name, calendar_type, country_code,\n        ore_name\n")

row = re.compile(r"^(        \(v_dataset_id, v_tenant_id, '([^']+)', .*?)\)([,;])$", re.M)
seen = []
def named(match):
    code = match.group(2)
    seen.append(code)
    name = names.get(code)
    value = "null" if name is None else "'" + name.replace("'", "''") + "'"
    return f"{match.group(1)}, {value}){match.group(3)}"
seed = row.sub(named, seed)
missing = sorted(set(names) - set(seen) - {"NullCalendar"})
assert not missing, f"the header names calendars the seed does not hold: {missing}"
SEED.write_text(seed)
print(f"rows={len(seen)} named={sum(1 for c in seen if c in names)}")
