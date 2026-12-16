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
"""Write the name ORE reads for each platform calendar, from the calendar names data.

Input:  projects/ores.sql/utility/calendar_name_resolutions.json, which
        extract_calendar_names.py derives from ORE's calendar parser; the
        calendar seed, for the platform's calendar codes; and the ISO currency
        seed, for the currency codes.
Output: projects/ores.ore/core/src/domain/ore_calendar_names.hpp, the table
        ore_calendar_name looks a platform calendar up in.

A platform calendar takes only a name from the static map of ORE's
CalendarParser, which ORE reads under every QuantLib version. Names a calendar
gives itself are left out: ORE reads one only when its map constructs that
calendar, which the data does not record. Amended calendars are left out too,
because ORE may adjust them under their own name.

Several names in the map construct one calendar, so one is chosen by the first
of these kinds that holds exactly one candidate:

1. the platform code itself, as TARGET or Japan;
2. an ISO 4217 currency code, as ZAR or GBP;
3. an ISO 10383 market identifier, as XLON;
4. ORE's country-description form, as US-SOFR;
5. an ISO 3166 country code, as DE;
6. the only name there is.

Two candidates of one kind are a tie the rule does not break, and the script
fails rather than choose. A calendar with no name in the map takes the name of
another calendar only where SUBSTITUTES states why, and otherwise is listed in
UNREAD with the reason ORE reads none. A calendar ORE constructs only as an
amended calendar takes that amended calendar's name where AMENDED_ONLY states
why. The script fails on a calendar in none of these, on an entry of either that names no platform calendar, and on an entry
of UNREAD that has gained a name.

The header also holds the other direction, which reading an ORE document needs: every name
the calendar names data resolves to exactly one platform calendar, self-names and amended
calendars included, since ORE reads them all.

NullCalendar, the calendar that never closes, is a platform code with no row in the calendar
seed: the platform reserves it, and the business-day request answers it by its code.

Run with no argument to write the header, and with --check to fail when the
committed header is not what the data gives.
"""
import argparse
import collections
import json
import re
import shutil
import subprocess
import sys
from pathlib import Path

ROOT = Path(__file__).resolve().parents[3]
RESOLUTIONS = ROOT / "projects/ores.sql/utility/calendar_name_resolutions.json"
CALENDAR_SEED = ROOT / "projects/ores.sql/populate/refdata/refdata_calendars_seed_populate.sql"
CURRENCY_SEED = ROOT / "projects/ores.sql/populate/iso/iso_currencies_artefact_populate.sql"
HEADER = ROOT / "projects/ores.ore/core/src/domain/ore_calendar_names.hpp"
PARSER = "OREData/ored/utilities/calendarparser.cpp:"

SUBSTITUTES = {
    "Israel.Settlement": (
        "Israel.TASE",
        "ORE constructs Israel only as the TASE calendar."),
    "Indonesia.BEJ": (
        "Indonesia.IDX",
        "QuantLib constructs the BEJ, JSX and IDX markets from one implementation."),
}

AMENDED_ONLY = {
    "Mauritius": "ORE constructs Mauritius only as the amended calendar MUR.",
    "UnitedArabEmirates": "ORE constructs the UAE calendar only as the amended calendar AED.",
}

UNREAD = {
    "France": "ORE's French calendar is QuantExt's, whose holidays differ from the platform's.",
    "Slovakia": "ORE's calendar parser constructs no Slovak calendar.",
    "US.FOMC": "ORE's calendar parser constructs no FOMC calendar.",
}

RESERVED = ("NullCalendar",)

SEEDED_CODE = re.compile(r"\(v_dataset_id, v_tenant_id, '([^']+)'")
SEEDED_CURRENCY = re.compile(r"\('([A-Z]{3})', '")

KINDS = (
    ("platform code", lambda code, name, currencies: name == code),
    ("currency code", lambda code, name, currencies: name in currencies),
    ("market identifier", lambda code, name, currencies: re.fullmatch(r"X[A-Z]{3}", name)),
    ("country-description",
     lambda code, name, currencies: re.fullmatch(r"[A-Z]{2}-[A-Z]+", name)),
    ("country code", lambda code, name, currencies: re.fullmatch(r"[A-Z]{2}", name)),
)


class RuleError(Exception):
    """The data and the rule disagree: a tie, a gap or a stale list."""


LICENCE = """/* -*- mode: c++; tab-width: 4; indent-tabs-mode: nil; c-basic-offset: 4 -*-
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


def seeded(path, pattern, what):
    found = sorted(set(pattern.findall(path.read_text())))
    if not found:
        sys.exit(f"found no {what} in {path.relative_to(ROOT)}; its layout changed")
    return found


def parser_names(entries, amended_only=AMENDED_ONLY):
    """The names of the parser's static map, by the platform calendar each constructs.

    An amended calendar's names count only for a calendar in amended_only."""
    names = collections.defaultdict(list)
    for entry in entries:
        expression = entry.get("expression")
        if not expression or "," in expression:
            continue
        if not entry.get("source", "").startswith(PARSER):
            continue
        amended = entry.get("construction", "").startswith("AmendedCalendar")
        if amended and expression not in amended_only:
            continue
        names[expression].append(entry["name"])
    return names


def platform_codes(entries, codes):
    """Each name that resolves to exactly one platform calendar, with that calendar's code."""
    found = {}
    for entry in entries:
        name, expression = entry["name"], entry.get("expression")
        if name and expression in codes:
            found[name] = expression
    return sorted(found.items())


def platform_calendar_codes():
    """The platform's calendar codes: the seed's, and the codes the platform reserves."""
    return sorted(set(seeded(CALENDAR_SEED, SEEDED_CODE, "calendar code")) | set(RESERVED))


def ore_to_platform():
    """Each ORE calendar name, by the platform calendar code it stands for."""
    entries = json.loads(RESOLUTIONS.read_text())["names"]
    return dict(platform_codes(entries, set(platform_calendar_codes())))


def choose(code, candidates, currencies):
    """The one name the rule picks for a calendar, or raise naming the tie."""
    for kind, holds in KINDS:
        matched = sorted(name for name in candidates if holds(code, name, currencies))
        if len(matched) == 1:
            return matched[0]
        if matched:
            raise RuleError(f"the calendar {code} has {len(matched)} names of the kind {kind}, "
                            f"{', '.join(matched)}, and the rule breaks no tie")
    if len(candidates) == 1:
        return candidates[0]
    raise RuleError(f"the calendar {code} has the names {', '.join(sorted(candidates))}, "
                    f"and no kind of the rule picks one")


def table(codes, currencies, names, substitutes=SUBSTITUTES, unread=UNREAD,
          amended_only=AMENDED_ONLY):
    """Each platform calendar ORE reads, with its name and why, in code order."""
    for both in sorted(set(substitutes) & set(unread)):
        raise RuleError(f"{both} is listed both as a substitute and as unread; keep one")
    for both in sorted(set(amended_only) & (set(substitutes) | set(unread))):
        raise RuleError(f"{both} is listed as amended only and as a substitute or unread; "
                        f"keep one")
    for listed in sorted(set(substitutes) | set(unread) | set(amended_only)):
        if listed not in codes:
            raise RuleError(f"{listed} is listed in the script, and the platform defines no "
                            f"such calendar")
    rows = []
    for code in sorted(codes):
        if code in unread:
            if names.get(code):
                raise RuleError(f"the calendar {code} is listed as unread, and ORE now reads "
                                f"{', '.join(sorted(names[code]))}; remove it from UNREAD")
            continue
        if code in amended_only:
            if not names.get(code):
                raise RuleError(f"{code} is listed as amended only, and ORE reads no name for it")
            rows.append((code, choose(code, names[code], currencies), amended_only[code]))
        elif names.get(code):
            rows.append((code, choose(code, names[code], currencies), None))
        elif code in substitutes:
            target, reason = substitutes[code]
            if not names.get(target):
                raise RuleError(f"{code} takes the name of {target}, for which ORE reads no name")
            rows.append((code, choose(target, names[target], currencies), reason))
        else:
            raise RuleError(f"ORE reads no name for the calendar {code}; add it to SUBSTITUTES "
                            f"or UNREAD with the reason")
    return rows


def literal(text):
    return '"' + text.replace("\\", "\\\\").replace('"', '\\"') + '"'


def header(rows, imports, unread=UNREAD, amended_only=AMENDED_ONLY):
    lines = [LICENCE, "#ifndef ORES_ORE_CORE_SRC_DOMAIN_ORE_CALENDAR_NAMES_HPP\n"
             "#define ORES_ORE_CORE_SRC_DOMAIN_ORE_CALENDAR_NAMES_HPP\n",
             "#include <array>", "#include <string_view>", "",
             "namespace ores::ore::domain {", "",
             "/**",
             " * @brief A platform calendar and the name ORE's calendar parser reads for it.",
             " */",
             "struct ore_calendar_name_entry final {",
             "    std::string_view code;",
             "    std::string_view ore_name;",
             "};",
             "",
             "/**",
             " * @brief The name ORE reads for each platform calendar it reads at all, in code order.",
             " *",
             " * Generated from calendar_name_resolutions.json by",
             " * projects/ores.sql/utility/generate_ore_calendar_names.py, which states the rule that",
             " * picks one name. Do not edit: the script writes the file, and its --check mode fails",
             " * when the two disagree. ORE reads no name for these platform calendars:",
             " *"]
    for code, reason in sorted(unread.items()):
        lines.append(f" * - {code}: {reason}")
    lines += [" */",
              f"inline constexpr std::array<ore_calendar_name_entry, {len(rows)}> "
              "ore_calendar_names{{"]
    for code, name, reason in rows:
        if code in amended_only:
            lines.append(f"    // Takes its amended calendar's name. {reason}")
        elif reason:
            lines.append(f"    // Takes another calendar's name. {reason}")
        lines.append(f"    {{{literal(code)}, {literal(name)}}},")
    lines += ["}};", "",
              "/**",
              " * @brief Every name ORE reads for one platform calendar, in name order, with that",
              " * calendar's code.",
              " *",
              " * Generated with the table above. A name that resolves to a joint calendar, or to no",
              " * calendar the platform defines, is absent.",
              " */",
              f"inline constexpr std::array<ore_calendar_name_entry, {len(imports)}> "
              "platform_calendar_names{{"]
    for name, code in imports:
        lines.append(f"    {{{literal(code)}, {literal(name)}}},")
    lines += ["}};", "", "}", "", "#endif"]
    text = "\n".join(lines) + "\n"
    # The header is formatted as every other source is, so the format check passes it.
    if shutil.which("clang-format") is None:
        sys.exit("clang-format, which formats the generated header, is not on the PATH; install "
                 "the version the format check uses")
    try:
        return subprocess.run(["clang-format", f"--assume-filename={HEADER}"], input=text,
                              capture_output=True, text=True, check=True).stdout
    except (OSError, subprocess.CalledProcessError) as error:
        sys.exit(f"clang-format, which formats the generated header, failed: {error}")


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--check", action="store_true")
    args = parser.parse_args()
    entries = json.loads(RESOLUTIONS.read_text())["names"]
    codes = platform_calendar_codes()
    try:
        rows = table(codes, set(seeded(CURRENCY_SEED, SEEDED_CURRENCY, "currency code")),
                     parser_names(entries))
    except RuleError as error:
        sys.exit(str(error))
    text = header(rows, platform_codes(entries, set(codes)))
    if args.check:
        if not HEADER.exists() or HEADER.read_text() != text:
            sys.exit(f"not what the calendar names give; run the script: "
                     f"{HEADER.relative_to(ROOT)}")
        return
    HEADER.write_text(text)


if __name__ == "__main__":
    main()
