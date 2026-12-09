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
"""Compares the QuantExt calendars ORE constructs with the platform calendars.

ORE constructs 13 calendar names from a QuantExt class, and each resolves to
the platform calendar of the same code, which follows QuantLib. This script
states the holiday rules of each QuantExt class, as its source file has them,
and compares the holidays they give with the days the platform seeds for the
calendar, over the years the seed covers.

Usage: compare_quantext_calendars.py

The rules are transcribed from QuantExt/qle/calendars/austria.cpp,
switzerland.cpp and france.cpp of the Engine tree at a092efc5b. NewZealand has
no QuantExt class: QuantExt::NewZealand() is QuantLib's class, seen through the
namespace, so it needs no comparison.

extract_calendar_names.py asks difference() of this module before it lets a
name of a QuantExt class resolve to the platform calendar.
"""

import datetime
import pathlib
import re
import sys

SEED = (pathlib.Path(__file__).resolve().parents[1] / "populate" / "refdata" /
        "refdata_calendar_exceptions_seed_populate.sql")


def easter_monday(year):
    """The Monday after Easter Sunday, by the anonymous Gregorian algorithm."""
    a, b, c = year % 19, year // 100, year % 100
    d, e = b // 4, b % 4
    g = (8 * b + 13) // 25
    h = (19 * a + b - d - g + 15) % 30
    i, k = c // 4, c % 4
    l = (32 + 2 * e + 2 * i - h - k) % 7
    m = (a + 11 * h + 19 * l) // 433
    month = (h + l - 7 * m + 90) // 25
    day = (h + l - 7 * m + 33 * month + 19) % 32
    return datetime.date(year, month, day) + datetime.timedelta(days=1)


# One entry per QuantExt class: the platform code its names resolve to, the
# fixed days and the days counted from Easter Monday of its settlement
# implementation.
QUANTEXT = {
    "Austria": ("Austria",
                [(1, 1), (6, 1), (1, 5), (15, 8), (26, 10), (1, 11), (8, 12), (25, 12), (26, 12)],
                [0, 38, 49, 59]),
    "Switzerland": ("Switzerland",
                    [(1, 1), (2, 1), (1, 5), (1, 8), (25, 12), (26, 12)],
                    [-3, 0, 38, 49]),
    "France": ("France",
               [(1, 1), (1, 5), (8, 5), (14, 7), (15, 8), (1, 11), (11, 11), (25, 12), (26, 12)],
               [-3, 0, 38, 49]),
}

# QuantExt declares no class of this name: the construction reaches QuantLib's
# class through the namespace, so the pair is one calendar.
QUANTLIB_THROUGH_QUANTEXT = {"NewZealand"}


def seeded():
    """The seeded holidays of each platform calendar: code to a set of dates."""
    rows = re.findall(r"\('([^']+)','(\d{4})-(\d\d)-(\d\d)',false\)", SEED.read_text())
    result = {}
    for code, year, month, day in rows:
        result.setdefault(code, set()).add(datetime.date(int(year), int(month), int(day)))
    return result


def compare(cls, platform):
    """(first year, last year, QuantExt holidays, platform holidays) of one class."""
    code, fixed_days, offsets = QUANTEXT[cls]
    days = platform[code]
    first, last = min(days).year, max(days).year
    quantext = set()
    for year in range(first, last + 1):
        monday = easter_monday(year)
        candidates = [datetime.date(year, month, day) for day, month in fixed_days]
        candidates += [monday + datetime.timedelta(days=offset) for offset in offsets]
        quantext.update(d for d in candidates if d.weekday() < 5)
    return first, last, quantext, days


def difference(cls):
    """Why the names of a QuantExt class cannot stand for the platform calendar
    of the same code, or None when the two agree."""
    if cls in QUANTLIB_THROUGH_QUANTEXT:
        return None
    if cls not in QUANTEXT:
        return "the QuantExt calendar is not compared with the platform calendar of the same code"
    _, _, quantext, days = compare(cls, seeded())
    if quantext == days:
        return None
    return "the QuantExt calendar differs in holidays from the platform calendar of the same code"


def rule_of(day, offsets):
    """The rule a holiday comes from, for the report: a day counted from Easter
    Monday when the class counts that day, else a fixed day."""
    offset = (day - easter_monday(day.year)).days
    if offset in offsets:
        return f"Easter Monday {offset:+d}"
    return f"{day.day} {day.strftime('%B')}"


def main():
    platform = seeded()
    for cls in QUANTEXT:
        code, _, offsets = QUANTEXT[cls]
        first, last, quantext, days = compare(cls, platform)
        only_quantext = sorted(quantext - days)
        only_platform = sorted(days - quantext)
        print(f"QuantExt::{cls} against platform {code}, {first} to {last}: "
              f"{len(quantext)} and {len(days)} holidays on weekdays, "
              f"{len(only_quantext)} only in QuantExt, {len(only_platform)} only in the platform")
        for label, dates, counted in (("QuantExt", only_quantext, offsets),
                                      ("the platform", only_platform, [])):
            by_rule = {}
            for day in dates:
                by_rule.setdefault(rule_of(day, counted), []).append(day)
            for rule, group in sorted(by_rule.items()):
                print(f"  only in {label}: {rule}, {len(group)} days, first {group[0]}")
    for cls in sorted(QUANTLIB_THROUGH_QUANTEXT):
        print(f"QuantExt::{cls} is QuantLib's class: nothing to compare")
    return 0


if __name__ == "__main__":
    sys.exit(main())
