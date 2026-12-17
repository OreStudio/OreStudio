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
"""Resolve the calendar names ORE accepts to the calendars the platform defines.

An ORE document names a calendar in ORE's words: UK, GBP, London stock exchange.
The platform defines calendars under codes that follow QuantLib: the class, and
the market when the class has several, as in UnitedKingdom.Exchange. This script
derives the calendar each name stands for, from two sources.

ORE's CalendarParser holds a static map from a name to the QuantLib calendar it
constructs, and then adds the name every one of those calendars gives itself.
The first is read from calendarparser.cpp. The second is read from QuantLib's
calendar headers, where each implementation states its name, and from the
sources, where the constructor picks an implementation for a market.

A name resolves when the calendar ORE constructs for it is one the platform
defines. A joint calendar resolves to its members joined by commas, which is the
expression the business-day request of refdata reads. An amended calendar is a
copy of the calendar it wraps, under a name a document can adjust, so it
resolves to that calendar.

Three kinds of name do not resolve, and each records why: a name that neither
source gives, a calendar the platform does not define, and a construction this
script cannot read.

ORE constructs some calendars from QuantExt and not from QuantLib. The platform
defines one calendar under each code, so such a name resolves to the code when
the platform defines it and compare_quantext_calendars.py finds the holidays of
the two equal. The entry then records the QuantExt class it came from. A name
whose QuantExt calendar differs does not resolve, and records why.

The result, calendar_name_resolutions.json beside this file, is derived, and so
is the calendar_expression column of the seed of the calendar names, which this
script writes from it: run this script again when ORE or the calendar seed
changes, and read the counts it prints.

    extract_calendar_names.py [--ore /path/to/ORE/Engine]

The ORE checkout comes from --ore, else from the environment variable
ORES_ORE_ENGINE, else from the default the other extractors use.
"""

import argparse
import glob
import json
import os
import re
import sys

import compare_quantext_calendars

DEFAULT_ORE = os.environ.get("ORES_ORE_ENGINE", "/home/marco/Vault/Development/ORE/Engine")
PARSER = "OREData/ored/utilities/calendarparser.cpp"
QUANTLIB_CALENDARS = "QuantLib/ql/time/calendars"
QUANTEXT_CALENDARS = "QuantExt/qle/calendars"
HERE = os.path.dirname(os.path.abspath(__file__))
SQL_ROOT = os.path.dirname(HERE)
CALENDAR_SEED = os.path.join(SQL_ROOT, "populate", "refdata", "refdata_calendars_seed_populate.sql")
NAME_SEED = os.path.join(SQL_ROOT, "populate", "refdata", "refdata_calendar_names_populate.sql")
OUT = os.path.join(HERE, "calendar_name_resolutions.json")

# The calendar that never closes. The platform defines no rows for it; the
# business-day request of refdata answers it by its code.
NULL_CALENDAR = "NullCalendar"

SEEDED_CODE = re.compile(r"\(v_dataset_id, v_tenant_id, '([^']+)'")
SEEDED_NAME = re.compile(r"\(ores_utility_system_tenant_id_fn\(\), '([^']+)',")
SEEDED_ROW = re.compile(
    r"\(ores_utility_system_tenant_id_fn\(\), '([^']+)', null,(?: (?:null|'[^']*'),)? 0,")
SEED_COLUMNS = re.compile(r"tenant_id, code, description,(?: calendar_expression,)? version,")
MAP_ENTRY = re.compile(r'^\s*\{"([^"]*)",\s*(.*?)\},?\s*(?://.*)?$')
CALENDAR_CLASS = re.compile(r"class (\w+) : public Calendar \{")
IMPLEMENTATION = re.compile(r"class (\w*)Impl\b")
SELF_NAME = re.compile(r'name\(\) const override \{\s*return "([^"]*)"')
DEFAULT_MARKET = r"\(Market(?: \w+)? = (\w+)\)"
MARKET_CASE = re.compile(r"((?:case \w+:\s*)+)impl_ = (\w+);")
CASE_LABEL = re.compile(r"case (\w+):")
IMPLEMENTATION_VARIABLE = re.compile(
    r"(\w+)(?:\(\s*new|\s*=\s*ext::make_shared<)\s*\w+::(\w*)Impl\b")
CONSTRUCTION = re.compile(r"(QuantLib::|QuantExt::)?(\w+)\((?:[\w:]+::)?(\w*)\)")


def read_quantlib(directory):
    """The default market of each calendar class, and the name each market gives itself."""
    default_market = {}
    display_name = {}
    for header in sorted(glob.glob(os.path.join(directory, "*.hpp"))):
        text = open(header, encoding="utf-8").read()
        found = CALENDAR_CLASS.search(text)
        if not found:
            continue
        cls = found.group(1)
        names = {}
        declared = list(IMPLEMENTATION.finditer(text))
        for at, impl in enumerate(declared):
            end = declared[at + 1].start() if at + 1 < len(declared) else len(text)
            self_name = SELF_NAME.search(text, impl.end(), end)
            if self_name:
                names[impl.group(1).lower()] = self_name.group(1)
        default = re.search(cls + DEFAULT_MARKET, text)
        default_market[cls] = default.group(1) if default else None
        source = header[:-4] + ".cpp"
        body = open(source, encoding="utf-8").read() if os.path.exists(source) else ""
        variables = {variable: impl.lower() for variable, impl in IMPLEMENTATION_VARIABLE.findall(body)}
        cases = MARKET_CASE.findall(body)
        for labels, variable in cases:
            if variables.get(variable) not in names:
                continue
            for market in CASE_LABEL.findall(labels):
                display_name[(cls, market)] = names[variables[variable]]
        if not cases and len(names) == 1:
            display_name[(cls, default_market[cls] or "")] = next(iter(names.values()))
    return default_market, display_name


def split_arguments(text):
    """The arguments of a call, split at the commas that are not inside a call."""
    parts, depth, start = [], 0, 0
    for at, char in enumerate(text):
        if char == "(":
            depth += 1
        elif char == ")":
            depth -= 1
        elif char == "," and depth == 0:
            parts.append(text[start:at].strip())
            start = at + 1
    parts.append(text[start:].strip())
    return parts


class Resolver:
    def __init__(self, codes, default_market):
        self.codes = codes
        self.default_market = default_market

    def code_of(self, cls, market):
        """The platform's code of a calendar class and market, or None."""
        market = market or self.default_market.get(cls) or ""
        if market and f"{cls}.{market}" in self.codes:
            return f"{cls}.{market}"
        if cls in self.codes and (not market or market == self.default_market.get(cls)):
            return cls
        return None

    def resolve(self, expression):
        """(platform expression, QuantExt class, reason) of an ORE construction."""
        expression = expression.strip()
        wrapper = re.fullmatch(r"(?:QuantExt::)?(AmendedCalendar|JointCalendar)\((.*)\)", expression)
        if wrapper and wrapper.group(1) == "AmendedCalendar":
            return self.resolve(split_arguments(wrapper.group(2))[0])
        if wrapper:
            members = [self.resolve(member) for member in split_arguments(wrapper.group(2))]
            for _, _, reason in members:
                if reason:
                    return None, None, reason
            quantext = next((q for _, q, _ in members if q), None)
            return ",".join(code for code, _, _ in members), quantext, None
        found = CONSTRUCTION.fullmatch(expression)
        if not found:
            return None, None, "the construction is not one this script reads"
        namespace, cls, market = found.groups()
        if cls == NULL_CALENDAR:
            return NULL_CALENDAR, None, None
        code = self.code_of(cls, market)
        if code is None:
            return None, None, "the platform defines no such calendar"
        if namespace != "QuantExt::":
            return code, None, None
        differs = compare_quantext_calendars.difference(cls)
        if differs:
            return None, None, differs
        return code, cls, None


def render_seed(entries):
    """Writes what each name stands for into the seed of the calendar names."""
    stands_for = {entry["name"]: entry["expression"] for entry in entries}

    def row(found):
        expression = stands_for[found.group(1)]
        value = "null" if expression is None else f"'{expression}'"
        return f"(ores_utility_system_tenant_id_fn(), '{found.group(1)}', null, {value}, 0,"

    text = open(NAME_SEED, encoding="utf-8").read()
    text = SEED_COLUMNS.sub("tenant_id, code, description, calendar_expression, version,", text)
    text = SEEDED_ROW.sub(row, text)
    with open(NAME_SEED, "w", encoding="utf-8") as out:
        out.write(text)


def main():
    parser = argparse.ArgumentParser(description=__doc__.split("\n")[0])
    parser.add_argument("--ore", default=DEFAULT_ORE)
    args = parser.parse_args()

    codes = set(SEEDED_CODE.findall(open(CALENDAR_SEED, encoding="utf-8").read()))
    names = sorted(set(SEEDED_NAME.findall(open(NAME_SEED, encoding="utf-8").read())))
    warning = compare_quantext_calendars.engine_commit_warning(args.ore)
    if warning:
        print(f"warning: {warning}", file=sys.stderr)
    default_market, display_name = read_quantlib(os.path.join(args.ore, QUANTLIB_CALENDARS))
    resolver = Resolver(codes, default_market)

    held = {}
    for number, line in enumerate(open(os.path.join(args.ore, PARSER), encoding="utf-8"), start=1):
        found = MAP_ENTRY.match(line)
        if found:
            held.setdefault(found.group(1), (found.group(2).strip(), number))

    # The name each defined calendar gives itself, which the parser adds to its map.
    # Several markets of a class can share one implementation, and so one name:
    # they are one calendar under several codes. The market the constructor
    # lists first gives the code.
    self_named = {}
    for (cls, market), name in display_name.items():
        code = resolver.code_of(cls, market)
        if code:
            self_named.setdefault(name, (code, f"{cls}.hpp", QUANTLIB_CALENDARS))

    # A QuantExt calendar gives itself a name too, and the parser adds it. The
    # name stands for what the parser's own names of that class resolve to, so
    # a QuantExt class whose holidays differ from the platform's gains nothing.
    resolved_classes = {}
    for construction, _ in held.values():
        found = CONSTRUCTION.fullmatch(construction.strip())
        expression, _, reason = resolver.resolve(construction)
        if found and expression and not reason:
            resolved_classes.setdefault(found.group(2), expression)
    _, quantext_names = read_quantlib(os.path.join(args.ore, QUANTEXT_CALENDARS))
    for (cls, _), name in quantext_names.items():
        if cls in resolved_classes:
            self_named.setdefault(name, (resolved_classes[cls], f"{cls}.hpp", QUANTEXT_CALENDARS))

    entries = []
    for name in names:
        entry = {"name": name, "expression": None}
        if name in held:
            construction, line = held[name]
            expression, quantext, reason = resolver.resolve(construction)
            entry.update({"expression": expression, "source": f"{PARSER}:{line}",
                          "construction": construction})
            if quantext:
                entry["quantext"] = quantext
            if reason:
                entry["reason"] = reason
        elif name in self_named:
            code, header, directory = self_named[name]
            entry.update({"expression": code, "source": f"{directory}/{header.lower()}"})
        else:
            entry["reason"] = "neither the map of the calendar parser of ORE nor a calendar the platform defines gives this name"
        entries.append(entry)

    with open(OUT, "w", encoding="utf-8") as out:
        json.dump({"names": entries}, out, indent=2, ensure_ascii=False)
        out.write("\n")

    # The business-day request splits an expression on commas and reads a
    # joint calendar in brackets, so a name that holds either cannot be found.
    unreadable = [e["name"] for e in entries if any(c in e["name"] for c in ",()")]
    if unreadable:
        sys.exit(f"names the business-day request cannot read as one member: {unreadable}")

    render_seed(entries)

    resolved = sum(1 for e in entries if e["expression"])
    reasons = {}
    for e in entries:
        if not e["expression"]:
            reasons[e["reason"]] = reasons.get(e["reason"], 0) + 1
    print(f"{len(entries)} names, {resolved} resolved, {len(entries) - resolved} not resolved")
    for reason, count in sorted(reasons.items()):
        print(f"  {count:4d}  {reason}")
    print(f"  {sum(1 for e in entries if e.get('quantext')):4d}  resolved from a QuantExt class")


if __name__ == "__main__":
    main()
