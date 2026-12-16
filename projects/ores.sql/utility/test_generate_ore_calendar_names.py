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
"""Tests for projects/ores.sql/utility/generate_ore_calendar_names.py.

    python3 projects/ores.sql/utility/test_generate_ore_calendar_names.py

The fixtures are inline, so the tests never depend on the committed data.
"""

import importlib.util
import json
import unittest
from pathlib import Path

MODULE_PATH = Path(__file__).resolve().parent / "generate_ore_calendar_names.py"
_spec = importlib.util.spec_from_file_location("generate_ore_calendar_names", MODULE_PATH)
generator = importlib.util.module_from_spec(_spec)
_spec.loader.exec_module(generator)

PARSER = generator.PARSER + "1"
CURRENCIES = {"ZAR", "GBP", "USD"}


def entry(name, expression, source=PARSER, construction="Calendar()"):
    return {"name": name, "expression": expression, "source": source,
            "construction": construction}


def names(*entries, amended_only=None):
    return generator.parser_names(entries, amended_only or {})


class ChooseTests(unittest.TestCase):

    def test_currency_code_wins_over_country_codes(self):
        found = names(entry("ZA", "SouthAfrica"), entry("ZAF", "SouthAfrica"),
                      entry("ZAR", "SouthAfrica"), entry("SA", "SouthAfrica"))
        rows = generator.table(["SouthAfrica"], CURRENCIES, found, {}, {}, {})
        self.assertEqual(rows, [("SouthAfrica", "ZAR", None)])

    def test_platform_code_wins_over_currency_code(self):
        found = names(entry("TARGET", "TARGET"), entry("EUR", "TARGET"))
        rows = generator.table(["TARGET"], CURRENCIES | {"EUR"}, found, {}, {}, {})
        self.assertEqual(rows, [("TARGET", "TARGET", None)])

    def test_two_names_of_one_kind_are_refused(self):
        found = names(entry("GBP", "UnitedKingdom.Settlement"),
                      entry("USD", "UnitedKingdom.Settlement"))
        with self.assertRaisesRegex(generator.RuleError,
                                    "UnitedKingdom.Settlement has 2 names of the kind currency"):
            generator.table(["UnitedKingdom.Settlement"], CURRENCIES, found, {}, {}, {})

    def test_self_names_and_amended_calendars_are_not_candidates(self):
        found = names(entry("South Africa", "SouthAfrica", source="QuantLib/x.hpp"),
                      entry("ZAX", "SouthAfrica", construction='AmendedCalendar(x, "ZAX")'),
                      entry("ZA", "SouthAfrica"))
        rows = generator.table(["SouthAfrica"], CURRENCIES, found, {}, {}, {})
        self.assertEqual(rows, [("SouthAfrica", "ZA", None)])


class GapTests(unittest.TestCase):

    def test_an_unlisted_gap_is_refused(self):
        with self.assertRaisesRegex(generator.RuleError, "no name for the calendar Slovakia"):
            generator.table(["Slovakia"], CURRENCIES, names(), {}, {}, {})

    def test_a_listed_gap_is_left_out(self):
        rows = generator.table(["Slovakia"], CURRENCIES, names(), {}, {"Slovakia": "none"}, {})
        self.assertEqual(rows, [])

    def test_a_listed_gap_that_gained_a_name_is_refused(self):
        found = names(entry("SK", "Slovakia"))
        with self.assertRaisesRegex(generator.RuleError, "ORE now reads SK"):
            generator.table(["Slovakia"], CURRENCIES, found, {}, {"Slovakia": "none"}, {})

    def test_a_substitute_takes_its_targets_name(self):
        found = names(entry("ILS", "Israel.TASE"))
        rows = generator.table(["Israel.Settlement", "Israel.TASE"], CURRENCIES | {"ILS"}, found,
                               {"Israel.Settlement": ("Israel.TASE", "why")}, {}, {})
        self.assertEqual(rows, [("Israel.Settlement", "ILS", "why"),
                                ("Israel.TASE", "ILS", None)])

    def test_an_amended_only_calendar_takes_its_amended_name(self):
        amended = {"Mauritius": "why"}
        found = names(entry("MUR", "Mauritius", construction='AmendedCalendar(x, "MUR")'),
                      amended_only=amended)
        rows = generator.table(["Mauritius"], CURRENCIES | {"MUR"}, found, {}, {}, amended)
        self.assertEqual(rows, [("Mauritius", "MUR", "why")])

    def test_an_amended_only_calendar_with_no_name_is_refused(self):
        with self.assertRaisesRegex(generator.RuleError, "Mauritius is listed as amended only"):
            generator.table(["Mauritius"], CURRENCIES, names(), {}, {}, {"Mauritius": "why"})

    def test_a_listing_of_an_undefined_calendar_is_refused(self):
        with self.assertRaisesRegex(generator.RuleError, "Mars is listed"):
            generator.table([], CURRENCIES, names(), {}, {"Mars": "none"}, {})

    def test_a_calendar_listed_as_substitute_and_unread_is_refused(self):
        with self.assertRaisesRegex(generator.RuleError, "both as a substitute and as unread"):
            generator.table(["Israel.Settlement", "Israel.TASE"], CURRENCIES, names(),
                            {"Israel.Settlement": ("Israel.TASE", "why")},
                            {"Israel.Settlement": "none"}, {})


class PlatformCodeTests(unittest.TestCase):

    def test_every_name_of_one_calendar_resolves_to_its_code(self):
        found = generator.platform_codes(
            [entry("ZAR", "SouthAfrica"), entry("South Africa", "SouthAfrica", source="x.hpp"),
             entry("US,UK", "UnitedStates.Settlement,UnitedKingdom.Settlement"),
             entry("AED", None), entry("ZZZ", "Mars")],
            {"SouthAfrica", "UnitedStates.Settlement", "UnitedKingdom.Settlement"})
        self.assertEqual(found, [("South Africa", "SouthAfrica"), ("ZAR", "SouthAfrica")])


class CommittedDataTests(unittest.TestCase):

    def test_the_null_calendar_is_a_platform_code(self):
        self.assertIn("NullCalendar", generator.platform_calendar_codes())

    def test_every_output_name_comes_from_the_parsers_map(self):
        entries = json.loads(generator.RESOLUTIONS.read_text())["names"]
        read = {e["name"] for e in entries if e.get("source", "").startswith(generator.PARSER)}
        rows = generator.table(
            generator.platform_calendar_codes(),
            set(generator.seeded(generator.CURRENCY_SEED, generator.SEEDED_CURRENCY, "currency")),
            generator.parser_names(entries))
        self.assertTrue(rows)
        self.assertEqual({name for _, name, _ in rows} - read, set())


if __name__ == "__main__":
    unittest.main()
