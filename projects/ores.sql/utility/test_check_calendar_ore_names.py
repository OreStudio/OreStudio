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
"""Tests for projects/ores.sql/utility/check_calendar_ore_names.py.

    python3 projects/ores.sql/utility/test_check_calendar_ore_names.py

The fixtures are inline, except the one test that reads the committed seeds.
"""

import importlib.util
import unittest
from pathlib import Path

MODULE_PATH = Path(__file__).resolve().parent / "check_calendar_ore_names.py"
_spec = importlib.util.spec_from_file_location("check_calendar_ore_names", MODULE_PATH)
check = importlib.util.module_from_spec(_spec)
_spec.loader.exec_module(check)

NAMES = {"USD": "UnitedStates.Settlement", "US": "UnitedStates.Settlement",
         "ILS": "Israel.TASE", "JoinedName": "TARGET,Japan", "Unknown": None}


class ProblemTests(unittest.TestCase):

    def test_a_name_that_resolves_to_its_own_code_passes(self):
        self.assertEqual(check.problems([("UnitedStates.Settlement", "USD")], NAMES, {}), [])

    def test_a_calendar_with_no_name_passes(self):
        self.assertEqual(check.problems([("France", None)], NAMES, {}), [])

    def test_a_name_ore_does_not_accept_is_refused(self):
        found = check.problems([("UnitedStates.Settlement", "USA")], NAMES, {})
        self.assertEqual(len(found), 1)
        self.assertIn("which ORE does not accept", found[0])

    def test_a_name_of_another_calendar_is_refused(self):
        found = check.problems([("Israel.Settlement", "ILS")], NAMES, {})
        self.assertIn("resolves to Israel.TASE", found[0])

    def test_a_name_that_resolves_to_nothing_is_refused(self):
        found = check.problems([("Japan", "Unknown")], NAMES, {})
        self.assertIn("resolves to no calendar", found[0])

    def test_a_listed_substitute_passes(self):
        substitutes = {"Israel.Settlement": ("Israel.TASE", "why")}
        rows = [("Israel.Settlement", "ILS")]
        self.assertEqual(check.problems(rows, NAMES, substitutes), [])

    def test_a_substitute_for_a_calendar_the_seed_lacks_is_refused(self):
        found = check.problems([], NAMES, {"Mars": ("Israel.TASE", "why")})
        self.assertIn("Mars is listed as a substitute", found[0])


class SeedParsingTests(unittest.TestCase):

    COLUMNS = ("    insert into ores_dq_calendars_artefact_tbl (\n"
               "        dataset_id, tenant_id, code, version, name, calendar_type, country_code,\n"
               "        ore_name\n    )\n")

    def test_a_row_is_read_with_its_name(self):
        text = self.COLUMNS + ("        (v_dataset_id, v_tenant_id, 'TARGET', 0, 'TARGET (Euro area)', "
                "'public_holiday', 'ZZ', 'TARGET'),\n"
                "        (v_dataset_id, v_tenant_id, 'France', 0, 'France', "
                "'public_holiday', 'FR', null);\n")
        self.assertEqual(check.calendars(text), [("TARGET", "TARGET"), ("France", None)])

    def test_a_seed_whose_columns_do_not_end_with_the_ore_name_is_refused(self):
        text = ("    insert into ores_dq_calendars_artefact_tbl (\n"
                "        dataset_id, tenant_id, code, version, name, ore_name, calendar_type,\n"
                "        country_code\n    )\n"
                "        (v_dataset_id, v_tenant_id, 'TARGET', 0, 'TARGET (Euro area)', "
                "'TARGET', 'public_holiday', 'ZZ');\n")
        with self.assertRaises(SystemExit):
            check.calendars(text)

    def test_an_accepted_name_is_read_with_its_expression(self):
        text = ("    (ores_utility_system_tenant_id_fn(), 'GBp', null, "
                "'UnitedKingdom.Settlement', 0,\n"
                "    (ores_utility_system_tenant_id_fn(), 'Mars', null, null, 0,\n")
        self.assertEqual(check.accepted_names(text),
                         {"GBp": "UnitedKingdom.Settlement", "Mars": None})


class CommittedDataTests(unittest.TestCase):

    def test_the_committed_seeds_agree(self):
        rows = check.calendars(check.CALENDAR_SEED.read_text())
        names = check.accepted_names(check.NAME_SEED.read_text())
        self.assertEqual(check.problems(rows, names), [])
        self.assertIn(("UnitedStates.Settlement", "USD"), rows)


if __name__ == "__main__":
    unittest.main()
