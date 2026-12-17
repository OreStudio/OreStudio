#!/usr/bin/env python3
# -*- coding: utf-8 -*-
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
"""Tests for projects/ores.seeder/datasets/conventions/generate_sql.py.

Run with the project venv:

    ./projects/ores.codegen/venv/bin/python projects/ores.seeder/datasets/conventions/test_generate_sql.py

Every fixture is a tiny inline canonical TSV and a tiny inline index map, so
the tests never depend on the ORE corpus or on the committed map.
"""

import importlib.util
import re
import tempfile
import unittest
from pathlib import Path

MODULE_PATH = Path(__file__).resolve().parent / "generate_sql.py"
_spec = importlib.util.spec_from_file_location("ore_conventions_generate", MODULE_PATH)
generate_dq_seed = importlib.util.module_from_spec(_spec)
_spec.loader.exec_module(generate_dq_seed)

EURIBOR_URI = "oresmd://ir/EUR?type=fixing&index=ibor&name=EURIBOR&tenor=6M"


def write(path: Path, text: str) -> None:
    path.write_text(text, encoding="utf-8")


class GenerateDqSeedIndexMapTest(unittest.TestCase):
    def setUp(self):
        self.tmp = tempfile.TemporaryDirectory()
        self.root = Path(self.tmp.name)
        self.tsv = self.root / "conventions-canonical.tsv"
        write(
            self.tsv,
            "kind\tid\tsignature\tvariant_count\tdecided_by\taliases\n"
            f"FRA\tEUR-6M-FRA\tIndex=EUR-EURIBOR-6M\t1\tonly-variant\t\n",
        )
        self.map = self.root / "oresmd_index_map.tsv"

    def tearDown(self):
        self.tmp.cleanup()

    def test_a_name_on_the_map_seeds_its_uri(self):
        write(self.map, f"EUR-EURIBOR-6M\t{EURIBOR_URI}\n")

        seeded, per_kind, _ = generate_dq_seed.generate(self.tsv, self.map)

        self.assertEqual(seeded, ["FRA"])
        (_, values, _, _), = per_kind["FRA"]
        self.assertEqual(values["oresmd_uri"], f"'{EURIBOR_URI}'")

    def test_a_name_missing_from_the_map_fails_and_names_it(self):
        write(self.map, "USD-SOFR\t" + EURIBOR_URI + "\n")

        with self.assertRaises(generate_dq_seed.GenError) as raised:
            generate_dq_seed.generate(self.tsv, self.map)

        self.assertIn("EUR-EURIBOR-6M", str(raised.exception))
        self.assertIn("FRA", str(raised.exception))

    def test_an_index_kind_seeds_its_own_id_as_the_uri(self):
        write(
            self.tsv,
            "kind\tid\tsignature\tvariant_count\tdecided_by\taliases\n"
            f"IborIndex\tEUR-EURIBOR-6M\t\t1\tonly-variant\t\n",
        )
        write(self.map, f"EUR-EURIBOR-6M\t{EURIBOR_URI}\n")

        _, per_kind, _ = generate_dq_seed.generate(self.tsv, self.map)

        (_, values, _, _), = per_kind["IborIndex"]
        self.assertEqual(values["oresmd_uri"], f"'{EURIBOR_URI}'")

    def test_a_map_line_that_is_not_a_pair_is_refused(self):
        write(self.map, f"EUR-EURIBOR-6M={EURIBOR_URI}\n")

        with self.assertRaises(generate_dq_seed.GenError) as raised:
            generate_dq_seed.generate(self.tsv, self.map)

        self.assertIn("oresmd_index_map.tsv", str(raised.exception))

    def test_the_dumped_index_names_are_the_ones_the_map_must_cover(self):
        write(self.map, f"EUR-EURIBOR-6M\t{EURIBOR_URI}\n")

        dump = self.root / "index_names.txt"
        rc = generate_dq_seed.main(
            ["--tsv", str(self.tsv), "--dump-index-names", str(dump)]
        )

        self.assertEqual(rc, 0)
        self.assertEqual(dump.read_text(encoding="utf-8"), "EUR-EURIBOR-6M\n")


class GenerateDqSeedCompositeTest(unittest.TestCase):
    """The atomised convention stages into the central and part tables."""

    def setUp(self):
        self.tmp = tempfile.TemporaryDirectory()
        self.root = Path(self.tmp.name)
        self.tsv = self.root / "conventions-canonical.tsv"
        write(
            self.tsv,
            "kind\tid\tsignature\tvariant_count\tdecided_by\taliases\n"
            "TenorBasisSwap\tTBS-PAY\t"
            "PayIndex=EUR-EURIBOR-6M ; ReceiveIndex=EUR-EURIBOR-3M ; "
            "ReceiveFrequency=3M ; SpreadOnRec=true\t1\tonly-variant\t\n"
            "TenorBasisSwap\tTBS-LS\t"
            "LongIndex=EUR-EURIBOR-6M ; ShortIndex=EUR-EURIBOR-3M ; "
            "ShortPayTenor=3M ; SpreadOnShort=true\t1\tonly-variant\t\n",
        )
        self.map = self.root / "oresmd_index_map.tsv"
        write(
            self.map,
            f"EUR-EURIBOR-6M\t{EURIBOR_URI}\n"
            "EUR-EURIBOR-3M\toresmd://ir/EUR?type=fixing&index=ibor"
            "&name=EURIBOR&tenor=3M\n",
        )

    def tearDown(self):
        self.tmp.cleanup()

    def test_a_row_stages_a_central_row_and_its_part_row(self):
        seeded, per_kind, _ = generate_dq_seed.generate(self.tsv, self.map)

        self.assertEqual(seeded, ["TenorBasisSwap"])
        central, pay_receive, long_short = per_kind["TenorBasisSwap"]

        # The central row stages the identity, never a uuid or a party.
        self.assertEqual(
            central["columns"],
            ["dataset_id", "tenant_id", "kind_code", "name", "oresmd_uri"],
        )
        self.assertEqual(len(central["rows"]), 2)
        self.assertEqual(central["rows"][0][2], "'TENOR_BASIS_SWAP'")
        self.assertEqual(central["rows"][0][3], "'TBS-PAY'")
        # The kind names two indices, so the central row stages no URI: the
        # live write path leaves the column null for every kind.
        self.assertEqual(central["rows"][0][4], "null")
        self.assertEqual(central["rows"][1][3], "'TBS-LS'")
        self.assertEqual(central["rows"][1][4], "null")

        # The part names the central row and holds its own fields.
        self.assertEqual(pay_receive["table"],
                         "ores_dq_tenor_basis_swap_pay_receives_artefact_tbl")
        self.assertEqual(len(pay_receive["rows"]), 1)
        pay = dict(zip(pay_receive["columns"], pay_receive["rows"][0]))
        self.assertEqual(pay["convention_name"], "'TBS-PAY'")
        self.assertEqual(pay["kind_code"], "'TENOR_BASIS_SWAP'")
        self.assertEqual(pay["pay_index"], "'EUR-EURIBOR-6M'")
        self.assertEqual(pay["receive_index"], "'EUR-EURIBOR-3M'")
        self.assertEqual(pay["receive_frequency"], "'3M'")
        self.assertEqual(pay["spread_on_rec"], "'true'")

        self.assertEqual(len(long_short["rows"]), 1)
        ls = dict(zip(long_short["columns"], long_short["rows"][0]))
        self.assertEqual(ls["convention_name"], "'TBS-LS'")
        self.assertEqual(ls["long_index"], "'EUR-EURIBOR-6M'")
        self.assertEqual(ls["short_pay_tenor"], "'3M'")
        self.assertEqual(ls["spread_on_short"], "'true'")

    def test_the_form_is_the_mappers_choice(self):
        """IncludeSpread alone must not decide the form."""
        write(
            self.tsv,
            "kind\tid\tsignature\tvariant_count\tdecided_by\taliases\n"
            "TenorBasisSwap\tTBS-LS\t"
            "IncludeSpread=false ; LongIndex=EUR-EURIBOR-6M ; "
            "ShortIndex=EUR-EURIBOR-3M\t1\tonly-variant\t\n",
        )

        _, per_kind, _ = generate_dq_seed.generate(self.tsv, self.map)

        _, pay_receive, long_short = per_kind["TenorBasisSwap"]
        self.assertEqual(pay_receive["rows"], [])
        self.assertEqual(len(long_short["rows"]), 1)

    def test_every_block_guards_its_own_table(self):
        """A block added after the dataset was seeded must still seed.

        The old seed returned early when one table held rows, so a block added
        later to an already-seeded dataset was never written. Each block now
        checks its own table, and a shared table checks the kind too.
        """
        seeded, per_kind, _ = generate_dq_seed.generate(self.tsv, self.map)

        sql = generate_dq_seed.render(seeded, per_kind, "A methodology.")

        self.assertNotIn("return;", sql)
        self.assertEqual(sql.count("if not exists ("), 3)
        self.assertIn(
            "select 1 from ores_dq_conventions_artefact_tbl\n"
            "        where dataset_id = v_dataset_id "
            "and kind_code = 'TENOR_BASIS_SWAP'",
            sql,
        )
        for table in (
            "ores_dq_tenor_basis_swap_pay_receives_artefact_tbl",
            "ores_dq_tenor_basis_swap_long_shorts_artefact_tbl",
        ):
            self.assertIn(
                f"select 1 from {table}\n"
                "        where dataset_id = v_dataset_id\n",
                sql,
            )


class CommittedDayCountsTest(unittest.TestCase):
    """The committed set against the trade builders' day count table.

    A builder refuses a convention whose day count has no trade code, so a row
    added to conventions.tsv with a new day count would stop trade generation.
    This reads the committed files on purpose.
    """

    def test_every_day_count_the_set_states_has_a_trade_code(self):
        here = Path(__file__).resolve().parent
        checkout = here.parents[3]
        table = (checkout / "projects/ores.trading/api/include/ores.trading.api/builders/"
                 "day_count.hpp").read_text()
        coded = set(re.findall(r'\{"([^"]+)", "[^"]+"\}', table))
        self.assertTrue(coded, "the trade day count table states no day count")

        stated = set()
        for value in re.findall(r"DayCount[A-Za-z]*=([^;\t]+)",
                                (here / "conventions.tsv").read_text()):
            canonical = generate_dq_seed.DAY_COUNTER.get(value.strip())
            if canonical is not None:
                stated.add(canonical)
        self.assertTrue(stated, "the set states no day count")
        self.assertEqual(stated - coded, set())

CODES = {"NullCalendar": "NullCalendar", "TARGET": "TARGET", "US": "UnitedStates.Settlement",
         "UK": "UnitedKingdom", "India": None}
CODES = {name: code for name, code in CODES.items() if code}


class GenerateDqSeedCalendarTest(unittest.TestCase):
    def setUp(self):
        self.tmp = tempfile.TemporaryDirectory()
        self.root = Path(self.tmp.name)
        self.tsv = self.root / "conventions-canonical.tsv"
        self.map = self.root / "oresmd_index_map.tsv"
        write(self.map, "")

    def tearDown(self):
        self.tmp.cleanup()

    def generate(self, *lines):
        write(self.tsv, "kind\tid\tsignature\tvariant_count\tdecided_by\taliases\n"
              + "".join(f"{line}\t1\tonly-variant\t\n" for line in lines))
        return generate_dq_seed.generate(self.tsv, self.map, codes=CODES)

    def test_an_ore_name_is_staged_as_its_platform_code(self):
        _, per_kind, refused = self.generate("CDS\tUSD-CDS\tCalendar=US")

        (_, values, _, _), = per_kind["CDS"]
        self.assertEqual(values["calendar"], "'UnitedStates.Settlement'")
        self.assertEqual(refused, [])

    def test_a_joint_calendar_is_staged_as_one_member_row_each(self):
        write(self.map, f"USD-LIBOR-3M\t{EURIBOR_URI}\n")
        _, per_kind, _ = self.generate(
            "IborIndex\tUSD-LIBOR-3M\tFixingCalendar=JoinHolidays(US, UK)")

        (_, values, _, members), = per_kind["IborIndex"]
        self.assertNotIn("fixing_calendar", values)
        self.assertEqual(members, ["UnitedStates.Settlement", "UnitedKingdom"])
        block = generate_dq_seed._member_block("IborIndex", per_kind["IborIndex"])
        self.assertEqual(block["table"],
                         "ores_dq_ibor_index_convention_fixing_calendars_artefact_tbl")
        self.assertEqual([cells[2] for cells in block["rows"]],
                         ["'USD-LIBOR-3M|UnitedStates.Settlement'",
                          "'USD-LIBOR-3M|UnitedKingdom'"])

    def test_a_calendar_the_platform_lacks_refuses_its_convention_naming_it(self):
        _, per_kind, refused = self.generate(
            "CDS\tINR-CDS\tCalendar=India", "CDS\tUSD-CDS\tCalendar=US")

        self.assertEqual([cid for cid, _, _, _ in per_kind["CDS"]], ["USD-CDS"])
        (kind, cid, reason), = refused
        self.assertEqual((kind, cid), ("CDS", "INR-CDS"))
        self.assertIn("'India'", reason)

    def test_an_empty_calendar_is_staged_as_null(self):
        _, per_kind, _ = self.generate("CDS\tUSD-CDS\tCalendar=")

        (_, values, _, _), = per_kind["CDS"]
        self.assertEqual(values["calendar"], "null")

    def test_the_calendar_of_a_power_load_rule_is_staged_as_its_platform_code(self):
        _, per_kind, _ = self.generate(
            "IntradayPowerLoad\tLOAD\tPowerLoadProfileData=BusinessDayRules="
            "LoadProfileBusinessDayRule=BusinessDayLoadFactors=LoadFactor=50"
            "/Calendar=US/Date=2020-01-01")

        (_, values, _, _), = per_kind["IntradayPowerLoad"]
        self.assertEqual(values["business_day_load_rules"],
                         "'2020-01-01|UnitedStates.Settlement||'")

    def test_the_committed_seeds_resolve_every_name_to_a_seeded_code(self):
        codes = generate_dq_seed.load_calendar_codes()

        self.assertEqual(codes["US"], "UnitedStates.Settlement")
        self.assertEqual(codes["NullCalendar"], "NullCalendar")


if __name__ == "__main__":
    unittest.main()


class CommittedSeedColumnsTest(unittest.TestCase):
    """Every column the committed seed stages is one its staging table has."""

    ROOT = Path(__file__).resolve().parents[4]
    SEED = ROOT / "projects/ores.sql/populate/refdata/refdata_conventions_artefact_populate.sql"
    CREATE = ROOT / "projects/ores.sql/create/dq"

    def table_columns(self, table):
        for path in self.CREATE.glob("*.sql"):
            text = path.read_text(encoding="utf-8")
            found = re.search(r'create table if not exists "?' + table + r'"?\s*\((.*?)\n\);',
                              text, re.S)
            if found:
                return set(re.findall(r'^\s*,?\s*"(\w+)"', found.group(1), re.M))
        self.fail(f"No create script defines {table}.")

    def test_every_staged_column_exists(self):
        inserts = re.findall(r"insert into (ores_dq_\w+_artefact_tbl) \(\s*([^)]*)\)",
                             self.SEED.read_text(encoding="utf-8"))
        self.assertTrue(inserts)
        for table, columns in inserts:
            with self.subTest(table=table):
                staged = {c.strip() for c in columns.split(",")}
                self.assertEqual(set(), staged - self.table_columns(table))
