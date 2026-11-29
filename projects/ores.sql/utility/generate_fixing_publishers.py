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
"""Write the fixing publishers' table from the seed that installs them.

Input:  projects/ores.sql/populate/marketdata/marketdata_fixing_publishers_catalogue_populate.sql,
        whose list of publishers is the one place a fixing publisher is stated.
Output: projects/ores.marketdata/core/src/vendor/fixing_publishers.hpp, the table the notation
        registry builds itself from.

The seed names each publisher once, with its name, its description and the asset class of the
fixings it states. The notation that writes a publisher's ids follows from that asset class: an FX
fixing is a cut of a pair, and a rate fixing is a setting. The registry therefore states no
publisher and no notation of its own.

Run with no argument to write the header, and with --check to fail when the committed header is
not what the seed gives.
"""
import argparse
import re
import subprocess
import sys
from pathlib import Path

ROOT = Path(__file__).resolve().parents[3]
SEED = ROOT / "projects/ores.sql/populate/marketdata/marketdata_fixing_publishers_catalogue_populate.sql"
HEADER = ROOT / "projects/ores.marketdata/core/src/vendor/fixing_publishers.hpp"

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

# The notation that writes a publisher's ids, by the asset class of the fixings it states.
NOTATION = {"fx": "wmr_cut", "ir": "setting"}

ROW = re.compile(r"^    \('([^']+)', '(?:[^']|'')*',\s*\n"
                 r"     '(?:[^']|'')*',\s*\n"
                 r"     (\d+), '([a-z]+)',", re.M)


def publishers():
    """Each publisher the seed installs, as (code, notation), in the seed's order."""
    text = SEED.read_text()
    marker = "insert into t_fixing_publisher (code, name"
    if marker not in text:
        sys.exit(f"{SEED.relative_to(ROOT)} holds no list of publishers; its layout changed")
    block = text[text.index(marker):]
    block = block[:block.index("\n\ninsert into")]
    rows = ROW.findall(block)
    if not rows:
        sys.exit(f"found no publisher in {SEED.relative_to(ROOT)}; its layout changed")
    out = []
    for code, _, asset_class in rows:
        notation = NOTATION.get(asset_class)
        if notation is None:
            sys.exit(f"the publisher '{code}' states fixings of the asset class '{asset_class}', "
                     f"which no notation writes")
        out.append((code, notation))
    return out


def header(rows):
    lines = [LICENCE, "#ifndef ORES_MARKETDATA_CORE_SRC_VENDOR_FIXING_PUBLISHERS_HPP\n"
             "#define ORES_MARKETDATA_CORE_SRC_VENDOR_FIXING_PUBLISHERS_HPP\n",
             "#include <array>", "#include <string_view>", "",
             "namespace ores::marketdata::vendor {", "",
             "/**",
             " * @brief One fixing publisher the catalogue installs, and the notation that writes its",
             " * ids.",
             " */",
             "struct fixing_publisher_entry final {",
             "    std::string_view code;",
             "    std::string_view notation;",
             "};",
             "",
             "/**",
             " * @brief The publishers the fixing publishers' seed installs, in its order.",
             " *",
             " * Generated from marketdata_fixing_publishers_catalogue_populate.sql by",
             " * projects/ores.sql/utility/generate_fixing_publishers.py. Do not edit: the script",
             " * writes the file, and its --check mode fails when the two disagree.",
             " */",
             f"inline constexpr std::array<fixing_publisher_entry, {len(rows)}> fixing_publishers{{{{"]
    for code, notation in rows:
        lines.append(f'    {{"{code}", "{notation}"}},')
    lines += ["}};", "", "}", "", "#endif"]
    text = "\n".join(lines) + "\n"
    # The header is formatted as every other source is, so the format check passes it.
    try:
        return subprocess.run(["clang-format", f"--assume-filename={HEADER}"], input=text,
                              capture_output=True, text=True, check=True).stdout
    except (OSError, subprocess.CalledProcessError) as error:
        sys.exit(f"clang-format, which formats the generated header, failed: {error}")


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--check", action="store_true")
    args = parser.parse_args()
    text = header(publishers())
    if args.check:
        if not HEADER.exists() or HEADER.read_text() != text:
            sys.exit(f"not what the seed gives; run the script: {HEADER.relative_to(ROOT)}")
        return
    HEADER.write_text(text)


if __name__ == "__main__":
    main()
