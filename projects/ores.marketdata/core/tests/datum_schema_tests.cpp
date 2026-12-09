/* -*- mode: c++; tab-width: 4; indent-tabs-mode: nil; c-basic-offset: 4 -*-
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
#include "ores.marketdata.api/datum/schema.hpp"
#include <array>
#include <catch2/catch_test_macros.hpp>
#include <span>
#include <vector>

namespace {

using namespace ores::marketdata::datum;

constexpr const char* tags = "[datum_schema]";

static_assert(!is_ore_type(instrument_type::fx_vol_surface),
              "the tests below need a type ORE has no key for");

/// The schema, with the row of a type ORE has no key for named by @p fields.
///
/// The schema holds one row per instrument type in the enum's order, which it
/// asserts, so the type's value is the index of its row.
std::vector<schema_row> schema_with_own_type_named_by(std::span<const field_spec> fields) {
    std::vector<schema_row> rows(schema.begin(), schema.end());
    rows[static_cast<std::size_t>(instrument_type::fx_vol_surface)] = {
        .type = instrument_type::fx_vol_surface,
        .fields = fields,
        .asset = asset_class::fx,
        .subject = field::unit_ccy};
    return rows;
}

}

TEST_CASE("the_schema_names_every_type_ore_has_no_key_for_by_what_was_made", tags) {
    CHECK(names_only_what_was_made(schema, made_object_fields));
}

TEST_CASE("a_type_ore_has_no_key_for_named_by_a_fact_of_use_is_refused", tags) {
    const std::array fields{field_spec{field::unit_ccy, field_role::identity, false},
                            field_spec{field::ccy, field_role::identity, false},
                            field_spec{field::surface_id, field_role::identity, false},
                            field_spec{field::role, field_role::identity, true},
                            field_spec{field::expiry, field_role::coordinate, false}};
    const auto rows = schema_with_own_type_named_by(fields);

    CHECK_FALSE(names_only_what_was_made(rows, made_object_fields));
}

TEST_CASE("a_field_that_names_a_made_object_passes_only_when_it_is_listed", tags) {
    const std::array fields{field_spec{field::unit_ccy, field_role::identity, false},
                            field_spec{field::ccy, field_role::identity, false},
                            field_spec{field::surface_id, field_role::identity, false},
                            field_spec{field::expiry, field_role::coordinate, false}};
    const auto rows = schema_with_own_type_named_by(fields);

    CHECK(names_only_what_was_made(rows, made_object_fields));
    CHECK_FALSE(names_only_what_was_made(rows, std::span<const field>{}));
}

TEST_CASE("a_field_outside_the_ore_key_is_not_carried_by_it", tags) {
    CHECK_FALSE(in_ore_key(instrument_type::discount, field::role));
    CHECK_FALSE(in_ore_key(instrument_type::zero, field::basis));
    CHECK(in_ore_key(instrument_type::discount, field::curve_id));
    CHECK(in_ore_key(instrument_type::capfloor, field::index_tenor));
}
