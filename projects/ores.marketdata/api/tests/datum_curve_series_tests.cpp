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
#include "ores.marketdata.api/datum/curve_series.hpp"
#include <catch2/catch_test_macros.hpp>

namespace {

using namespace ores::marketdata::datum;

const std::string curve_series_tags("[marketdata][datum][curve_series]");

}

// The SQL test marketdata_curve_series_uri_test pins
// ores_marketdata_curve_series_uri_fn to these same strings.
TEST_CASE("a_curve_series_address_is_the_one_the_sql_builder_writes", curve_series_tags) {
    CHECK(curve_series_uri("EUR", instrument_type::discount, "EUR-ESTR") ==
          "oresmd://ir/EUR?type=series&instrument=discount&quote=rate&curve_id=EUR-ESTR");
    CHECK(curve_series_uri("USD", instrument_type::zero, "USD-SOFR", "A365") ==
          "oresmd://ir/"
          "USD?type=series&instrument=zero&quote=rate&curve_id=USD-SOFR&day_counter=A365");
}

TEST_CASE("a_curve_series_address_refuses_a_curve_the_schema_has_no_row_for", curve_series_tags) {
    CHECK_FALSE(curve_series_uri("USD", instrument_type::zero, "USD-SOFR"));
    CHECK_FALSE(curve_series_uri("USD", instrument_type::discount, "USD-SOFR", "A365"));
    CHECK_FALSE(curve_series_uri("USD", instrument_type::ir_swap, "USD-SOFR"));
    CHECK_FALSE(curve_series_uri("", instrument_type::discount, "USD-SOFR"));
}

TEST_CASE("a_curve_series_currency_is_read_only_from_a_curve_series_address", curve_series_tags) {
    CHECK(curve_series_currency(
              curve_series_uri("GBP", instrument_type::zero, "GBP-SONIA", "A365").value()) ==
          "GBP");
    CHECK(curve_series_currency(
              curve_series_uri("GBP", instrument_type::discount, "GBP-SONIA").value()) == "GBP");
    CHECK_FALSE(curve_series_currency(
        "oresmd://ir/EUR?type=series&instrument=ir_swap&quote=rate&fwd_start=0D&tenor=1D"));
    CHECK_FALSE(curve_series_currency(
        "oresmd://ir/"
        "EUR?type=series&instrument=discount&quote=rate&curve_id=EUR-ESTR&role=FUNDING"));
    CHECK_FALSE(
        curve_series_currency("oresmd://ir/EUR?type=series&instrument=zero"
                              "&quote=yield_spread&curve_id=BANK_EUR_LEND&day_counter=A365"));
    CHECK_FALSE(curve_series_currency("not an address"));
}
