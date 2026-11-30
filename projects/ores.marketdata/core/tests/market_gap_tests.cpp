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
#include "ores.marketdata.core/domain/market_gap.hpp"
#include <catch2/catch_test_macros.hpp>
#include <optional>
#include <string_view>

namespace {

using namespace ores::marketdata::domain;

// The three addresses a provisioned tenant's run left unanswered, as it wrote
// them, so the remedy each implies is read from the shape the store holds.
constexpr std::string_view overnight_pillar =
    "oresmd://ir/GBP?type=series&instrument=zero&quote=rate&curve_id=GBP1D&day_counter=ACT/365.FIXED";
constexpr std::string_view bond_fixing = "oresmd://security/POP1ZIJUHJ9T8?type=fixing&index=bond";

}

TEST_CASE("an_address_the_grammar_admits_names_what_it_holds", "[market_gap]") {
    // The kind is read from the address alone, so a requirement can be
    // classified before anything holds it.
    CHECK(kind_of(overnight_pillar) == address_kind::derived_series);
    CHECK(kind_of("oresmd://fx/EUR?type=series&instrument=fx_vol_surface&quote=rate_lnvol&ccy=DKK"
                  "&surface_id=EURDKK_SSVI") == address_kind::derived_series);
    CHECK(kind_of("oresmd://fx/EUR?type=series&instrument=fx_spot&quote=rate&ccy=CNH") ==
          address_kind::observed_series);
    CHECK(kind_of("oresmd://fx/EUR?type=quote&instrument=fx_spot&quote=rate&ccy=USD") ==
          address_kind::quote);
    CHECK(kind_of("oresmd://ir/GBP?type=fixing&index=ibor&name=SONIA") ==
          address_kind::published_fixing);
    CHECK(kind_of(bond_fixing) == address_kind::reference_fixing);
    CHECK(kind_of("not an address") == address_kind::unreadable);
}

TEST_CASE("a_series_nothing_builds_is_a_curve_to_build", "[market_gap]") {
    // A curve pillar and a surface are both produced by building what the
    // address names, so the same purchase settles either.
    CHECK(remedy_of(overnight_pillar, gap_cause::no_series) == gap_remedy::build_curve);
    CHECK(remedy_of("oresmd://fx/EUR?type=series&instrument=fx_vol_surface&quote=rate_lnvol"
                    "&ccy=DKK&surface_id=EURDKK_SSVI",
                    gap_cause::no_series) == gap_remedy::build_curve);
}

TEST_CASE("what_a_source_observes_is_a_publisher_to_subscribe", "[market_gap]") {
    // An observed series, a single quote and a published rate are all carried
    // by someone outside the party, so the party subscribes to be given them.
    CHECK(remedy_of("oresmd://fx/EUR?type=series&instrument=fx_spot&quote=rate&ccy=CNH",
                    gap_cause::no_series) == gap_remedy::subscribe_publisher);
    CHECK(remedy_of("oresmd://fx/EUR?type=quote&instrument=fx_spot&quote=rate&ccy=USD",
                    gap_cause::no_series) == gap_remedy::subscribe_publisher);
    CHECK(remedy_of("oresmd://ir/GBP?type=fixing&index=ibor&name=SONIA", gap_cause::no_series) ==
          gap_remedy::subscribe_publisher);
}

TEST_CASE("a_reference_instruments_own_fixing_is_reference_data_to_complete",
          "[market_gap]") {
    // A bond's fixing is not published by a source the party can subscribe to:
    // it is a row about the security, so the security's record is what is short.
    CHECK(remedy_of(bond_fixing, gap_cause::no_series) == gap_remedy::fix_reference_data);
}

TEST_CASE("a_series_that_holds_no_point_is_an_extension_of_that_series", "[market_gap]") {
    // Whatever the address names, a missing point is settled at the series: the
    // series is there and the date is not.
    CHECK(remedy_of(overnight_pillar, gap_cause::no_point) == gap_remedy::extend_series);
    CHECK(remedy_of(bond_fixing, gap_cause::no_point) == gap_remedy::extend_series);
    CHECK(remedy_of("oresmd://ir/GBP?type=fixing&index=ibor&name=SONIA", gap_cause::no_point) ==
          gap_remedy::extend_series);
}

TEST_CASE("a_stale_point_is_an_extension_of_the_series_and_not_a_tolerance", "[market_gap]") {
    // Accepting the old point is a decision a person takes; the action a server
    // can recommend is the newer point.
    CHECK(remedy_of(overnight_pillar, gap_cause::stale) == gap_remedy::extend_series);
}

TEST_CASE("an_answered_address_implies_no_remedy", "[market_gap]") {
    CHECK(remedy_of(overnight_pillar, gap_cause::answered) == gap_remedy::none);
    CHECK(remedy_of(bond_fixing, gap_cause::answered) == gap_remedy::none);
    CHECK(remedy_of("not an address", gap_cause::answered) == gap_remedy::none);
}

TEST_CASE("an_address_the_grammar_refuses_implies_no_remedy", "[market_gap]") {
    // The read cannot say what such an address names, so it states no place to
    // settle it rather than guessing one.
    CHECK(kind_of("oresmd://nonsense") == address_kind::unreadable);
    CHECK(remedy_of("oresmd://nonsense", gap_cause::no_series) == gap_remedy::none);
}

TEST_CASE("the_empty_text_is_answered_and_nothing_else_is", "[market_gap]") {
    // The record spells answered as the empty text, which is exactly why the
    // vocabulary names it.
    CHECK(to_string(gap_cause::answered) == std::string_view{});
    CHECK(to_string(gap_cause::no_series) == "no_series");
    CHECK(to_string(gap_cause::no_point) == "no_point");
    CHECK(to_string(gap_cause::stale) == "stale");

    CHECK(cause_named("") == std::optional<gap_cause>{gap_cause::answered});
    CHECK(cause_named("no_series") == std::optional<gap_cause>{gap_cause::no_series});
    CHECK(cause_named("no_point") == std::optional<gap_cause>{gap_cause::no_point});
    CHECK(cause_named("stale") == std::optional<gap_cause>{gap_cause::stale});
    // A cause the vocabulary does not admit is not answered by default: that
    // reading is the one this vocabulary exists to stop.
    CHECK(cause_named("unknown_to_this_build") == std::nullopt);
}

TEST_CASE("a_remedy_writes_the_text_a_record_holds", "[market_gap]") {
    CHECK(to_string(gap_remedy::none) == "none");
    CHECK(to_string(gap_remedy::build_curve) == "build_curve");
    CHECK(to_string(gap_remedy::subscribe_publisher) == "subscribe_publisher");
    CHECK(to_string(gap_remedy::fix_reference_data) == "fix_reference_data");
    CHECK(to_string(gap_remedy::extend_series) == "extend_series");
}
