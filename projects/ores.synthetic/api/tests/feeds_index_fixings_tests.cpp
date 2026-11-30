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
#include "ores.synthetic.api/feeds/index_fixing_feed.hpp"
#include "ores.synthetic.api/feeds/index_fixings.hpp"
#include <catch2/catch_approx.hpp>
#include <catch2/catch_test_macros.hpp>
#include <chrono>
#include <cmath>
#include <set>
#include <string>
#include <vector>

namespace {

const std::string index_fixings_tags("[feeds][index_fixings]");

using namespace ores::synthetic::feed;
namespace chr = std::chrono;

const std::string gbp_libor_3m("oresmd://ir/GBP?type=fixing&index=ibor&name=LIBOR&tenor=3M");

/// Friday, 2026-11-13, a business day.
const chr::year_month_day a_friday{chr::year{2026}, chr::November, chr::day{13}};

}

TEST_CASE("an_ibor_index_address_states_its_name_and_tenor", index_fixings_tags) {
    CHECK(index_fixing_uri("GBP", "libor", "3M").value() == gbp_libor_3m);
}

TEST_CASE("an_overnight_index_address_states_no_tenor", index_fixings_tags) {
    CHECK(index_fixing_uri("USD", "sofr", "").value() ==
          "oresmd://ir/USD?type=fixing&index=ibor&name=SOFR");
}

TEST_CASE("an_index_with_no_currency_or_family_has_no_address", index_fixings_tags) {
    CHECK_FALSE(index_fixing_uri("", "libor", "3M").has_value());
    CHECK_FALSE(index_fixing_uri("GBP", "", "3M").has_value());
}

TEST_CASE("a_history_ends_at_the_level_and_holds_the_business_days", index_fixings_tags) {
    const auto history =
        derive_fixing_history(0.05, a_friday, 5, 42, gbp_libor_3m, {}, rate_fixing_walk).value();
    REQUIRE(history.size() == 5);
    CHECK(history.back().value == "0.050000");
    CHECK(history.back().date == a_friday);
    for (const auto& fixing : history) {
        const chr::weekday day{chr::sys_days{fixing.date}};
        CHECK(day != chr::Saturday);
        CHECK(day != chr::Sunday);
    }
}

TEST_CASE("a_fixed_seed_states_one_history_and_another_seed_another", index_fixings_tags) {
    const auto first =
        derive_fixing_history(0.05, a_friday, 8, 42, gbp_libor_3m, {}, rate_fixing_walk).value();
    const auto again =
        derive_fixing_history(0.05, a_friday, 8, 42, gbp_libor_3m, {}, rate_fixing_walk).value();
    const auto other_seed =
        derive_fixing_history(0.05, a_friday, 8, 43, gbp_libor_3m, {}, rate_fixing_walk).value();
    CHECK(first == again);
    CHECK(first != other_seed);
}

TEST_CASE("one_index_states_its_own_history", index_fixings_tags) {
    const auto gbp =
        derive_fixing_history(0.05, a_friday, 8, 42, gbp_libor_3m, {}, rate_fixing_walk).value();
    const std::string usd_sofr("oresmd://ir/USD?type=fixing&index=ibor&name=SOFR");
    const auto usd =
        derive_fixing_history(0.05, a_friday, 8, 42, usd_sofr, {}, rate_fixing_walk).value();
    REQUIRE(gbp.size() == usd.size());
    bool differs = false;
    for (std::size_t i = 0; i < gbp.size(); ++i)
        differs = differs || gbp[i].value != usd[i].value;
    CHECK(differs);
}

TEST_CASE("a_held_day_is_left_out_and_the_others_are_unchanged", index_fixings_tags) {
    const auto whole =
        derive_fixing_history(0.05, a_friday, 8, 42, gbp_libor_3m, {}, rate_fixing_walk).value();
    REQUIRE(whole.size() == 8);
    const auto held =
        derive_fixing_history(
            0.05, a_friday, 8, 42, gbp_libor_3m, {whole[3].date, whole[6].date}, rate_fixing_walk)
            .value();
    REQUIRE(held.size() == 6);
    std::vector<index_fixing> expected;
    for (std::size_t i = 0; i < whole.size(); ++i)
        if (i != 3 && i != 6)
            expected.push_back(whole[i]);
    CHECK(held == expected);
}

TEST_CASE("a_longer_window_keeps_the_days_it_shares_with_a_shorter_one", index_fixings_tags) {
    const auto short_window =
        derive_fixing_history(0.05, a_friday, 10, 42, gbp_libor_3m, {}, rate_fixing_walk).value();
    const auto long_window =
        derive_fixing_history(0.05, a_friday, 20, 42, gbp_libor_3m, {}, rate_fixing_walk).value();
    REQUIRE(long_window.size() == 20);
    const std::vector<index_fixing> tail(long_window.end() - 10, long_window.end());
    CHECK(tail == short_window);
}

TEST_CASE("a_rate_may_fall_below_zero_and_a_price_may_not", index_fixings_tags) {
    const auto negative =
        derive_fixing_history(-0.005, a_friday, 5, 42, gbp_libor_3m, {}, rate_fixing_walk);
    REQUIRE(negative.has_value());
    CHECK(negative->back().value == "-0.005000");
    CHECK_FALSE(derive_fixing_history(0.0, a_friday, 5, 42, gbp_libor_3m, {}, price_fixing_walk)
                    .has_value());
    CHECK_FALSE(derive_fixing_history(-1.2, a_friday, 5, 42, gbp_libor_3m, {}, price_fixing_walk)
                    .has_value());
}

namespace {

/// The standard deviation of the day-on-day changes of a history, as a rate or a log return.
double daily_spread_of(const std::vector<index_fixing>& history, bool in_logs) {
    std::vector<double> moves;
    for (std::size_t i = 1; i < history.size(); ++i) {
        const double a = std::stod(history[i - 1].value);
        const double b = std::stod(history[i].value);
        moves.push_back(in_logs ? std::log(b / a) : b - a);
    }
    double mean = 0.0;
    for (const double m : moves)
        mean += m;
    mean /= static_cast<double>(moves.size());
    double variance = 0.0;
    for (const double m : moves)
        variance += (m - mean) * (m - mean);
    return std::sqrt(variance / static_cast<double>(moves.size() - 1));
}

}

TEST_CASE("a_rate_moves_by_its_walk_whatever_its_level", index_fixings_tags) {
    const auto high =
        derive_fixing_history(0.05, a_friday, 500, 42, gbp_libor_3m, {}, rate_fixing_walk).value();
    const auto low =
        derive_fixing_history(0.005, a_friday, 500, 42, gbp_libor_3m, {}, rate_fixing_walk).value();
    // Five basis points a day, by amount: the same at a 5% rate as at a 0.5% one.
    CHECK(daily_spread_of(high, false) == Catch::Approx(0.0005).epsilon(0.1));
    CHECK(daily_spread_of(low, false) == Catch::Approx(daily_spread_of(high, false)).epsilon(1e-9));
}

TEST_CASE("a_spot_walks_as_a_price_and_a_rate_as_a_rate", index_fixings_tags) {
    using ores::analytics::quant::domain::market_member_kind;
    CHECK(walk_for(market_member_kind::spot).kind == fixing_walk_kind::by_proportion);
    CHECK(walk_for(market_member_kind::index_rate).kind == fixing_walk_kind::by_amount);
    CHECK(walk_for(market_member_kind::curve).kind == fixing_walk_kind::by_amount);
}

TEST_CASE("a_price_moves_by_a_proportion_of_itself", index_fixings_tags) {
    const std::string usd_jpy("oresmd://fx/USD?type=fixing&index=fx&source=WMR&ccy=JPY");
    const auto yen =
        derive_fixing_history(150.0, a_friday, 500, 42, usd_jpy, {}, price_fixing_walk).value();
    const auto other =
        derive_fixing_history(1.2, a_friday, 500, 42, usd_jpy, {}, price_fixing_walk).value();
    // Half a percent a day in log terms, the same near 150 as near 1.2 but for the rounding
    // of a six-decimal fixing.
    CHECK(daily_spread_of(yen, true) == Catch::Approx(0.005).epsilon(0.1));
    CHECK(daily_spread_of(other, true) == Catch::Approx(daily_spread_of(yen, true)).epsilon(1e-3));
    for (const auto& fixing : yen)
        CHECK(std::stod(fixing.value) > 0.0);
}

TEST_CASE("a_history_of_no_days_is_empty", index_fixings_tags) {
    CHECK(derive_fixing_history(0.05, a_friday, 0, 42, gbp_libor_3m, {}, rate_fixing_walk)
              .value()
              .empty());
}

TEST_CASE("the_curves_serve_one_address_each_and_the_meeting_dated_curve_none",
          index_fixings_tags) {
    const auto curve = [](std::string currency, std::string family, std::string tenor) {
        ores::synthetic::domain::ir_curve_generation_config c;
        c.currency_code = std::move(currency);
        c.index_family = std::move(family);
        c.tenor = std::move(tenor);
        return c;
    };

    CHECK(curve_fixing_uri(curve("GBP", "libor", "3M")).value() == gbp_libor_3m);
    CHECK(curve_fixing_uri(curve("USD", "sofr", "")).value() ==
          "oresmd://ir/USD?type=fixing&index=ibor&name=SOFR");
    CHECK_FALSE(curve_fixing_uri(curve("USD", "sofr", "FOMC")).has_value());
    CHECK_FALSE(curve_fixing_uri(curve("", "libor", "6M")).has_value());
}
