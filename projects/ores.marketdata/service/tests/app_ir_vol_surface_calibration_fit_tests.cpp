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
 * FOR A PARTICULAR PURPOSE. See the GNU General Public License for more details.
 *
 * You should have received a copy of the GNU General Public License along with
 * this program; if not, write to the Free Software Foundation, Inc., 51
 * Franklin Street, Fifth Floor, Boston, MA 02110-1301, USA.
 *
 */
#include "ores.marketdata.service/app/ir_vol_surface_calibration_fit.hpp"
#include <catch2/catch_approx.hpp>
#include <catch2/catch_test_macros.hpp>
#include <vector>

namespace {

using namespace ores::marketdata::service::app;
using Catch::Approx;

/// The ladder the derived source quotes: two wings each side of the money.
ir_vol_strike_ladder derived_ladder() {
    const auto ladder = strike_ladder_from("-2,-1,ATM,+1,+2");
    REQUIRE(ladder.has_value());
    return *ladder;
}

/// A cell whose smile is exactly the line @p at_money plus @p skew times the distance.
ir_vol_cell_quotes cell_of(double at_money, double skew) {
    ir_vol_cell_quotes quotes;
    for (const auto& distance : {-2.0, -1.0, 0.0, 1.0, 2.0})
        quotes.by_distance[distance] = at_money + skew * distance;
    return quotes;
}

}

TEST_CASE("a_strike_level_states_a_standardised_distance_from_the_money", "[ir_vol_fit]") {
    CHECK(*strike_distance("ATM") == 0.0);
    CHECK(*strike_distance("+2") == 2.0);
    CHECK(*strike_distance("2") == 2.0);
    CHECK(*strike_distance("-1") == -1.0);
    CHECK(*strike_distance(" ATM ") == 0.0);
    // The money is written ATM, so a level of zero is a spelling the blueprint has no meaning
    // for: the two would be one datum of a surface written twice.
    CHECK_FALSE(strike_distance("0").has_value());
    CHECK_FALSE(strike_distance("").has_value());
    CHECK_FALSE(strike_distance("ATM+1").has_value());
    CHECK_FALSE(strike_distance("1.5").has_value());
}

TEST_CASE("a_strike_ladder_is_ordered_by_distance_and_must_quote_the_money", "[ir_vol_fit]") {
    const auto ladder = strike_ladder_from("+2,ATM,-2,+1,-1");
    const std::string why = ladder.has_value() ? std::string{} : ladder.error();
    INFO(why);
    REQUIRE(ladder.has_value());
    CHECK(ladder->labels == std::vector<std::string>{"-2", "-1", "ATM", "+1", "+2"});
    CHECK(ladder->distances == std::vector<double>{-2.0, -1.0, 0.0, 1.0, 2.0});

    CHECK_FALSE(strike_ladder_from("-1,+1").has_value());
    CHECK_FALSE(strike_ladder_from("").has_value());
    CHECK_FALSE(strike_ladder_from("ATM,,+1").has_value());
    CHECK_FALSE(strike_ladder_from("ATM,+1,+1").has_value());
}

TEST_CASE("a_tenor_ladder_is_ordered_by_length_and_refuses_a_label_that_is_no_tenor",
          "[ir_vol_fit]") {
    const auto expiries = tenor_ladder_from("10Y,1M,1Y,3M", "expiry");
    const std::string why = expiries.has_value() ? std::string{} : expiries.error();
    INFO(why);
    REQUIRE(expiries.has_value());
    CHECK(expiries->labels == std::vector<std::string>{"1M", "3M", "1Y", "10Y"});
    CHECK(expiries->years[3] == Approx(10.0));

    const auto refused = tenor_ladder_from("1M,ATM", "expiry");
    REQUIRE_FALSE(refused.has_value());
    CHECK(refused.error().find("no time axis") != std::string::npos);
    // Two labels for one length would be two points of the surface at one instant.
    CHECK_FALSE(tenor_ladder_from("1Y,12M", "term").has_value());
}

TEST_CASE("a_smile_that_fits_its_quotes_exactly_is_the_line_through_them", "[ir_vol_fit]") {
    const auto fit = fit_cell(cell_of(0.012, -0.0015), derived_ladder());
    REQUIRE(fit.fitted);
    CHECK(fit.quotes == 5);
    CHECK(fit.smile.at_money == Approx(0.012));
    CHECK(fit.smile.skew == Approx(-0.0015));
    CHECK(fit.max_error == Approx(0.0).margin(1e-18));
    CHECK(fit.missing_levels.empty());
}

TEST_CASE("a_smile_is_the_least_squares_line_through_quotes_that_do_not_line_up", "[ir_vol_fit]") {
    // The two wings sit above the line the money and the inner levels state, so the level is the
    // mean of the five quotes and the skew the covariance over the variance. The distances are
    // -2, -1, 0, 1, 2, so the variance is ten and the covariance is the sum of the distance times
    // the quote:
    //   -2*0.0100 -1*0.0120 + 0*0.0120 + 1*0.0120 + 2*0.0130 = -0.0200 - 0.0120 + 0.0120 + 0.0260
    //   = 0.0060, and 0.0060 / 10 = 0.0006. The mean of the quotes is 0.0590 / 5 = 0.0118.
    ir_vol_cell_quotes quotes;
    quotes.by_distance = {
        {-2.0, 0.0100}, {-1.0, 0.0120}, {0.0, 0.0120}, {1.0, 0.0120}, {2.0, 0.0130}};
    const auto fit = fit_cell(quotes, derived_ladder());
    REQUIRE(fit.fitted);
    CHECK(fit.smile.at_money == Approx(0.0118));
    CHECK(fit.smile.skew == Approx(0.0006));
    // The second wing's quote is the furthest from the line at that distance: the line states
    // 0.0118 + 0.0006 * -1 = 0.0112 against a quote of 0.0120, an error of 0.0008.
    CHECK(fit.max_error == Approx(0.0008));
}

TEST_CASE("a_cell_is_fitted_only_when_it_quotes_the_money_and_two_further_levels", "[ir_vol_fit]") {
    const auto ladder = derived_ladder();

    ir_vol_cell_quotes no_money;
    no_money.by_distance = {{-2.0, 0.011}, {-1.0, 0.012}, {1.0, 0.012}, {2.0, 0.013}};
    const auto without_money = fit_cell(no_money, ladder);
    CHECK_FALSE(without_money.fitted);
    CHECK(without_money.missing_levels == std::vector<std::string>{"ATM"});

    ir_vol_cell_quotes too_few;
    too_few.by_distance = {{0.0, 0.012}, {1.0, 0.012}};
    const auto two_points = fit_cell(too_few, ladder);
    CHECK_FALSE(two_points.fitted);
    CHECK(two_points.quotes == 2);
    CHECK(two_points.missing_levels == std::vector<std::string>{"-2", "-1", "+2"});
}

TEST_CASE("a_level_the_grid_does_not_name_is_not_fitted", "[ir_vol_fit]") {
    // A source may state a level the blueprint's ladder does not hold. Fitting it would bend the
    // smile this grid states and count a quote the grid does not name, so it is left out: the
    // five ladder levels are the only points the line goes through.
    auto quotes = cell_of(0.012, -0.0015);
    quotes.by_distance[-3.0] = 0.0155;
    const auto fit = fit_cell(quotes, derived_ladder());
    REQUIRE(fit.fitted);
    CHECK(fit.quotes == 5);
    CHECK(fit.smile.at_money == Approx(0.012));
    CHECK(fit.smile.skew == Approx(-0.0015));
    CHECK(fit.max_error == Approx(0.0).margin(1e-18));
}

TEST_CASE("two_fitted_expiries_are_joined_by_the_rule_the_blueprint_names", "[ir_vol_fit]") {
    // The earlier expiry states 1% at one year, so its total variance is 0.0001; the later states
    // 2% at four years, so its total variance is 0.0016. Half way, at two and a half years, total
    // variance is linear: 0.0001 + (0.0016 - 0.0001) * 0.5 = 0.00085, and the volatility the
    // surface states is sqrt(0.00085 / 2.5) = 0.0184391...
    const auto linear = interpolated_volatility(
        expiry_interpolation_rule::linear_total_variance, 2.5, 1.0, 0.01, 4.0, 0.02);
    REQUIRE(linear.has_value());
    CHECK(*linear == Approx(0.0184391).epsilon(1e-6));

    // Flat forward variance carries the earlier expiry's volatility through the interval.
    const auto flat = interpolated_volatility(
        expiry_interpolation_rule::flat_forward_variance, 2.5, 1.0, 0.01, 4.0, 0.02);
    REQUIRE(flat.has_value());
    CHECK(*flat == Approx(0.01));

    // The ends of the interval are the fitted expiries themselves.
    CHECK(*interpolated_volatility(
              expiry_interpolation_rule::linear_total_variance, 1.0, 1.0, 0.01, 4.0, 0.02) ==
          Approx(0.01));
    CHECK(*interpolated_volatility(
              expiry_interpolation_rule::flat_forward_variance, 4.0, 1.0, 0.01, 4.0, 0.02) ==
          Approx(0.02));

    // An interval with no length states nothing between its ends.
    CHECK_FALSE(interpolated_volatility(
                    expiry_interpolation_rule::linear_total_variance, 1.0, 1.0, 0.01, 1.0, 0.02)
                    .has_value());
}

TEST_CASE("the_rules_the_blueprint_may_name_are_the_two_the_calibration_states", "[ir_vol_fit]") {
    CHECK(*interpolation_rule_named("linear_total_variance") ==
          expiry_interpolation_rule::linear_total_variance);
    CHECK(*interpolation_rule_named("flat_forward_variance") ==
          expiry_interpolation_rule::flat_forward_variance);
    CHECK_FALSE(interpolation_rule_named("cubic").has_value());
    CHECK(code_of(expiry_interpolation_rule::linear_total_variance) == "linear_total_variance");
    CHECK(code_of(expiry_interpolation_rule::flat_forward_variance) == "flat_forward_variance");
}

TEST_CASE("total_variance_that_falls_with_the_expiry_is_a_calendar_arbitrage", "[ir_vol_fit]") {
    // One term and the money: 12% at one year is 0.0144 of variance, and 10% at two years is
    // 0.02, which rises. The third expiry states 9% at three years, 0.0243, which also rises, so
    // this surface is clean.
    const std::vector<ir_vol_expiry_point> clean{
        {.expiry = "1Y", .years = 1.0, .volatility = 0.12},
        {.expiry = "2Y", .years = 2.0, .volatility = 0.10},
        {.expiry = "3Y", .years = 3.0, .volatility = 0.09}};
    CHECK(calendar_violations("5Y", "ATM", clean).empty());

    // The same level at two years stating 8% is 0.0128 of variance, below the first expiry's.
    const std::vector<ir_vol_expiry_point> falling{
        {.expiry = "1Y", .years = 1.0, .volatility = 0.12},
        {.expiry = "2Y", .years = 2.0, .volatility = 0.08}};
    const auto violations = calendar_violations("5Y", "ATM", falling);
    REQUIRE(violations.size() == 1);
    CHECK(violations.front().kind == "calendar");
    CHECK(violations.front().expiry == "2Y");
    CHECK(violations.front().term == "5Y");
    CHECK(violations.front().level == "ATM");
    CHECK(violations.front().description.find("falls") != std::string::npos);
}

TEST_CASE("a_smile_that_turns_negative_past_a_wing_is_reported", "[ir_vol_fit]") {
    // A level of 1% and a slope of -0.4%: the far right wing is at +2, and one distance past it
    // is +3, where the line states 1% - 3 * 0.4% = -0.2%. The left wing is 1% + 3 * 0.4% = 2.2%.
    const ir_vol_smile steep{.at_money = 0.01, .skew = -0.004};
    const auto violations = wing_violations("1Y", "5Y", steep, derived_ladder());
    REQUIRE(violations.size() == 1);
    CHECK(violations.front().kind == "wing");
    CHECK(violations.front().expiry == "1Y");
    CHECK(violations.front().term == "5Y");
    CHECK(violations.front().level == "+2");
    CHECK(violations.front().description.find("no quote supports") != std::string::npos);

    // The same slope the other way takes the left wing under zero: a slope of +0.4% states
    // 1% - 3 * 0.4% = -0.2% at -3.
    const ir_vol_smile rising{.at_money = 0.01, .skew = 0.004};
    const auto left = wing_violations("1Y", "5Y", rising, derived_ladder());
    REQUIRE(left.size() == 1);
    CHECK(left.front().level == "-2");

    // A smile that is flat stays positive past both wings.
    CHECK(wing_violations("1Y", "5Y", {.at_money = 0.01, .skew = 0.0}, derived_ladder()).empty());
}
