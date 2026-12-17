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
#include "ores.marketdata.service/app/ir_vol_surface_calibration_service.hpp"
#include <catch2/catch_approx.hpp>
#include <catch2/catch_test_macros.hpp>
#include <cmath>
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

namespace qs = ores::analytics::quant::service;

/// A cell whose quotes are a slice's own, read at the ladder's distances over @p years, with one
/// distance the at-the-money volatility times the root of the years, as the vendor states it.
ir_vol_cell_quotes cell_of(const qs::essvi_slice& slice, double years) {
    const double at_money = std::sqrt(qs::essvi_total_variance(slice, 0.0) / years);
    ir_vol_cell_quotes quotes;
    for (const auto& distance : {-2.0, -1.0, 0.0, 1.0, 2.0})
        quotes.by_distance[distance] = std::sqrt(
            qs::essvi_total_variance(slice, distance * at_money * std::sqrt(years)) / years);
    return quotes;
}

/// A USD 2Yx2Y slice: 108 bp at the money, a positive skew and a little curvature.
const qs::essvi_slice usd_2y{.theta = 0.0108 * 0.0108 * 2.0, .rho = 0.4, .psi = 0.004};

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

TEST_CASE("a_cap_strike_ladder_is_ordered_by_rate_and_needs_no_money", "[ir_vol_fit]") {
    const auto ladder = cap_strike_ladder_from("0.03,0.01,0.02");
    const std::string why = ladder.has_value() ? std::string{} : ladder.error();
    INFO(why);
    REQUIRE(ladder.has_value());
    CHECK(ladder->labels == std::vector<std::string>{"0.01", "0.02", "0.03"});
    CHECK(ladder->distances == std::vector<double>{0.01, 0.02, 0.03});

    CHECK_FALSE(cap_strike_ladder_from("ATM,0.01").has_value());
    CHECK_FALSE(cap_strike_ladder_from("0.01,0.010").has_value());
    CHECK_FALSE(cap_strike_ladder_from("").has_value());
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

TEST_CASE("a_cell_quoting_a_slice_is_fitted_back_to_it", "[ir_vol_fit]") {
    const auto quotes = cell_of(usd_2y, 2.0);
    const auto fit = fit_cell(quotes, derived_ladder(), 2.0);
    REQUIRE(fit.fitted);
    CHECK(fit.quotes == 5);
    CHECK(fit.smile.slice.rho == Approx(usd_2y.rho).epsilon(1e-4));
    CHECK(fit.smile.slice.psi == Approx(usd_2y.psi).epsilon(1e-4));
    CHECK(fit.max_error < 1e-9);
    CHECK(fit.missing_levels.empty());
    for (const auto& [distance, quoted] : quotes.by_distance)
        CHECK(volatility_at(fit.smile, distance) == Approx(quoted).epsilon(1e-8));

    // A smile no fit filled states no volatility rather than dividing by its zero years.
    CHECK(volatility_at(ir_vol_smile{}, 1.0) == 0.0);
}

TEST_CASE("a_skewed_and_curved_vendor_smile_is_fitted_and_stays_positive_past_its_wings",
          "[ir_vol_fit]") {
    // A vendor's USD 2Yx2Y quotes, rising and curving: a line through them misses by more than
    // its noise and turns negative a distance past a wing, and a slice does neither.
    ir_vol_cell_quotes quotes;
    quotes.by_distance = {
        {-2.0, 0.00875}, {-1.0, 0.00915}, {0.0, 0.01005}, {1.0, 0.0107}, {2.0, 0.0124}};
    const auto fit = fit_cell(quotes, derived_ladder(), 2.0);
    REQUIRE(fit.fitted);
    CHECK(fit.max_error < 0.0004);
    CHECK(volatility_at(fit.smile, -3.0) > 0.0);
    CHECK(volatility_at(fit.smile, 3.0) > volatility_at(fit.smile, 2.0));
}

TEST_CASE("a_cell_is_fitted_only_when_it_quotes_the_money_and_two_further_levels", "[ir_vol_fit]") {
    const auto ladder = derived_ladder();

    ir_vol_cell_quotes no_money;
    no_money.by_distance = {{-2.0, 0.011}, {-1.0, 0.012}, {1.0, 0.012}, {2.0, 0.013}};
    const auto without_money = fit_cell(no_money, ladder, 1.0);
    CHECK_FALSE(without_money.fitted);
    CHECK(without_money.missing_levels == std::vector<std::string>{"ATM"});

    ir_vol_cell_quotes too_few;
    too_few.by_distance = {{0.0, 0.012}, {1.0, 0.012}};
    const auto two_points = fit_cell(too_few, ladder, 1.0);
    CHECK_FALSE(two_points.fitted);
    CHECK(two_points.quotes == 2);
    CHECK(two_points.missing_levels == std::vector<std::string>{"-2", "-1", "+2"});
}

TEST_CASE("a_level_the_grid_does_not_name_is_not_fitted", "[ir_vol_fit]") {
    // A source may state a level the blueprint's ladder does not hold. Fitting it would bend the
    // smile this grid states and count a quote the grid does not name, so it is left out: the
    // five ladder levels are the only points the slice goes through.
    auto quotes = cell_of(usd_2y, 2.0);
    quotes.by_distance[-3.0] = 0.05;
    const auto fit = fit_cell(quotes, derived_ladder(), 2.0);
    REQUIRE(fit.fitted);
    CHECK(fit.quotes == 5);
    CHECK(fit.smile.slice.rho == Approx(usd_2y.rho).epsilon(1e-4));
    CHECK(fit.max_error < 1e-9);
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

TEST_CASE("a_terms_expiries_are_checked_each_alone_for_butterfly_and_never_for_calendar",
          "[ir_vol_fit]") {
    // Each expiry of a term is an option on a forward swap of its own, so a later expiry whose
    // total variance falls below an earlier one's is no arbitrage.
    const ir_vol_smile one_year{.slice = {.theta = 0.0144, .rho = 0.2, .psi = 0.01},
                                .years = 1.0,
                                .money_per_distance = 0.12};
    const ir_vol_smile two_years{.slice = {.theta = 0.0128, .rho = 0.2, .psi = 0.01},
                                 .years = 2.0,
                                 .money_per_distance = 0.11};
    const std::vector<ir_vol_fitted_expiry> falling{{.expiry = "1Y", .smile = one_year},
                                                    {.expiry = "2Y", .smile = two_years}};
    CHECK(butterfly_violations("5Y", falling).empty());

    // A slice curving past the butterfly bounds has a negative density, and is reported alone.
    auto curved = two_years;
    curved.slice.psi = 0.5;
    const std::vector<ir_vol_fitted_expiry> broken{{.expiry = "1Y", .smile = one_year},
                                                   {.expiry = "2Y", .smile = curved}};
    const auto violations = butterfly_violations("5Y", broken);
    REQUIRE(violations.size() == 1);
    CHECK(violations.front().kind == "butterfly");
    CHECK(violations.front().expiry == "2Y");
    CHECK(violations.front().term == "5Y");
    // psi 0.5 with rho 0.2 is 0.6 against 4, inside the first bound, but 0.25 * 1.2 = 0.3 against
    // 4 theta = 0.0512, so the second bound is the one named.
    CHECK(violations.front().description.find("exceeds 4 theta") != std::string::npos);
}

TEST_CASE("a_cell_names_its_outlier_and_fits_within_tolerance_once_it_is_left_out",
          "[ir_vol_fit]") {
    constexpr double tolerance = ir_vol_surface_calibration_service::cell_tolerance;
    auto quotes = cell_of(usd_2y, 2.0);
    quotes.by_distance[1.0] += 0.0040;

    const auto with_outlier = fit_cell(quotes, derived_ladder(), 2.0);
    REQUIRE(with_outlier.fitted);
    CHECK(with_outlier.max_error > tolerance);
    REQUIRE(with_outlier.worst_distance.has_value());
    CHECK(*with_outlier.worst_distance == 1.0);

    quotes.by_distance.erase(1.0);
    const auto without = fit_cell(quotes, derived_ladder(), 2.0);
    REQUIRE(without.fitted);
    CHECK(without.max_error < tolerance);
    CHECK(without.missing_levels == std::vector<std::string>{"+1"});
}

TEST_CASE("a_pinned_parameter_is_kept_and_a_thin_cell_is_fitted_around_it", "[ir_vol_fit]") {
    const auto quotes = cell_of(usd_2y, 2.0);
    const auto pinned = fit_cell(quotes, derived_ladder(), 2.0, {.rho = 0.1});
    REQUIRE(pinned.fitted);
    CHECK(pinned.smile.slice.rho == 0.1);

    // The money and one further level fix a slice whose rho is pinned, and not one without.
    ir_vol_cell_quotes thin;
    thin.by_distance = {{0.0, quotes.by_distance.at(0.0)}, {1.0, quotes.by_distance.at(1.0)}};
    CHECK_FALSE(fit_cell(thin, derived_ladder(), 2.0).fitted);
    const auto held = fit_cell(thin, derived_ladder(), 2.0, {.rho = usd_2y.rho});
    REQUIRE(held.fitted);
    CHECK(held.smile.slice.rho == usd_2y.rho);
    CHECK(held.quotes == 2);
}
