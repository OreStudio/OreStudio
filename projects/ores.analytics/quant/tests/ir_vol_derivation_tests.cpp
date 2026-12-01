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
#include "ores.analytics.quant/math/ir_vol_derivation.hpp"
#include "ores.analytics.quant/service/processes/cox_ingersoll_ross_process.hpp"
#include "price_stream.hpp"
#include <catch2/catch_approx.hpp>
#include <catch2/catch_test_macros.hpp>
#include <cmath>
#include <cstdint>
#include <string>
#include <vector>

using namespace ores::analytics::quant::math;

namespace {

using std::chrono::January;
using std::chrono::sys_days;
using std::chrono::year_month_day;

year_month_day rate_observation_day(int day) {
    return year_month_day{sys_days{std::chrono::year{2026} / January / day}};
}

/// A rate at four percent whose change alternates by one basis point, as dated levels.
std::vector<dated_level> alternating_rate(int count) {
    std::vector<dated_level> out;
    out.reserve(static_cast<std::size_t>(count));
    double rate = 0.04;
    for (int i = 0; i < count; ++i) {
        if (i > 0)
            rate += i % 2 == 0 ? 0.0001 : -0.0001;
        out.push_back({.date = rate_observation_day(i + 1), .level = rate});
    }
    return out;
}

short_rate_projection reversion_of(double mean_reversion) {
    return {.model = short_rate_model::hull_white, .mean_reversion = mean_reversion};
}

return_shape unit_shape() {
    return {.skewness = -1.0, .excess_kurtosis = 0.5};
}

}

TEST_CASE("a model's name round trips, and the models without a closed form say so",
          "[ir_vol_derivation]") {
    CHECK(name_of(short_rate_model::vasicek) == "vasicek");
    CHECK(name_of(short_rate_model::hull_white) == "hull_white");
    CHECK(short_rate_model_named("vasicek") == short_rate_model::vasicek);
    CHECK(short_rate_model_named("hull_white") == short_rate_model::hull_white);
    CHECK(short_rate_model_named("cox_ingersoll_ross") == short_rate_model::cox_ingersoll_ross);
    CHECK_FALSE(short_rate_model_named("black"));
    CHECK_FALSE(short_rate_model_named(""));

    CHECK(has_closed_form(short_rate_model::vasicek));
    CHECK(has_closed_form(short_rate_model::hull_white));
    CHECK(has_closed_form(short_rate_model::cox_ingersoll_ross));
    CHECK_FALSE(has_closed_form(short_rate_model::black_karasinski));
    CHECK_FALSE(has_closed_form(short_rate_model::two_factor_gaussian));
}

TEST_CASE("a model the projection is not closed form for is refused by name, not approximated",
          "[ir_vol_derivation]") {
    const swaption_pillar pillar{.expiry_years = 1.0, .term_years = 1.0};
    const auto refused = projection_factor(
        pillar, {.model = short_rate_model::black_karasinski, .mean_reversion = 0.05});
    REQUIRE_FALSE(refused);
    CHECK(refused.error().find("black_karasinski") != std::string::npos);
    CHECK_FALSE(projection_factor(
        pillar, {.model = short_rate_model::two_factor_gaussian, .mean_reversion = 0.05}));
}

TEST_CASE("the projection carries a level over the expiry and averages it over the term",
          "[ir_vol_derivation]") {
    // (1 - exp(-2 * 0.05 * 1)) / (0.1 * 1), rooted, times (1 - exp(-0.05 * 1)) / 0.05.
    CHECK(*projection_factor({.expiry_years = 1.0, .term_years = 1.0}, reversion_of(0.05)) ==
          Catch::Approx(0.9515267115656557).epsilon(1e-14));
    // A longer swap averages the same rate over more of its life, so it swings less.
    CHECK(*projection_factor({.expiry_years = 1.0, .term_years = 5.0}, reversion_of(0.05)) ==
          Catch::Approx(0.8631309404501314).epsilon(1e-14));
    // Mean reversion pulls a later expiry's volatility a year below the short rate's, and the
    // factor is a volatility a year, never the spread accumulated over the expiry.
    CHECK(*projection_factor({.expiry_years = 5.0, .term_years = 10.0}, reversion_of(0.05)) ==
          Catch::Approx(0.6980898751765241).epsilon(1e-14));
}

TEST_CASE("a model with no mean reversion is read through its limit, not refused",
          "[ir_vol_derivation]") {
    CHECK(*projection_factor({.expiry_years = 2.0, .term_years = 3.0}, reversion_of(0.0)) == 1.0);
    CHECK(*projection_factor({.expiry_years = 2.0, .term_years = 3.0}, reversion_of(1e-12)) ==
          Catch::Approx(1.0).epsilon(1e-5));
    // With no reversion the factor does not grow with the expiry: a later option is quoted at
    // the same volatility a year, not at the spread its longer life accumulates.
    CHECK(*projection_factor({.expiry_years = 30.0, .term_years = 3.0}, reversion_of(0.0)) == 1.0);
}

TEST_CASE("a pillar with no length, or a negative mean reversion, is refused",
          "[ir_vol_derivation]") {
    CHECK_FALSE(projection_factor({.expiry_years = 0.0, .term_years = 1.0}, reversion_of(0.05)));
    CHECK_FALSE(projection_factor({.expiry_years = 1.0, .term_years = 0.0}, reversion_of(0.05)));
    CHECK_FALSE(projection_factor({.expiry_years = -1.0, .term_years = 1.0}, reversion_of(0.05)));
    CHECK_FALSE(projection_factor({.expiry_years = 1.0, .term_years = 1.0}, reversion_of(-0.05)));
    CHECK_FALSE(
        projection_factor({.expiry_years = 1.0, .term_years = 1.0}, reversion_of(std::nan(""))));
}

TEST_CASE("a pillar's ATM volatility is its window's level carried by the expiry's factor",
          "[ir_vol_derivation]") {
    const auto vol = atm_vol_of(0.001590609895806464,
                                252,
                                {.expiry_years = 1.0, .term_years = 1.0},
                                reversion_of(0.05),
                                unit_shape());
    REQUIRE(vol);
    CHECK(vol->window == 252);
    CHECK(vol->level == Catch::Approx(0.001590609895806464).epsilon(1e-15));
    // The level is the spread of the term's own rate, so only the expiry's part carries it:
    // sqrt((1 - exp(-0.1)) / 0.1), and not that times the term's loading.
    CHECK(vol->factor == Catch::Approx(std::sqrt(-std::expm1(-0.1) / 0.1)).epsilon(1e-14));
    CHECK(vol->factor == Catch::Approx(0.97551310582708439).epsilon(1e-14));
    CHECK(vol->atm == Catch::Approx(0.00155166079961746).epsilon(1e-13));
    // The smile states the level at the money, and the shape it was handed.
    CHECK(vol->smile.alpha == vol->atm);
    CHECK(vol->smile.skewness == -1.0);

    CHECK_FALSE(atm_vol_of(
        -0.001, 252, {.expiry_years = 1.0, .term_years = 1.0}, reversion_of(0.05), unit_shape()));
    CHECK_FALSE(atm_vol_of(
        0.001, 252, {.expiry_years = 0.0, .term_years = 1.0}, reversion_of(0.05), unit_shape()));
}

TEST_CASE("the smile is the level at the money, with the skewness as its slope",
          "[ir_vol_derivation]") {
    const normal_skew_smile smile = smile_of(0.0016, {.skewness = -1.0, .excess_kurtosis = 0.5});
    CHECK(smile.alpha == 0.0016);
    CHECK(smile.skewness == -1.0);

    const double forward = 0.04;
    const double root = smile.alpha * std::sqrt(1.0);
    // On the money the standardised strike is zero, so the volatility is the level.
    CHECK(smile_at(smile, forward, forward, 1.0) == Catch::Approx(0.0016).epsilon(1e-15));
    // One standard deviation below the money: a negative skewness raises the volatility there.
    CHECK(smile_at(smile, forward, forward - root, 1.0) ==
          Catch::Approx(0.0016 * (1.0 + 1.0 / 6.0)).epsilon(1e-15));
    // And lowers it above the money.
    CHECK(smile_at(smile, forward, forward + root, 1.0) ==
          Catch::Approx(0.0016 * (1.0 - 1.0 / 6.0)).epsilon(1e-15));
    // The upper wing is where a negative skewness drives the slope to zero, and a wing far
    // enough out never states a negative volatility.
    CHECK(smile_at(smile, forward, forward + 40.0 * root, 1.0) == 0.0);
}

TEST_CASE("a term's matrix applies the difference, reads each expiry over its own window and "
          "projects through the model",
          "[ir_vol_derivation]") {
    const auto levels = alternating_rate(400);
    const std::vector<double> expiries{1.0, 0.25, 3.0};
    const auto matrix = derive_term_matrix(levels, 1.0, expiries, {}, reversion_of(0.05));
    REQUIRE(matrix);
    REQUIRE(matrix->cells.size() == 3);
    // Four hundred levels are three hundred and ninety-nine changes; the shape is read once over
    // all of them, and each cell's level over its own window.
    CHECK(matrix->series.moments.count == 399);
    CHECK(matrix->cells[0]->window == 252);
    CHECK(matrix->cells[1]->window == 63);
    CHECK(matrix->cells[0]->atm == Catch::Approx(0.0015516607996175).epsilon(1e-13));
    // A three-month cell is a volatility a year too, not the spread of its three months.
    CHECK(matrix->cells[1]->atm == Catch::Approx(0.00159005188855549).epsilon(1e-13));
    // Each cell's smile is the shape of a return over that cell's own life: the daily skewness
    // falls as one over the root of the periods the expiry holds.
    CHECK(matrix->cells[1]->smile.skewness ==
          Catch::Approx(matrix->series.shape.skewness / std::sqrt(63.0)).epsilon(1e-12));
    // Three years of returns from four hundred levels: the window is not covered, and only that
    // cell is refused, in the words that name what it needs.
    REQUIRE_FALSE(matrix->cells[2]);
    CHECK(matrix->cells[2].error() ==
          "the pillar of 3 years needs 756 returns; the sample holds 399");

    CHECK_FALSE(
        derive_term_matrix(levels, 1.0, expiries, {.periods_per_year = 0.0}, reversion_of(0.05)));
    CHECK_FALSE(derive_term_matrix({}, 1.0, expiries, {}, reversion_of(0.05)));
}

namespace {

/// A displaced square-root short rate at the level of USD: 4% today and in the long run, a 1%
/// shift, and a volatility that gives 85 basis points a year at that level.
short_rate_projection usd_square_root(double mean_reversion, double rate) {
    return {.model = short_rate_model::cox_ingersoll_ross,
            .mean_reversion = mean_reversion,
            .sigma = 0.0085 / std::sqrt(0.05),
            .shift = 0.01,
            .long_run_rate = 0.04,
            .rate = rate};
}

}

TEST_CASE("a square-root rate with no volatility at its long-run level projects as a Gaussian one",
          "[ir_vol_derivation]") {
    const swaption_pillar pillar{.expiry_years = 5.0, .term_years = 10.0};
    auto model = usd_square_root(0.05, 0.04);
    model.sigma = 1e-9;
    CHECK(*projection_factor(pillar, model) ==
          Catch::Approx(*projection_factor(pillar, reversion_of(0.05))).epsilon(1e-9));
}

TEST_CASE("a square-root rate's projection is the spread of its own process at the expiry",
          "[ir_vol_derivation]") {
    using ores::analytics::quant::service::cox_ingersoll_ross_process;
    // The process draws its transition exactly, so one step of the expiry's length samples the
    // rate at the expiry. The projection carries the level today, sigma sqrt(r + shift), so the
    // spread of the rate a year is the factor times that level, without the term's loading.
    for (const double kappa : {0.01, 0.05, 0.2}) {
        for (const double rate : {0.02, 0.04, 0.07}) {
            const auto model = usd_square_root(kappa, rate);
            const double expiry = 5.0;
            const int paths = 40000;
            double sum = 0.0;
            double sum_of_squares = 0.0;
            for (int i = 0; i < paths; ++i) {
                cox_ingersoll_ross_process p(kappa,
                                             model.long_run_rate,
                                             model.sigma,
                                             rate,
                                             price_stream(1000 + static_cast<std::uint64_t>(i)),
                                             expiry,
                                             model.shift);
                const double at_expiry = p.next();
                sum += at_expiry;
                sum_of_squares += at_expiry * at_expiry;
            }
            const double mean = sum / paths;
            const double simulated = std::sqrt((sum_of_squares / paths - mean * mean) / expiry);

            // A one-year term's loading divided back out leaves the spread of the rate itself.
            const swaption_pillar pillar{.expiry_years = expiry, .term_years = 1e-6};
            const double projected =
                *projection_factor(pillar, model) * model.sigma * std::sqrt(rate + model.shift);
            INFO("kappa " << kappa << ", rate " << rate);
            CHECK(projected == Catch::Approx(simulated).epsilon(0.02));
        }
    }
}

TEST_CASE("a square-root rate's term loading is its own bond's", "[ir_vol_derivation]") {
    using ores::analytics::quant::service::cox_ingersoll_ross_process;
    // A zero yield moves with the rate by B(tau) / tau. Read B from the process's own discount
    // factors at two neighbouring rates, and compare it with what the projection carries.
    const auto model = usd_square_root(0.01, 0.04);
    const double tau = 30.0;
    const double bump = 1e-6;
    const auto log_bond = [&](double rate) {
        cox_ingersoll_ross_process p(
            0.01, model.long_run_rate, model.sigma, rate, price_stream(1), tau, model.shift);
        return std::log(p.discount_factor(1));
    };
    const double loading = -(log_bond(0.04 + bump) - log_bond(0.04)) / bump;
    // A short expiry leaves the spread term at one, so the factor is the loading over the term.
    const swaption_pillar pillar{.expiry_years = 1e-6, .term_years = tau};
    CHECK(*projection_factor(pillar, model) == Catch::Approx(loading / tau).epsilon(1e-4));
    // A Gaussian loading at the same mean reversion is well above it.
    CHECK(*projection_factor(pillar, reversion_of(0.01)) > loading / tau * 1.1);
}

TEST_CASE("a square-root rate below its floor, or with a negative shift, is refused",
          "[ir_vol_derivation]") {
    const swaption_pillar pillar{.expiry_years = 1.0, .term_years = 5.0};
    CHECK(projection_factor(pillar, usd_square_root(0.05, -0.005)));
    CHECK_FALSE(projection_factor(pillar, usd_square_root(0.05, -0.02)));
    auto negative_shift = usd_square_root(0.05, 0.04);
    negative_shift.shift = -0.01;
    CHECK_FALSE(projection_factor(pillar, negative_shift));
}

TEST_CASE("a square-root rate near its floor carries a finite level to a finite volatility",
          "[ir_vol_derivation]") {
    // The factor reads the spread against the level today, which nears zero at the floor, while
    // the level it carries, sigma sqrt(r + shift), nears zero with it: the product stays finite.
    const swaption_pillar pillar{.expiry_years = 1.0, .term_years = 10.0};
    const auto model = usd_square_root(0.05, -0.0099);
    const auto factor = projection_factor(pillar, model);
    REQUIRE(factor);
    CHECK(std::isfinite(*factor));
    const double volatility = *factor * model.sigma * std::sqrt(model.rate + model.shift);
    CHECK(std::isfinite(volatility));
    CHECK(volatility > 0.0);
    CHECK(volatility < 0.0085);
}

TEST_CASE("the expiry's factor is the projection without the term's loading",
          "[ir_vol_derivation]") {
    for (const double expiry : {0.25, 1.0, 10.0})
        for (const double term : {1.0, 10.0, 30.0}) {
            const swaption_pillar pillar{.expiry_years = expiry, .term_years = term};
            const double loading = -std::expm1(-0.05 * term) / (0.05 * term);
            CHECK(*expiry_factor(pillar, reversion_of(0.05)) * loading ==
                  Catch::Approx(*projection_factor(pillar, reversion_of(0.05))).epsilon(1e-14));
        }
    // The term is not the expiry's to read.
    CHECK(expiry_factor({.expiry_years = 1.0, .term_years = 0.0}, reversion_of(0.05)));
    CHECK_FALSE(expiry_factor({.expiry_years = 0.0, .term_years = 1.0}, reversion_of(0.05)));
}

TEST_CASE("a square-root rate with almost no mean reversion carries its level whole",
          "[ir_vol_derivation]") {
    // At kappa near zero the spread of x at the expiry, read against today's, tends to one: the
    // long-run term vanishes as a^2 over a. The limit read at the floor and a kappa just above it
    // agree.
    for (const double expiry : {1.0, 10.0, 30.0}) {
        const swaption_pillar pillar{.expiry_years = expiry, .term_years = 10.0};
        auto model = usd_square_root(1e-9, 0.04);
        const double at_floor = *expiry_factor(pillar, model);
        model.mean_reversion = 1e-6;
        CHECK(at_floor == 1.0);
        CHECK(*expiry_factor(pillar, model) == Catch::Approx(1.0).epsilon(1e-4));
    }
}
