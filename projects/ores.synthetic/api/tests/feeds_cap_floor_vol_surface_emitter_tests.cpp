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
#include "ores.analytics.quant/math/cap_strip.hpp"
#include "ores.analytics.quant/service/latent_surface_start.hpp"
#include "ores.synthetic.api/feeds/cap_floor_vol_surface_emitter.hpp"
#include <catch2/catch_approx.hpp>
#include <catch2/catch_test_macros.hpp>
#include <chrono>
#include <cmath>
#include <cstddef>
#include <limits>
#include <optional>
#include <string>
#include <vector>

using namespace ores::analytics::quant::service;
using namespace ores::synthetic::feed;
namespace quant_domain = ores::analytics::quant::domain;
namespace qmath = ores::analytics::quant::math;

namespace {

/// A Hull-White short rate whose variance has a factor that skews and curves its smile.
const quant_domain::volatility_state cap_rate{.factors = {{{.variance = 1e-4,
                                                            .long_run_variance = 1e-4,
                                                            .reversion = 0.5,
                                                            .volatility_of_variance = 0.6,
                                                            .correlation = -0.4}}},
                                              .factor_count = 1,
                                              .backbone = 0.0,
                                              .level_reversion = 0.05};

const std::vector<latent_surface_expiry> cap_expiries{{.expiry_id = "3M", .years = 0.25},
                                                      {.expiry_id = "1Y", .years = 1.0},
                                                      {.expiry_id = "2Y", .years = 2.0},
                                                      {.expiry_id = "5Y", .years = 5.0}};

constexpr double cap_index = 0.25;
constexpr double swaption_term = 1.0;

constexpr std::chrono::year_month_day cap_spot{
    std::chrono::year{2026}, std::chrono::December, std::chrono::day{10}};

std::vector<quant_domain::curve_point> cap_curve(double rate = 0.03) {
    std::vector<quant_domain::curve_point> curve;
    for (int quarter = 1; quarter <= 4 * 30; ++quarter) {
        const int days = static_cast<int>(std::lround(quarter * 365.25 / 4.0));
        curve.push_back({.date = std::chrono::year_month_day(std::chrono::sys_days(cap_spot) +
                                                             std::chrono::days(days)),
                         .discount_factor = std::exp(-rate * days / 365.0)});
    }
    return curve;
}

/// The slices a law gives at the expiries, on a tenor of @p term years.
std::vector<essvi_slice> law_slices(double term) {
    auto law = swaption_tenor_law(cap_expiries, term, cap_rate.level_reversion);
    REQUIRE(law);
    REQUIRE(law->read(cap_rate));
    return {law->slices().begin(), law->slices().end()};
}

/// The shortest swaption tenor as the board holds it, its theta @p scale times its law's.
std::vector<quant_domain::latent_surface_point> swaption_on_law(double scale = 1.0) {
    const auto law = law_slices(swaption_term);
    std::vector<quant_domain::latent_surface_point> out;
    for (std::size_t e = 0; e < cap_expiries.size(); ++e)
        out.push_back({.years = cap_expiries[e].years,
                       .theta = scale * law[e].theta,
                       .rho = law[e].rho,
                       .psi = std::sqrt(scale) * law[e].psi,
                       .law_theta = law[e].theta,
                       .law_rho = law[e].rho,
                       .law_psi = law[e].psi});
    return out;
}

latent_contributor_spec cap_contributor(std::string name, double noise, std::uint64_t series) {
    contributor_noise_profile profile;
    profile.noise = noise;
    return {.source_name = std::move(name),
            .profile = profile,
            .stream = qmath::rng_stream(qmath::stream_key{
                .run_seed = 3, .series = series, .purpose = qmath::draw_purpose::market})};
}

const std::vector<cap_maturity> cap_maturities{{.maturity_id = "1Y", .years = 1.0},
                                               {.maturity_id = "5Y", .years = 5.0}};
const std::vector<cap_strike> cap_strikes{{.strike_id = "ATM", .rate = std::nullopt},
                                          {.strike_id = "0.0200", .rate = 0.02},
                                          {.strike_id = "0.0450", .rate = 0.045}};

std::expected<cap_floor_vol_surface_emitter, std::string>
make_cap_emitter(std::vector<latent_contributor_spec> contributors = {}) {
    if (contributors.empty())
        contributors.push_back(cap_contributor("reference", 0.0, 1));
    return cap_floor_vol_surface_emitter::make(
        cap_maturities, cap_strikes, cap_index, qmath::caplet_rate::term, std::move(contributors));
}

}

TEST_CASE("a cap surface draws no normals and quotes every maturity at every strike",
          "[cap_floor_vol_surface_emitter]") {
    auto emitter = make_cap_emitter();
    REQUIRE(emitter);
    CHECK(cap_floor_vol_surface_emitter::driver_count() == 0);
    CHECK(emitter->points_per_contributor() == 2 * 3);
    const auto curve = cap_curve();
    const auto stepped = emitter->step(
        {.swaption = swaption_on_law(), .state = cap_rate, .curve = curve, .spot_date = cap_spot});
    REQUIRE(stepped);
    const auto points = *stepped;
    CHECK(points[0].maturity_id == "1Y");
    CHECK(points[0].strike_id == "ATM");
    CHECK(points[1].strike == 0.02);
    CHECK(points[3].maturity_id == "5Y");
    std::vector<qmath::caplet_period> strip(
        qmath::caplet_count(1.0, cap_index, qmath::caplet_rate::term));
    REQUIRE(
        qmath::fill_cap_strip(curve, cap_spot, 1.0, cap_index, qmath::caplet_rate::term, strip));
    CHECK(points[0].strike == Catch::Approx(qmath::cap_atm_strike(strip)).epsilon(1e-14));
}

TEST_CASE("a clean contributor quotes the flat volatility of the mapped caplet strip",
          "[cap_floor_vol_surface_emitter]") {
    auto emitter = make_cap_emitter();
    REQUIRE(emitter);
    const auto curve = cap_curve();
    REQUIRE(emitter->step(
        {.swaption = swaption_on_law(), .state = cap_rate, .curve = curve, .spot_date = cap_spot}));

    // A swaption tenor on its law maps to the caplet law, so the clean quotes are the caplet
    // law's strips priced here, independently of the emitter's mapping.
    const auto caplet_law = law_slices(cap_index);
    std::vector<essvi_expiry> caplets;
    for (std::size_t e = 0; e < cap_expiries.size(); ++e)
        caplets.push_back({.expiry_id = cap_expiries[e].expiry_id,
                           .years = cap_expiries[e].years,
                           .slice = caplet_law[e]});
    std::size_t index = 0;
    for (const auto& m : cap_maturities) {
        std::vector<qmath::caplet_period> strip(
            qmath::caplet_count(m.years, cap_index, qmath::caplet_rate::term));
        REQUIRE(qmath::fill_cap_strip(
            curve, cap_spot, m.years, cap_index, qmath::caplet_rate::term, strip));
        for (const auto& k : cap_strikes) {
            const double strike = k.rate.value_or(qmath::cap_atm_strike(strip));
            std::vector<double> variances;
            for (const auto& c : strip)
                variances.push_back(essvi_total_variance(essvi_slice_at(caplets, c.fixing_years),
                                                         strike - c.forward));
            const auto flat = qmath::cap_flat_normal_volatility(strip, variances, strike);
            REQUIRE(flat);
            REQUIRE(emitter->clean()[index]);
            CHECK(*emitter->clean()[index] == Catch::Approx(*flat).epsilon(1e-12));
            CHECK(emitter->points()[index].value == Catch::Approx(*flat).epsilon(1e-12));
            ++index;
        }
    }
}

TEST_CASE("caps move with the swaption state they share", "[cap_floor_vol_surface_emitter]") {
    auto on_law = make_cap_emitter();
    auto above = make_cap_emitter();
    REQUIRE(on_law);
    REQUIRE(above);
    const auto curve = cap_curve();
    REQUIRE(on_law->step(
        {.swaption = swaption_on_law(), .state = cap_rate, .curve = curve, .spot_date = cap_spot}));
    REQUIRE(above->step({.swaption = swaption_on_law(1.1),
                         .state = cap_rate,
                         .curve = curve,
                         .spot_date = cap_spot}));
    // Every caplet's normal variance is ten per cent above its law, so at the money each cap's
    // flat volatility is close to root 1.1 times its law's.
    for (const std::size_t atm : {std::size_t{0}, std::size_t{3}})
        CHECK(*above->clean()[atm] / *on_law->clean()[atm] ==
              Catch::Approx(std::sqrt(1.1)).epsilon(5e-3));
}

TEST_CASE("a noisy contributor strays from the clean quotes, and the same seed repeats it",
          "[cap_floor_vol_surface_emitter]") {
    const auto curve = cap_curve();
    const cap_floor_market market{
        .swaption = {}, .state = cap_rate, .curve = curve, .spot_date = cap_spot};
    const auto swaption = swaption_on_law();
    auto first = make_cap_emitter({cap_contributor("noisy", 0.001, 9)});
    auto second = make_cap_emitter({cap_contributor("noisy", 0.001, 9)});
    REQUIRE(first);
    REQUIRE(second);
    auto with_surface = market;
    with_surface.swaption = swaption;
    REQUIRE(first->step(with_surface));
    REQUIRE(second->step(with_surface));
    bool strays = false;
    for (std::size_t i = 0; i < first->points_per_contributor(); ++i) {
        CHECK(first->points()[i].value == second->points()[i].value);
        if (first->points()[i].value && *first->points()[i].value != first->clean()[i])
            strays = true;
    }
    CHECK(strays);
}

TEST_CASE("a cap surface refuses what it cannot quote", "[cap_floor_vol_surface_emitter]") {
    CHECK_FALSE(cap_floor_vol_surface_emitter::make({{.maturity_id = "3M", .years = 0.25}},
                                                    cap_strikes,
                                                    cap_index,
                                                    qmath::caplet_rate::term,
                                                    {cap_contributor("a", 0.0, 1)}));
    CHECK_FALSE(cap_floor_vol_surface_emitter::make(
        cap_maturities,
        {{.strike_id = "ATM", .rate = std::nullopt}, {.strike_id = "ATM", .rate = 0.01}},
        cap_index,
        qmath::caplet_rate::term,
        {cap_contributor("a", 0.0, 1)}));
    CHECK_FALSE(cap_floor_vol_surface_emitter::make(
        cap_maturities, cap_strikes, cap_index, qmath::caplet_rate::term, {}));

    auto emitter = make_cap_emitter();
    REQUIRE(emitter);
    const auto curve = cap_curve();
    CHECK_FALSE(
        emitter->step({.swaption = {}, .state = cap_rate, .curve = curve, .spot_date = cap_spot}));
    auto flat = swaption_on_law();
    flat[1].theta = 0.0;
    CHECK_FALSE(emitter->step(
        {.swaption = flat, .state = cap_rate, .curve = curve, .spot_date = cap_spot}));
}

TEST_CASE("a refused step leaves the points, the clean values and the caplets as they were",
          "[cap_floor_vol_surface_emitter]") {
    auto emitter = make_cap_emitter();
    REQUIRE(emitter);
    const auto curve = cap_curve();
    REQUIRE(emitter->step(
        {.swaption = swaption_on_law(), .state = cap_rate, .curve = curve, .spot_date = cap_spot}));
    const std::vector<std::optional<double>> clean(emitter->clean().begin(),
                                                   emitter->clean().end());
    const auto theta = emitter->caplets()[1].slice.theta;
    const auto value = emitter->points()[0].value;

    auto infinite = swaption_on_law();
    infinite[0].psi = std::numeric_limits<double>::infinity();
    // A curve whose discount factors turn negative after two years prices the 1Y caps, then
    // refuses the 5Y strip: the step refuses after quoting part of the surface.
    auto broken = cap_curve();
    for (std::size_t i = 8; i < broken.size(); ++i)
        broken[i].discount_factor = -1.0;
    CHECK_FALSE(emitter->step({.swaption = swaption_on_law(1.1),
                               .state = cap_rate,
                               .curve = broken,
                               .spot_date = cap_spot}));
    CHECK(std::vector<std::optional<double>>(emitter->clean().begin(), emitter->clean().end()) ==
          clean);
    CHECK(emitter->caplets()[1].slice.theta == theta);
    CHECK(emitter->points()[0].value == value);
    CHECK_FALSE(emitter->step(
        {.swaption = infinite, .state = cap_rate, .curve = curve, .spot_date = cap_spot}));
}

TEST_CASE("a cap too deep in the money to hold a volatility is quoted by no one, and the rest "
          "of the surface is",
          "[cap_floor_vol_surface_emitter]") {
    auto emitter = make_cap_emitter({cap_contributor("vendor", 0.001, 4)});
    REQUIRE(emitter);
    // On a curve at 300% each cap at the money solves, and a 2% strike is so deep in the money
    // that its time value is too small to solve.
    const auto stepped = emitter->step({.swaption = swaption_on_law(1.1),
                                        .state = cap_rate,
                                        .curve = cap_curve(3.0),
                                        .spot_date = cap_spot});
    REQUIRE(stepped);
    const auto points = *stepped;
    for (const std::size_t deep : {std::size_t{1}, std::size_t{4}}) {
        INFO(points[deep].maturity_id);
        CHECK(points[deep].strike_id == "0.0200");
        CHECK_FALSE(emitter->clean()[deep]);
        CHECK_FALSE(points[deep].value);
        CHECK_FALSE(points[deep].stale);
    }
    for (const std::size_t atm : {std::size_t{0}, std::size_t{3}}) {
        REQUIRE(emitter->clean()[atm]);
        CHECK(*emitter->clean()[atm] > 0.0);
    }
}

TEST_CASE("a cap surface states the caplet law it read and the slices it mapped",
          "[cap_floor_vol_surface_emitter]") {
    auto emitter = make_cap_emitter();
    REQUIRE(emitter);
    CHECK_FALSE(latent_law_of(*emitter, "USD-LIBOR-3M"));

    const auto curve = cap_curve();
    REQUIRE(emitter->step({.swaption = swaption_on_law(1.2),
                           .state = cap_rate,
                           .curve = curve,
                           .spot_date = cap_spot}));
    REQUIRE(emitter->followed());
    CHECK(emitter->followed()->level_reversion == cap_rate.level_reversion);

    const auto law = latent_law_of(*emitter, "USD-LIBOR-3M");
    REQUIRE(law);
    CHECK(law->underlying == "USD-LIBOR-3M");
    REQUIRE(law->expiries.size() == cap_expiries.size());
    // A caplet expiry is named as a desk reads it, in months under a year and in years after.
    CHECK(law->expiries[0].expiry_id == "3M");
    CHECK(law->expiries[1].expiry_id == "1Y");
    CHECK(law->expiries[3].expiry_id == "5Y");

    // The law is the caplet law, and the quoted slice is the caplet slice the swaption tenor's
    // deviation maps to: a tenor 1.2 times its law's variance gives a caplet 1.2 times its law's.
    const auto caplet_law = law_slices(cap_index);
    for (std::size_t e = 0; e < cap_expiries.size(); ++e) {
        CHECK(law->expiries[e].held.theta == Catch::Approx(caplet_law[e].theta).epsilon(1e-12));
        CHECK(law->expiries[e].quoted.theta ==
              Catch::Approx(1.2 * caplet_law[e].theta).epsilon(1e-12));
        CHECK(emitter->caplets()[e].slice.theta == law->expiries[e].quoted.theta);
    }

    // The noise reads each point's wing and maturity: an ATM cap sits at no wing.
    REQUIRE(emitter->wings().size() == emitter->points_per_contributor());
    CHECK(emitter->wings()[0] == 0.0);
    CHECK(emitter->years()[0] == 1.0);
    CHECK(emitter->years()[3] == 5.0);
}
