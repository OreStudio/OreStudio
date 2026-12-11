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
#include "ores.synthetic.api/feeds/derived_ir_vol.hpp"
#include "ores.synthetic.api/feeds/swaption_vol_surface_emitter.hpp"
#include <catch2/catch_approx.hpp>
#include <catch2/catch_test_macros.hpp>
#include <cmath>
#include <cstddef>
#include <stdexcept>
#include <string>
#include <vector>

using namespace ores::analytics::quant::service;
using namespace ores::synthetic::feed;
namespace quant_domain = ores::analytics::quant::domain;

namespace {

constexpr double swaption_day = 1.0 / 252.0;

/// A Hull-White short rate whose variance has a factor that skews and curves its smile.
const quant_domain::volatility_state swaption_rate{.factors = {{{.variance = 1e-4,
                                                                 .long_run_variance = 1e-4,
                                                                 .reversion = 0.5,
                                                                 .volatility_of_variance = 0.6,
                                                                 .correlation = -0.4}}},
                                                   .factor_count = 1,
                                                   .backbone = 0.0,
                                                   .level_reversion = 0.05};

const std::vector<latent_surface_expiry> swaption_expiries{{.expiry_id = "1Y", .years = 1.0},
                                                           {.expiry_id = "5Y", .years = 5.0}};

const std::vector<swaption_term> swaption_terms{{.term_id = "2Y", .years = 2.0},
                                                {.term_id = "10Y", .years = 10.0}};

latent_surface_dynamics swaption_dynamics() {
    latent_surface_dynamics d;
    d.variance_reversion.assign(swaption_expiries.size(), 2.0);
    d.variance_volatility.assign(swaption_expiries.size(), 0.08);
    d.skew_reversion = 3.0;
    d.skew_volatility = 0.6;
    d.curvature_reversion = 3.0;
    d.curvature_volatility = 0.4;
    return d;
}

latent_contributor_spec swaption_contributor(std::string name, double noise, std::uint64_t series) {
    using namespace ores::analytics::quant::math;
    contributor_noise_profile profile;
    profile.noise = noise;
    return {.source_name = std::move(name),
            .profile = profile,
            .stream = rng_stream(
                stream_key{.run_seed = 3, .series = series, .purpose = draw_purpose::market})};
}

std::expected<swaption_vol_surface_emitter, std::string>
make_swaption_emitter(std::vector<swaption_term> terms = swaption_terms,
                      std::vector<latent_contributor_spec> contributors = {}) {
    if (contributors.empty())
        contributors.push_back(swaption_contributor("reference", 0.0, 1));
    return swaption_vol_surface_emitter::make(swaption_expiries,
                                              std::move(terms),
                                              swaption_dynamics(),
                                              std::move(contributors),
                                              swaption_day,
                                              swaption_rate);
}

}

TEST_CASE("a swaption surface reads each driver of each tenor and quotes every strike",
          "[swaption_vol_surface_emitter]") {
    auto emitter = make_swaption_emitter();
    REQUIRE(emitter);
    // Each tenor reads its two forward variances, then its skew and its curvature.
    CHECK(emitter->driver_count() == 2 * (2 + 2));
    CHECK(emitter->points_per_contributor() == 2 * 2 * derived_ir_strike_levels.size());
    CHECK_THROWS_AS(emitter->step(std::vector<double>(3, 0.0)), std::invalid_argument);

    const auto points = emitter->step(std::vector<double>(emitter->driver_count(), 0.0));
    REQUIRE(points.size() == emitter->points_per_contributor());
    // Tenor by tenor, expiry by expiry, strike by strike in the ladder's order.
    CHECK(points[0].term_id == "2Y");
    CHECK(points[0].expiry_id == "1Y");
    CHECK(points[0].strike == "-2");
    CHECK(points[0].distance == -2.0);
    CHECK(points[2].strike == "ATM");
    CHECK(points[5].expiry_id == "5Y");
    CHECK(points[10].term_id == "10Y");
}

TEST_CASE("a clean contributor quotes each tenor's ATM and skew as its curve's law reads them",
          "[swaption_vol_surface_emitter]") {
    auto emitter = make_swaption_emitter();
    REQUIRE(emitter);
    // Drivers of zero leave every state at the level the law put it.
    const auto points = emitter->step(std::vector<double>(emitter->driver_count(), 0.0));
    const std::size_t strikes = derived_ir_strike_levels.size();
    for (std::size_t t = 0; t < swaption_terms.size(); ++t) {
        const auto readings = emitter->law(t).readings();
        for (std::size_t j = 0; j < swaption_expiries.size(); ++j) {
            const std::size_t at = (t * swaption_expiries.size() + j) * strikes;
            REQUIRE(points[at + 2].value);
            CHECK(*points[at + 2].value ==
                  Catch::Approx(std::sqrt(readings[j].smile.atm_variance)).epsilon(1e-6));
            // The rate falls as its variance rises, so a low strike quotes above a high one.
            CHECK(*points[at].value > *points[at + 4].value);
        }
    }
    // A longer swap on the same expiry projects less of the short rate's volatility.
    CHECK(*points[2].value > *points[2 * strikes + 2].value);
}

TEST_CASE("a swaption surface follows its curve's law", "[swaption_vol_surface_emitter]") {
    auto emitter = make_swaption_emitter();
    REQUIRE(emitter);
    const double before = emitter->law(0).readings().front().smile.atm_variance;
    auto doubled = swaption_rate;
    doubled.factors[0].variance *= 2.0;
    doubled.factors[0].long_run_variance *= 2.0;
    REQUIRE(emitter->follow(doubled));
    CHECK(emitter->law(0).readings().front().smile.atm_variance ==
          Catch::Approx(2.0 * before).epsilon(1e-9));
    REQUIRE(emitter->followed());
    CHECK(emitter->followed()->factors[0].variance == doubled.factors[0].variance);

    // A rate whose backbone is not zero reads a forward for each pillar, and none are given.
    auto square_root = swaption_rate;
    square_root.backbone = 0.5;
    const auto refused = emitter->follow(square_root);
    REQUIRE_FALSE(refused);
    CHECK(refused.error().starts_with("The 2Y tenor: A rate whose backbone is 0.5"));
    CHECK_FALSE(emitter->followed());
}

TEST_CASE("a follow the law refuses moves no tenor's surface", "[swaption_vol_surface_emitter]") {
    auto emitter = make_swaption_emitter();
    REQUIRE(emitter);
    std::vector<double> before;
    for (std::size_t t = 0; t < swaption_terms.size(); ++t)
        for (const auto& e : emitter->surface(t).expiries)
            before.push_back(e.slice.theta);

    auto doubled = swaption_rate;
    doubled.factors[0].variance *= 2.0;
    doubled.factors[0].long_run_variance *= 2.0;
    // Forwards for the first tenor alone, which is neither none nor one for each pillar.
    const std::vector<double> some{0.03, 0.035};
    const auto short_forwards = emitter->follow(doubled, some);
    REQUIRE_FALSE(short_forwards);
    CHECK(short_forwards.error() ==
          "A swaption surface of 4 pillar(s) reads one forward for each or none, not 2.");

    // A backbone the second tenor's law refuses as much as the first's.
    doubled.backbone = 1.0;
    REQUIRE_FALSE(emitter->follow(doubled));

    std::size_t i = 0;
    for (std::size_t t = 0; t < swaption_terms.size(); ++t)
        for (const auto& e : emitter->surface(t).expiries)
            CHECK(e.slice.theta == before[i++]);
}

TEST_CASE("a noisy contributor moves its own quotes and not the clean ones",
          "[swaption_vol_surface_emitter]") {
    std::vector<latent_contributor_spec> contributors;
    contributors.push_back(swaption_contributor("reference", 0.0, 1));
    contributors.push_back(swaption_contributor("broker", 0.01, 2));
    auto emitter = make_swaption_emitter(swaption_terms, std::move(contributors));
    REQUIRE(emitter);
    const auto points = emitter->step(std::vector<double>(emitter->driver_count(), 0.0));
    const auto per = emitter->points_per_contributor();
    std::size_t moved = 0;
    for (std::size_t i = 0; i < per; ++i) {
        REQUIRE(points[i].value);
        CHECK(*points[i].value == Catch::Approx(emitter->clean()[i]));
        if (points[per + i].value && *points[per + i].value != *points[i].value)
            ++moved;
    }
    CHECK(moved > 0);
}

TEST_CASE("a swaption surface that cannot be quoted is refused", "[swaption_vol_surface_emitter]") {
    const auto refused = [](auto made) {
        REQUIRE_FALSE(made);
        return made.error();
    };
    CHECK(refused(make_swaption_emitter({})) ==
          "A swaption surface quotes at least one swap tenor.");
    CHECK(refused(make_swaption_emitter(
              {{.term_id = "2Y", .years = 2.0}, {.term_id = "2Y", .years = 2.0}})) ==
          "The swap tenor '2Y' is named twice.");
    CHECK(refused(make_swaption_emitter({{.term_id = "0Y", .years = 0.0}})) ==
          "The swap tenor '0Y' of 0 years is not positive and finite.");
    std::vector<latent_contributor_spec> twice;
    twice.push_back(swaption_contributor("broker", 0.0, 1));
    twice.push_back(swaption_contributor("broker", 0.0, 2));
    CHECK(refused(make_swaption_emitter(swaption_terms, std::move(twice))) ==
          "The contributor 'broker' is named twice.");
}
