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
#include "ores.analytics.quant/service/fx_rate_normaliser.hpp"
#include <catch2/catch_test_macros.hpp>
#include <cmath>

using namespace ores::analytics::quant::domain;
using namespace ores::analytics::quant::service;

namespace {

/// What the Bank of Canada publishes for the rupiah, in the direction it states
/// it: 0.000077 Canadian dollars bought one rupiah.
constexpr double boc_cad_per_idr = 0.000077;

fx_rate_convention cad_per_idr(int decimal_places) {
    return fx_rate_convention{
        .base_code = "CAD",
        .quote_code = "IDR",
        .rounding = rounding_convention::closest,
        .decimal_places = decimal_places,
    };
}

fx_rate_convention usd_per_cad() {
    return fx_rate_convention{
        .base_code = "USD",
        .quote_code = "CAD",
        .rounding = rounding_convention::closest,
        .decimal_places = 4,
    };
}

}

TEST_CASE("a rate stated in the market's direction is kept", "[quant][fx_rate_normaliser]") {
    const auto out = fx_rate_normaliser::normalise(
        published_fx_rate{.base_code = "USD", .quote_code = "CAD", .rate = 1.3978}, usd_per_cad());

    REQUIRE(out.has_value());
    CHECK(out->base_code == "USD");
    CHECK(out->quote_code == "CAD");
    CHECK(out->rate == 1.3978);
    CHECK(out->decimal_places == 4);
    CHECK_FALSE(out->inverted);
}

TEST_CASE("a rate the publisher states in the pair's direction keeps every published digit",
          "[quant][fx_rate_normaliser]") {
    // The convention states two places, and the published rate has four: the four are kept,
    // because the platform was given this number and did not derive it.
    const auto out = fx_rate_normaliser::normalise(
        published_fx_rate{.base_code = "CAD", .quote_code = "IDR", .rate = 12987.013},
        cad_per_idr(2));

    REQUIRE(out.has_value());
    CHECK(std::abs(out->rate - 12987.013) < 1e-9);
    CHECK_FALSE(out->inverted);
}

TEST_CASE("a rate stated the other way is inverted", "[quant][fx_rate_normaliser]") {
    const auto out = fx_rate_normaliser::normalise(
        published_fx_rate{.base_code = "IDR", .quote_code = "CAD", .rate = boc_cad_per_idr},
        cad_per_idr(2));

    REQUIRE(out.has_value());
    CHECK(out->base_code == "CAD");
    CHECK(out->quote_code == "IDR");
    CHECK(std::abs(out->rate - 12987.01) < 1e-9);
    CHECK(out->inverted);
}

TEST_CASE("the inversion is cut at the places the convention states",
          "[quant][fx_rate_normaliser]") {
    const auto published =
        published_fx_rate{.base_code = "IDR", .quote_code = "CAD", .rate = boc_cad_per_idr};

    const auto fourth = fx_rate_normaliser::normalise(published, cad_per_idr(4));
    const auto none = fx_rate_normaliser::normalise(published, cad_per_idr(0));

    REQUIRE(fourth.has_value());
    REQUIRE(none.has_value());
    CHECK(std::abs(fourth->rate - 12987.013) < 1e-9);
    CHECK(fourth->decimal_places == 4);
    CHECK(none->rate == 12987.0);
    CHECK(none->decimal_places == 0);
}

TEST_CASE("the rounding method is the convention's", "[quant][fx_rate_normaliser]") {
    // 1 / 0.000128 is exactly 7812.5, so every method has its own answer.
    const auto published =
        published_fx_rate{.base_code = "IDR", .quote_code = "CAD", .rate = 0.000128};
    const auto rounded = [&](rounding_convention convention) {
        auto convention_for = cad_per_idr(0);
        convention_for.rounding = convention;
        const auto out = fx_rate_normaliser::normalise(published, convention_for);
        REQUIRE(out.has_value());
        return out->rate;
    };

    CHECK(rounded(rounding_convention::closest) == 7813.0);
    CHECK(rounded(rounding_convention::up) == 7813.0);
    CHECK(rounded(rounding_convention::ceiling) == 7813.0);
    CHECK(rounded(rounding_convention::down) == 7812.0);
    CHECK(rounded(rounding_convention::floor) == 7812.0);
}

TEST_CASE("the methods keep their meaning below zero", "[quant][fx_rate_normaliser]") {
    CHECK(round_to(-2.349, 2, rounding_convention::down) == -2.34);
    CHECK(round_to(-2.349, 2, rounding_convention::floor) == -2.35);
    CHECK(round_to(-2.341, 2, rounding_convention::up) == -2.35);
    CHECK(round_to(-2.341, 2, rounding_convention::ceiling) == -2.34);
    CHECK(round_to(2.345, 2, rounding_convention::closest) == 2.35);
    CHECK(round_to(2.344, 2, rounding_convention::closest) == 2.34);
}

TEST_CASE("a rate of zero cannot be inverted", "[quant][fx_rate_normaliser]") {
    const auto out = fx_rate_normaliser::normalise(
        published_fx_rate{.base_code = "IDR", .quote_code = "CAD", .rate = 0.0}, cad_per_idr(2));

    REQUIRE_FALSE(out.has_value());
    CHECK(out.error().find("no reciprocal") != std::string::npos);
}

TEST_CASE("a pair the convention does not name is refused", "[quant][fx_rate_normaliser]") {
    const auto out = fx_rate_normaliser::normalise(
        published_fx_rate{.base_code = "JPY", .quote_code = "CAD", .rate = 0.009}, cad_per_idr(2));

    REQUIRE_FALSE(out.has_value());
    CHECK(out.error().find("neither the convention's pair") != std::string::npos);
}

TEST_CASE("the rounding type is read from its code", "[quant][rounding_convention]") {
    CHECK(rounding_convention_named("Closest") == rounding_convention::closest);
    CHECK(rounding_convention_named("Floor") == rounding_convention::floor);
    CHECK_FALSE(rounding_convention_named("nearest").has_value());
    CHECK(name_of(rounding_convention::ceiling) == "Ceiling");
}
