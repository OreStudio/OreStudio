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
#include "ores.analytics.quant/service/cap_floor_law.hpp"
#include "ores.analytics.quant/service/essvi_surface.hpp"
#include <catch2/catch_approx.hpp>
#include <catch2/catch_test_macros.hpp>
#include <cmath>

using namespace ores::analytics::quant::service;

namespace {

const essvi_slice tenor_law{.theta = 1.0e-4, .rho = -0.2, .psi = 0.4 * 1.0e-2};
const essvi_slice caplet_law{.theta = 1.2e-4, .rho = -0.1, .psi = 0.5 * std::sqrt(1.2e-4)};

double curvature(const essvi_slice& s) {
    return s.psi / std::sqrt(s.theta);
}

}

TEST_CASE("a swaption tenor on its law gives the caplet law's slice", "[cap_floor_law]") {
    const auto caplet = caplet_slice_of(tenor_law, tenor_law, caplet_law);
    CHECK(caplet.theta == Catch::Approx(caplet_law.theta).epsilon(1e-14));
    CHECK(caplet.rho == Catch::Approx(caplet_law.rho).epsilon(1e-14));
    CHECK(caplet.psi == Catch::Approx(caplet_law.psi).epsilon(1e-14));
}

TEST_CASE("a caplet's ATM variance strays from its law as the tenor's does", "[cap_floor_law]") {
    auto tenor = tenor_law;
    tenor.theta *= 1.1;
    tenor.psi *= std::sqrt(1.1);
    const auto caplet = caplet_slice_of(tenor, tenor_law, caplet_law);
    CHECK(caplet.theta == Catch::Approx(1.1 * caplet_law.theta));
    CHECK(curvature(caplet) == Catch::Approx(curvature(caplet_law)));
    CHECK(caplet.rho == Catch::Approx(caplet_law.rho));
}

TEST_CASE("a caplet's skew and curvature stray from its law by the tenor's", "[cap_floor_law]") {
    auto tenor = tenor_law;
    tenor.rho += 0.15;
    tenor.psi += 0.05 * std::sqrt(tenor.theta);
    const auto caplet = caplet_slice_of(tenor, tenor_law, caplet_law);
    CHECK(caplet.theta == Catch::Approx(caplet_law.theta));
    CHECK(caplet.rho == Catch::Approx(caplet_law.rho + 0.15));
    CHECK(curvature(caplet) == Catch::Approx(curvature(caplet_law) + 0.05));
}

TEST_CASE("a caplet slice is held free of butterfly arbitrage", "[cap_floor_law]") {
    auto tenor = tenor_law;
    tenor.rho = 0.95;
    tenor.psi = 40.0 * std::sqrt(tenor.theta);
    const auto caplet = caplet_slice_of(tenor, tenor_law, caplet_law);
    CHECK(std::abs(caplet.rho) <= essvi_rho_bound);
    CHECK(essvi_butterfly_free(caplet));
}
