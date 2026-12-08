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
#include "ores.marketdata.service/app/published_surface_shapes.hpp"
#include <catch2/catch_test_macros.hpp>

using namespace ores::marketdata::service::app;

TEST_CASE("the shape of a surface is its volatility by expiry, shortest first",
          "[app][published_surface_shapes]") {
    const auto shape = surface_shape_of({{"1Y", "", 0.12}, {"1W", "", 0.10}, {"3M", "", 0.11}});

    CHECK(shape == std::vector<double>{0.10, 0.11, 0.12});
}

TEST_CASE("the shape of a surface with terms is read at its middle term",
          "[app][published_surface_shapes]") {
    const auto shape = surface_shape_of({{"1Y", "10Y", 0.31},
                                         {"1M", "10Y", 0.30},
                                         {"1Y", "2Y", 0.21},
                                         {"1M", "2Y", 0.20},
                                         {"1Y", "5Y", 0.26},
                                         {"1M", "5Y", 0.25}});

    CHECK(shape == std::vector<double>{0.25, 0.26});
}

TEST_CASE("a point whose expiry does not read leaves the surface with no shape",
          "[app][published_surface_shapes]") {
    CHECK(surface_shape_of({{"1Y", "", 0.12}, {"", "", 0.10}}).empty());
    CHECK(surface_shape_of({{"1Y", "soon", 0.12}}).empty());
    CHECK(surface_shape_of({}).empty());
}
