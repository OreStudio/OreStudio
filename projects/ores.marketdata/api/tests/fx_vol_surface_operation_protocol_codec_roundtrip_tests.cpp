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
/**
 * AUTO-GENERATED FILE - DO NOT EDIT MANUALLY
 * Template: cpp_protocol_codec_roundtrip_tests.cpp.mustache
 * To modify, update the template and regenerate.
 */
#include "ores.marketdata.api/messaging/fx_vol_surface_operation_protocol.hpp"
#include "ores.testing/wire_roundtrip.hpp"
#include "ores.utility/domain/protocol_codec.hpp"
#include <catch2/catch_test_macros.hpp>

TEST_CASE("ores::marketdata::messaging::fx_vol_pillar_fit", "[codec][roundtrip][protocol]") {
    ores::testing::check_wire_roundtrip<ores::marketdata::messaging::fx_vol_pillar_fit>();
}

TEST_CASE("ores::marketdata::messaging::fx_vol_expiry_fit", "[codec][roundtrip][protocol]") {
    ores::testing::check_wire_roundtrip<ores::marketdata::messaging::fx_vol_expiry_fit>();
}

TEST_CASE("ores::marketdata::messaging::fx_vol_grid_point", "[codec][roundtrip][protocol]") {
    ores::testing::check_wire_roundtrip<ores::marketdata::messaging::fx_vol_grid_point>();
}

TEST_CASE("ores::marketdata::messaging::fx_vol_violation", "[codec][roundtrip][protocol]") {
    ores::testing::check_wire_roundtrip<ores::marketdata::messaging::fx_vol_violation>();
}

TEST_CASE("ores::marketdata::messaging::fx_vol_missing_pillar", "[codec][roundtrip][protocol]") {
    ores::testing::check_wire_roundtrip<ores::marketdata::messaging::fx_vol_missing_pillar>();
}

TEST_CASE("ores::marketdata::messaging::calibrate_fx_vol_surface_request",
          "[codec][roundtrip][protocol]") {
    ores::testing::check_wire_roundtrip<
        ores::marketdata::messaging::calibrate_fx_vol_surface_request>();
}

TEST_CASE("ores::marketdata::messaging::calibrate_fx_vol_surface_response",
          "[codec][roundtrip][protocol]") {
    ores::testing::check_wire_roundtrip<
        ores::marketdata::messaging::calibrate_fx_vol_surface_response>();
}

TEST_CASE("ores::marketdata::messaging::publish_fx_vol_surface_request",
          "[codec][roundtrip][protocol]") {
    ores::testing::check_wire_roundtrip<
        ores::marketdata::messaging::publish_fx_vol_surface_request>();
}

TEST_CASE("ores::marketdata::messaging::publish_fx_vol_surface_response",
          "[codec][roundtrip][protocol]") {
    ores::testing::check_wire_roundtrip<
        ores::marketdata::messaging::publish_fx_vol_surface_response>();
}

TEST_CASE("ores::marketdata::messaging::get_fx_vol_surface_publish_subject_request",
          "[codec][roundtrip][protocol]") {
    ores::testing::check_wire_roundtrip<
        ores::marketdata::messaging::get_fx_vol_surface_publish_subject_request>();
}

TEST_CASE("ores::marketdata::messaging::get_fx_vol_surface_publish_subject_response",
          "[codec][roundtrip][protocol]") {
    ores::testing::check_wire_roundtrip<
        ores::marketdata::messaging::get_fx_vol_surface_publish_subject_response>();
}

TEST_CASE("ores::marketdata::messaging::fx_vol_surface_point", "[codec][roundtrip][protocol]") {
    ores::testing::check_wire_roundtrip<ores::marketdata::messaging::fx_vol_surface_point>();
}

TEST_CASE("ores::marketdata::messaging::surface_state", "[codec][roundtrip][protocol]") {
    ores::testing::check_wire_roundtrip<ores::marketdata::messaging::surface_state>();
}

TEST_CASE("ores::marketdata::messaging::surface_grid", "[codec][roundtrip][protocol]") {
    ores::testing::check_wire_roundtrip<ores::marketdata::messaging::surface_grid>();
}

TEST_CASE("ores::marketdata::messaging::get_published_fx_vol_surface_request",
          "[codec][roundtrip][protocol]") {
    ores::testing::check_wire_roundtrip<
        ores::marketdata::messaging::get_published_fx_vol_surface_request>();
}

TEST_CASE("ores::marketdata::messaging::get_published_fx_vol_surface_response",
          "[codec][roundtrip][protocol]") {
    ores::testing::check_wire_roundtrip<
        ores::marketdata::messaging::get_published_fx_vol_surface_response>();
}

TEST_CASE("ores::marketdata::messaging::published_fx_vol_surface", "[codec][roundtrip][protocol]") {
    ores::testing::check_wire_roundtrip<ores::marketdata::messaging::published_fx_vol_surface>();
}

TEST_CASE("ores::marketdata::messaging::published_fx_vol_surface_shape",
          "[codec][roundtrip][protocol]") {
    ores::testing::check_wire_roundtrip<
        ores::marketdata::messaging::published_fx_vol_surface_shape>();
}

TEST_CASE("ores::marketdata::messaging::list_published_fx_vol_surfaces_request",
          "[codec][roundtrip][protocol]") {
    ores::testing::check_wire_roundtrip<
        ores::marketdata::messaging::list_published_fx_vol_surfaces_request>();
}

TEST_CASE("ores::marketdata::messaging::list_published_fx_vol_surfaces_response",
          "[codec][roundtrip][protocol]") {
    ores::testing::check_wire_roundtrip<
        ores::marketdata::messaging::list_published_fx_vol_surfaces_response>();
}
