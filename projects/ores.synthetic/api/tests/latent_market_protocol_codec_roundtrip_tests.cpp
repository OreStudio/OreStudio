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
#include "ores.synthetic.api/messaging/latent_market_protocol.hpp"
#include "ores.testing/wire_roundtrip.hpp"
#include "ores.utility/domain/protocol_codec.hpp"
#include <catch2/catch_test_macros.hpp>

TEST_CASE("ores::synthetic::messaging::latent_check_state", "[codec][roundtrip][protocol]") {
    ores::testing::check_wire_roundtrip<ores::synthetic::messaging::latent_check_state>();
}

TEST_CASE("ores::synthetic::messaging::latent_value_point", "[codec][roundtrip][protocol]") {
    ores::testing::check_wire_roundtrip<ores::synthetic::messaging::latent_value_point>();
}

TEST_CASE("ores::synthetic::messaging::latent_view_state", "[codec][roundtrip][protocol]") {
    ores::testing::check_wire_roundtrip<ores::synthetic::messaging::latent_view_state>();
}

TEST_CASE("ores::synthetic::messaging::latent_check_change", "[codec][roundtrip][protocol]") {
    ores::testing::check_wire_roundtrip<ores::synthetic::messaging::latent_check_change>();
}

TEST_CASE("ores::synthetic::messaging::latent_law_factor", "[codec][roundtrip][protocol]") {
    ores::testing::check_wire_roundtrip<ores::synthetic::messaging::latent_law_factor>();
}

TEST_CASE("ores::synthetic::messaging::latent_law_slice", "[codec][roundtrip][protocol]") {
    ores::testing::check_wire_roundtrip<ores::synthetic::messaging::latent_law_slice>();
}

TEST_CASE("ores::synthetic::messaging::latent_law_expiry", "[codec][roundtrip][protocol]") {
    ores::testing::check_wire_roundtrip<ores::synthetic::messaging::latent_law_expiry>();
}

TEST_CASE("ores::synthetic::messaging::latent_law_setting", "[codec][roundtrip][protocol]") {
    ores::testing::check_wire_roundtrip<ores::synthetic::messaging::latent_law_setting>();
}

TEST_CASE("ores::synthetic::messaging::latent_law", "[codec][roundtrip][protocol]") {
    ores::testing::check_wire_roundtrip<ores::synthetic::messaging::latent_law>();
}

TEST_CASE("ores::synthetic::messaging::latent_object", "[codec][roundtrip][protocol]") {
    ores::testing::check_wire_roundtrip<ores::synthetic::messaging::latent_object>();
}

TEST_CASE("ores::synthetic::messaging::get_latent_market_request", "[codec][roundtrip][protocol]") {
    ores::testing::check_wire_roundtrip<ores::synthetic::messaging::get_latent_market_request>();
}

TEST_CASE("ores::synthetic::messaging::get_latent_market_response",
          "[codec][roundtrip][protocol]") {
    ores::testing::check_wire_roundtrip<ores::synthetic::messaging::get_latent_market_response>();
}

TEST_CASE("ores::synthetic::messaging::latent_point_at", "[codec][roundtrip][protocol]") {
    ores::testing::check_wire_roundtrip<ores::synthetic::messaging::latent_point_at>();
}

TEST_CASE("ores::synthetic::messaging::latent_point_path", "[codec][roundtrip][protocol]") {
    ores::testing::check_wire_roundtrip<ores::synthetic::messaging::latent_point_path>();
}

TEST_CASE("ores::synthetic::messaging::latent_turn", "[codec][roundtrip][protocol]") {
    ores::testing::check_wire_roundtrip<ores::synthetic::messaging::latent_turn>();
}

TEST_CASE("ores::synthetic::messaging::get_latent_trace_request", "[codec][roundtrip][protocol]") {
    ores::testing::check_wire_roundtrip<ores::synthetic::messaging::get_latent_trace_request>();
}

TEST_CASE("ores::synthetic::messaging::get_latent_trace_response", "[codec][roundtrip][protocol]") {
    ores::testing::check_wire_roundtrip<ores::synthetic::messaging::get_latent_trace_response>();
}
