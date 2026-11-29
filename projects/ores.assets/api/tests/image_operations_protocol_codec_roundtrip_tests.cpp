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
#include "ores.assets.api/messaging/image_operations_protocol.hpp"
#include "ores.testing/wire_roundtrip.hpp"
#include "ores.utility/domain/protocol_codec.hpp"
#include <catch2/catch_test_macros.hpp>

TEST_CASE("ores::assets::messaging::upload_image_request", "[codec][roundtrip][protocol]") {
    ores::testing::check_wire_roundtrip<ores::assets::messaging::upload_image_request>();
}

TEST_CASE("ores::assets::messaging::upload_image_response", "[codec][roundtrip][protocol]") {
    ores::testing::check_wire_roundtrip<ores::assets::messaging::upload_image_response>();
}

TEST_CASE("ores::assets::messaging::get_image_upload_policy_request",
          "[codec][roundtrip][protocol]") {
    ores::testing::check_wire_roundtrip<ores::assets::messaging::get_image_upload_policy_request>();
}

TEST_CASE("ores::assets::messaging::get_image_upload_policy_response",
          "[codec][roundtrip][protocol]") {
    ores::testing::check_wire_roundtrip<
        ores::assets::messaging::get_image_upload_policy_response>();
}

TEST_CASE("ores::assets::messaging::ensure_image_request", "[codec][roundtrip][protocol]") {
    ores::testing::check_wire_roundtrip<ores::assets::messaging::ensure_image_request>();
}

TEST_CASE("ores::assets::messaging::ensure_image_response", "[codec][roundtrip][protocol]") {
    ores::testing::check_wire_roundtrip<ores::assets::messaging::ensure_image_response>();
}

TEST_CASE("ores::assets::messaging::get_image_by_code_request", "[codec][roundtrip][protocol]") {
    ores::testing::check_wire_roundtrip<ores::assets::messaging::get_image_by_code_request>();
}

TEST_CASE("ores::assets::messaging::get_image_by_code_response", "[codec][roundtrip][protocol]") {
    ores::testing::check_wire_roundtrip<ores::assets::messaging::get_image_by_code_response>();
}
