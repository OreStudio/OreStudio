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
#include "ores.telemetry.core/domain/service_state.hpp"
#include "ores.telemetry.core/messaging/service_samples_protocol.hpp"
#include "ores.testing/wire_roundtrip.hpp"
#include "ores.utility/domain/protocol_codec.hpp"
#include <catch2/catch_test_macros.hpp>

TEST_CASE("ores::telemetry::messaging::service_sample", "[codec][roundtrip][protocol]") {
    ores::testing::check_wire_roundtrip<ores::telemetry::messaging::service_sample>();
}

TEST_CASE("ores::telemetry::messaging::service_heartbeat_message", "[codec][roundtrip][protocol]") {
    ores::testing::check_wire_roundtrip<ores::telemetry::messaging::service_heartbeat_message>();
}

TEST_CASE("ores::telemetry::messaging::get_service_samples_request",
          "[codec][roundtrip][protocol]") {
    ores::testing::check_wire_roundtrip<ores::telemetry::messaging::get_service_samples_request>();
}

TEST_CASE("ores::telemetry::messaging::get_service_samples_response",
          "[codec][roundtrip][protocol]") {
    ores::testing::check_wire_roundtrip<ores::telemetry::messaging::get_service_samples_response>();
}

TEST_CASE("ores::telemetry::messaging::service_roster_slot", "[codec][roundtrip][protocol]") {
    ores::testing::check_wire_roundtrip<ores::telemetry::messaging::service_roster_slot>();
}

TEST_CASE("ores::telemetry::messaging::get_service_roster_request",
          "[codec][roundtrip][protocol]") {
    ores::testing::check_wire_roundtrip<ores::telemetry::messaging::get_service_roster_request>();
}

TEST_CASE("ores::telemetry::messaging::get_service_roster_response",
          "[codec][roundtrip][protocol]") {
    ores::testing::check_wire_roundtrip<ores::telemetry::messaging::get_service_roster_response>();
}

TEST_CASE("ores::telemetry::messaging::service_grant", "[codec][roundtrip][protocol]") {
    ores::testing::check_wire_roundtrip<ores::telemetry::messaging::service_grant>();
}

TEST_CASE("ores::telemetry::messaging::service_db_access", "[codec][roundtrip][protocol]") {
    ores::testing::check_wire_roundtrip<ores::telemetry::messaging::service_db_access>();
}

TEST_CASE("ores::telemetry::messaging::service_secret_ref", "[codec][roundtrip][protocol]") {
    ores::testing::check_wire_roundtrip<ores::telemetry::messaging::service_secret_ref>();
}

TEST_CASE("ores::telemetry::messaging::service_details", "[codec][roundtrip][protocol]") {
    ores::testing::check_wire_roundtrip<ores::telemetry::messaging::service_details>();
}

TEST_CASE("ores::telemetry::messaging::get_service_details_request",
          "[codec][roundtrip][protocol]") {
    ores::testing::check_wire_roundtrip<ores::telemetry::messaging::get_service_details_request>();
}

TEST_CASE("ores::telemetry::messaging::get_service_details_response",
          "[codec][roundtrip][protocol]") {
    ores::testing::check_wire_roundtrip<ores::telemetry::messaging::get_service_details_response>();
}

TEST_CASE("ores::telemetry::messaging::service_summary", "[codec][roundtrip][protocol]") {
    ores::testing::check_wire_roundtrip<ores::telemetry::messaging::service_summary>();
}

TEST_CASE("ores::telemetry::messaging::get_service_catalogue_request",
          "[codec][roundtrip][protocol]") {
    ores::testing::check_wire_roundtrip<
        ores::telemetry::messaging::get_service_catalogue_request>();
}

TEST_CASE("ores::telemetry::messaging::get_service_catalogue_response",
          "[codec][roundtrip][protocol]") {
    ores::testing::check_wire_roundtrip<
        ores::telemetry::messaging::get_service_catalogue_response>();
}
