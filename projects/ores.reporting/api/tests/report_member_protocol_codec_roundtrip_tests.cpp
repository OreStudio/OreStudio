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
#include "ores.reporting.api/domain/report_member_codec.hpp"
#include "ores.reporting.api/messaging/report_member_protocol.hpp"
#include "ores.testing/wire_roundtrip.hpp"
#include "ores.utility/domain/protocol_codec.hpp"
#include <catch2/catch_test_macros.hpp>

TEST_CASE("ores::reporting::messaging::report_member_key", "[codec][roundtrip][protocol]") {
    ores::testing::check_wire_roundtrip<ores::reporting::messaging::report_member_key>();
}

TEST_CASE("ores::reporting::messaging::report_member_write", "[codec][roundtrip][protocol]") {
    ores::testing::check_wire_roundtrip<ores::reporting::messaging::report_member_write>();
}

TEST_CASE("ores::reporting::messaging::report_member_change", "[codec][roundtrip][protocol]") {
    ores::testing::check_wire_roundtrip<ores::reporting::messaging::report_member_change>();
}

TEST_CASE("ores::reporting::messaging::report_member_removal", "[codec][roundtrip][protocol]") {
    ores::testing::check_wire_roundtrip<ores::reporting::messaging::report_member_removal>();
}

TEST_CASE("ores::reporting::messaging::report_member_lookup", "[codec][roundtrip][protocol]") {
    ores::testing::check_wire_roundtrip<ores::reporting::messaging::report_member_lookup>();
}

TEST_CASE("ores::reporting::messaging::report_members_filter", "[codec][roundtrip][protocol]") {
    ores::testing::check_wire_roundtrip<ores::reporting::messaging::report_members_filter>();
}

TEST_CASE("ores::reporting::messaging::list_report_members_request",
          "[codec][roundtrip][protocol]") {
    ores::testing::check_wire_roundtrip<ores::reporting::messaging::list_report_members_request>();
}

TEST_CASE("ores::reporting::messaging::list_report_members_response",
          "[codec][roundtrip][protocol]") {
    ores::testing::check_wire_roundtrip<ores::reporting::messaging::list_report_members_response>();
}

TEST_CASE("ores::reporting::messaging::get_report_member_request", "[codec][roundtrip][protocol]") {
    ores::testing::check_wire_roundtrip<ores::reporting::messaging::get_report_member_request>();
}

TEST_CASE("ores::reporting::messaging::get_report_member_response",
          "[codec][roundtrip][protocol]") {
    ores::testing::check_wire_roundtrip<ores::reporting::messaging::get_report_member_response>();
}

TEST_CASE("ores::reporting::messaging::get_many_report_members_request",
          "[codec][roundtrip][protocol]") {
    ores::testing::check_wire_roundtrip<
        ores::reporting::messaging::get_many_report_members_request>();
}

TEST_CASE("ores::reporting::messaging::get_many_report_members_response",
          "[codec][roundtrip][protocol]") {
    ores::testing::check_wire_roundtrip<
        ores::reporting::messaging::get_many_report_members_response>();
}

TEST_CASE("ores::reporting::messaging::put_report_member_request", "[codec][roundtrip][protocol]") {
    ores::testing::check_wire_roundtrip<ores::reporting::messaging::put_report_member_request>();
}

TEST_CASE("ores::reporting::messaging::put_report_member_response",
          "[codec][roundtrip][protocol]") {
    ores::testing::check_wire_roundtrip<ores::reporting::messaging::put_report_member_response>();
}

TEST_CASE("ores::reporting::messaging::put_many_report_members_request",
          "[codec][roundtrip][protocol]") {
    ores::testing::check_wire_roundtrip<
        ores::reporting::messaging::put_many_report_members_request>();
}

TEST_CASE("ores::reporting::messaging::put_many_report_members_response",
          "[codec][roundtrip][protocol]") {
    ores::testing::check_wire_roundtrip<
        ores::reporting::messaging::put_many_report_members_response>();
}

TEST_CASE("ores::reporting::messaging::delete_report_member_request",
          "[codec][roundtrip][protocol]") {
    ores::testing::check_wire_roundtrip<ores::reporting::messaging::delete_report_member_request>();
}

TEST_CASE("ores::reporting::messaging::delete_report_member_response",
          "[codec][roundtrip][protocol]") {
    ores::testing::check_wire_roundtrip<
        ores::reporting::messaging::delete_report_member_response>();
}

TEST_CASE("ores::reporting::messaging::delete_many_report_members_request",
          "[codec][roundtrip][protocol]") {
    ores::testing::check_wire_roundtrip<
        ores::reporting::messaging::delete_many_report_members_request>();
}

TEST_CASE("ores::reporting::messaging::delete_many_report_members_response",
          "[codec][roundtrip][protocol]") {
    ores::testing::check_wire_roundtrip<
        ores::reporting::messaging::delete_many_report_members_response>();
}

TEST_CASE("ores::reporting::messaging::list_by_composite_definition_id_report_members_request",
          "[codec][roundtrip][protocol]") {
    ores::testing::check_wire_roundtrip<
        ores::reporting::messaging::list_by_composite_definition_id_report_members_request>();
}

TEST_CASE("ores::reporting::messaging::list_by_composite_definition_id_report_members_response",
          "[codec][roundtrip][protocol]") {
    ores::testing::check_wire_roundtrip<
        ores::reporting::messaging::list_by_composite_definition_id_report_members_response>();
}
