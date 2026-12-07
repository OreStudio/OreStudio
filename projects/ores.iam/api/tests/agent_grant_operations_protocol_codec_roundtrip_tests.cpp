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
#include "ores.iam.api/domain/agent_call_codec.hpp"
#include "ores.iam.api/domain/agent_grant_codec.hpp"
#include "ores.iam.api/domain/agent_held_write_codec.hpp"
#include "ores.iam.api/domain/agent_key_codec.hpp"
#include "ores.iam.api/messaging/agent_grant_operations_protocol.hpp"
#include "ores.testing/wire_roundtrip.hpp"
#include "ores.utility/domain/protocol_codec.hpp"
#include <catch2/catch_test_macros.hpp>

TEST_CASE("ores::iam::messaging::create_agent_grant_request", "[codec][roundtrip][protocol]") {
    ores::testing::check_wire_roundtrip<ores::iam::messaging::create_agent_grant_request>();
}

TEST_CASE("ores::iam::messaging::create_agent_grant_response", "[codec][roundtrip][protocol]") {
    ores::testing::check_wire_roundtrip<ores::iam::messaging::create_agent_grant_response>();
}

TEST_CASE("ores::iam::messaging::create_agent_key_request", "[codec][roundtrip][protocol]") {
    ores::testing::check_wire_roundtrip<ores::iam::messaging::create_agent_key_request>();
}

TEST_CASE("ores::iam::messaging::create_agent_key_response", "[codec][roundtrip][protocol]") {
    ores::testing::check_wire_roundtrip<ores::iam::messaging::create_agent_key_response>();
}

TEST_CASE("ores::iam::messaging::revoke_agent_grant_request", "[codec][roundtrip][protocol]") {
    ores::testing::check_wire_roundtrip<ores::iam::messaging::revoke_agent_grant_request>();
}

TEST_CASE("ores::iam::messaging::revoke_agent_grant_response", "[codec][roundtrip][protocol]") {
    ores::testing::check_wire_roundtrip<ores::iam::messaging::revoke_agent_grant_response>();
}

TEST_CASE("ores::iam::messaging::revoke_agent_key_request", "[codec][roundtrip][protocol]") {
    ores::testing::check_wire_roundtrip<ores::iam::messaging::revoke_agent_key_request>();
}

TEST_CASE("ores::iam::messaging::revoke_agent_key_response", "[codec][roundtrip][protocol]") {
    ores::testing::check_wire_roundtrip<ores::iam::messaging::revoke_agent_key_response>();
}

TEST_CASE("ores::iam::messaging::exchange_agent_key_request", "[codec][roundtrip][protocol]") {
    ores::testing::check_wire_roundtrip<ores::iam::messaging::exchange_agent_key_request>();
}

TEST_CASE("ores::iam::messaging::exchange_agent_key_response", "[codec][roundtrip][protocol]") {
    ores::testing::check_wire_roundtrip<ores::iam::messaging::exchange_agent_key_response>();
}

TEST_CASE("ores::iam::messaging::rotate_agent_key_request", "[codec][roundtrip][protocol]") {
    ores::testing::check_wire_roundtrip<ores::iam::messaging::rotate_agent_key_request>();
}

TEST_CASE("ores::iam::messaging::rotate_agent_key_response", "[codec][roundtrip][protocol]") {
    ores::testing::check_wire_roundtrip<ores::iam::messaging::rotate_agent_key_response>();
}

TEST_CASE("ores::iam::messaging::list_own_agent_grants_request", "[codec][roundtrip][protocol]") {
    ores::testing::check_wire_roundtrip<ores::iam::messaging::list_own_agent_grants_request>();
}

TEST_CASE("ores::iam::messaging::list_own_agent_grants_response", "[codec][roundtrip][protocol]") {
    ores::testing::check_wire_roundtrip<ores::iam::messaging::list_own_agent_grants_response>();
}

TEST_CASE("ores::iam::messaging::list_every_agent_grant_request", "[codec][roundtrip][protocol]") {
    ores::testing::check_wire_roundtrip<ores::iam::messaging::list_every_agent_grant_request>();
}

TEST_CASE("ores::iam::messaging::list_every_agent_grant_response", "[codec][roundtrip][protocol]") {
    ores::testing::check_wire_roundtrip<ores::iam::messaging::list_every_agent_grant_response>();
}

TEST_CASE("ores::iam::messaging::list_own_agent_activity_request", "[codec][roundtrip][protocol]") {
    ores::testing::check_wire_roundtrip<ores::iam::messaging::list_own_agent_activity_request>();
}

TEST_CASE("ores::iam::messaging::list_own_agent_activity_response",
          "[codec][roundtrip][protocol]") {
    ores::testing::check_wire_roundtrip<ores::iam::messaging::list_own_agent_activity_response>();
}

TEST_CASE("ores::iam::messaging::issue_agent_replay_token_request",
          "[codec][roundtrip][protocol]") {
    ores::testing::check_wire_roundtrip<ores::iam::messaging::issue_agent_replay_token_request>();
}

TEST_CASE("ores::iam::messaging::issue_agent_replay_token_response",
          "[codec][roundtrip][protocol]") {
    ores::testing::check_wire_roundtrip<ores::iam::messaging::issue_agent_replay_token_response>();
}

TEST_CASE("ores::iam::messaging::get_agent_held_write_request", "[codec][roundtrip][protocol]") {
    ores::testing::check_wire_roundtrip<ores::iam::messaging::get_agent_held_write_request>();
}

TEST_CASE("ores::iam::messaging::get_agent_held_write_response", "[codec][roundtrip][protocol]") {
    ores::testing::check_wire_roundtrip<ores::iam::messaging::get_agent_held_write_response>();
}
