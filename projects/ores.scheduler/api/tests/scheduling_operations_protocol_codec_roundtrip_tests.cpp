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
#include "ores.scheduler.api/messaging/scheduling_operations_protocol.hpp"
#include "ores.testing/wire_roundtrip.hpp"
#include "ores.utility/domain/protocol_codec.hpp"
#include <catch2/catch_test_macros.hpp>

TEST_CASE("ores::scheduler::messaging::get_job_instances_request", "[codec][roundtrip][protocol]") {
    ores::testing::check_wire_roundtrip<ores::scheduler::messaging::get_job_instances_request>();
}

TEST_CASE("ores::scheduler::messaging::job_instance_summary", "[codec][roundtrip][protocol]") {
    ores::testing::check_wire_roundtrip<ores::scheduler::messaging::job_instance_summary>();
}

TEST_CASE("ores::scheduler::messaging::get_job_instances_response",
          "[codec][roundtrip][protocol]") {
    ores::testing::check_wire_roundtrip<ores::scheduler::messaging::get_job_instances_response>();
}

TEST_CASE("ores::scheduler::messaging::get_scheduler_status_request",
          "[codec][roundtrip][protocol]") {
    ores::testing::check_wire_roundtrip<ores::scheduler::messaging::get_scheduler_status_request>();
}

TEST_CASE("ores::scheduler::messaging::job_schedule_status", "[codec][roundtrip][protocol]") {
    ores::testing::check_wire_roundtrip<ores::scheduler::messaging::job_schedule_status>();
}

TEST_CASE("ores::scheduler::messaging::get_scheduler_status_response",
          "[codec][roundtrip][protocol]") {
    ores::testing::check_wire_roundtrip<
        ores::scheduler::messaging::get_scheduler_status_response>();
}

TEST_CASE("ores::scheduler::messaging::list_store_bounds_request", "[codec][roundtrip][protocol]") {
    ores::testing::check_wire_roundtrip<ores::scheduler::messaging::list_store_bounds_request>();
}

TEST_CASE("ores::scheduler::messaging::store_bound_action", "[codec][roundtrip][protocol]") {
    ores::testing::check_wire_roundtrip<ores::scheduler::messaging::store_bound_action>();
}

TEST_CASE("ores::scheduler::messaging::store_last_run", "[codec][roundtrip][protocol]") {
    ores::testing::check_wire_roundtrip<ores::scheduler::messaging::store_last_run>();
}

TEST_CASE("ores::scheduler::messaging::store_size", "[codec][roundtrip][protocol]") {
    ores::testing::check_wire_roundtrip<ores::scheduler::messaging::store_size>();
}

TEST_CASE("ores::scheduler::messaging::store_bound", "[codec][roundtrip][protocol]") {
    ores::testing::check_wire_roundtrip<ores::scheduler::messaging::store_bound>();
}

TEST_CASE("ores::scheduler::messaging::list_store_bounds_response",
          "[codec][roundtrip][protocol]") {
    ores::testing::check_wire_roundtrip<ores::scheduler::messaging::list_store_bounds_response>();
}

TEST_CASE("ores::scheduler::messaging::list_store_samples_request",
          "[codec][roundtrip][protocol]") {
    ores::testing::check_wire_roundtrip<ores::scheduler::messaging::list_store_samples_request>();
}

TEST_CASE("ores::scheduler::messaging::store_sample", "[codec][roundtrip][protocol]") {
    ores::testing::check_wire_roundtrip<ores::scheduler::messaging::store_sample>();
}

TEST_CASE("ores::scheduler::messaging::list_store_samples_response",
          "[codec][roundtrip][protocol]") {
    ores::testing::check_wire_roundtrip<ores::scheduler::messaging::list_store_samples_response>();
}

TEST_CASE("ores::scheduler::messaging::list_capacity_samples_request",
          "[codec][roundtrip][protocol]") {
    ores::testing::check_wire_roundtrip<
        ores::scheduler::messaging::list_capacity_samples_request>();
}

TEST_CASE("ores::scheduler::messaging::capacity_sample", "[codec][roundtrip][protocol]") {
    ores::testing::check_wire_roundtrip<ores::scheduler::messaging::capacity_sample>();
}

TEST_CASE("ores::scheduler::messaging::list_capacity_samples_response",
          "[codec][roundtrip][protocol]") {
    ores::testing::check_wire_roundtrip<
        ores::scheduler::messaging::list_capacity_samples_response>();
}

TEST_CASE("ores::scheduler::messaging::list_largest_relations_request",
          "[codec][roundtrip][protocol]") {
    ores::testing::check_wire_roundtrip<
        ores::scheduler::messaging::list_largest_relations_request>();
}

TEST_CASE("ores::scheduler::messaging::relation_size_point", "[codec][roundtrip][protocol]") {
    ores::testing::check_wire_roundtrip<ores::scheduler::messaging::relation_size_point>();
}

TEST_CASE("ores::scheduler::messaging::largest_relation", "[codec][roundtrip][protocol]") {
    ores::testing::check_wire_roundtrip<ores::scheduler::messaging::largest_relation>();
}

TEST_CASE("ores::scheduler::messaging::list_largest_relations_response",
          "[codec][roundtrip][protocol]") {
    ores::testing::check_wire_roundtrip<
        ores::scheduler::messaging::list_largest_relations_response>();
}
