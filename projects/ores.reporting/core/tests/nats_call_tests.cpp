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
#include "ores.marketdata.api/messaging/operations_protocol.hpp"
#include "ores.nats/domain/message.hpp"
#include "ores.nats/service/nats_connect_error.hpp"
#include "ores.nats/service/timeouts.hpp"
#include "ores.reporting.core/service/nats_call.hpp"
#include <catch2/catch_test_macros.hpp>
#include <catch2/matchers/catch_matchers_string.hpp>
#include <chrono>
#include <cstddef>
#include <functional>
#include <optional>
#include <stdexcept>
#include <string>
#include <string_view>
#include <vector>

namespace {

using ores::marketdata::messaging::export_market_data_to_storage_request;
using ores::marketdata::messaging::export_market_data_to_storage_response;
using ores::nats::service::nats_connect_error;
using ores::nats::service::nats_error_kind;
using ores::reporting::service::nats_call;
using ores::reporting::service::patient_call_policy;

/// A client that answers from a script, one entry per attempt, and records
/// how long each attempt was allowed to wait.
struct scripted_client {
    std::vector<std::function<ores::nats::message()>> script;
    std::vector<std::chrono::milliseconds> timeouts;

    ores::nats::message authenticated_request(std::string_view,
                                              const std::vector<std::byte>&,
                                              std::chrono::milliseconds timeout) {
        timeouts.push_back(timeout);
        const auto index = timeouts.size() - 1;
        if (index >= script.size())
            throw std::runtime_error("the script ran out");
        return script[index]();
    }
};

ores::nats::message export_answer(int series_count) {
    export_market_data_to_storage_response response;
    response.success = true;
    response.series_count = series_count;
    ores::nats::message msg;
    msg.data = ores::nats::default_wire_codec().encode(response);
    return msg;
}

ores::nats::message timed_out() {
    throw nats_connect_error(nats_error_kind::request_timeout, "no reply in time");
}

ores::nats::message nobody_listening() {
    throw nats_connect_error(nats_error_kind::services_unavailable, "no responders");
}

/// The patient policy, with its waits recorded rather than spent.
ores::service::messaging::request_retry_policy
recorded_policy(std::vector<std::chrono::milliseconds>& waits) {
    auto policy = patient_call_policy();
    policy.wait = [&waits](std::chrono::milliseconds delay) {
        waits.push_back(delay);
    };
    return policy;
}

}

TEST_CASE("a_call_without_a_deadline_waits_the_default_timeout_once", "[nats_call]") {
    scripted_client client;
    client.script.push_back([] { return export_answer(3); });

    std::string error;
    const auto answer = nats_call(client, export_market_data_to_storage_request{}, error);

    REQUIRE(answer);
    CHECK(answer->series_count == 3);
    REQUIRE(client.timeouts.size() == 1);
    CHECK(client.timeouts.front() == ores::nats::service::default_request_timeout);
}

TEST_CASE("a_call_with_a_deadline_waits_until_the_deadline", "[nats_call]") {
    scripted_client client;
    client.script.push_back([] { return export_answer(5); });

    std::string error;
    const auto deadline = std::chrono::steady_clock::now() + std::chrono::minutes{10};
    const auto answer = nats_call(client, export_market_data_to_storage_request{}, error, deadline);

    REQUIRE(answer);
    CHECK(answer->series_count == 5);
    REQUIRE(client.timeouts.size() == 1);
    CHECK(client.timeouts.front() > std::chrono::minutes{9});
    CHECK(client.timeouts.front() <= std::chrono::minutes{10});
}

TEST_CASE("a_call_that_timed_out_is_not_sent_again", "[nats_call]") {
    scripted_client client;
    client.script.push_back(timed_out);
    client.script.push_back([] { return export_answer(5); });

    std::vector<std::chrono::milliseconds> waits;
    std::string error;
    const auto deadline = std::chrono::steady_clock::now() + std::chrono::minutes{10};
    const auto answer = nats_call(
        client, export_market_data_to_storage_request{}, error, deadline, recorded_policy(waits));

    CHECK_FALSE(answer);
    CHECK(client.timeouts.size() == 1);
    CHECK(waits.empty());
    CHECK_THAT(error, Catch::Matchers::ContainsSubstring("failed after 1 attempt"));
    CHECK_THAT(error, Catch::Matchers::ContainsSubstring("no reply in time"));
}

TEST_CASE("a_call_no_service_took_is_sent_again_after_a_growing_wait", "[nats_call]") {
    scripted_client client;
    client.script.push_back(nobody_listening);
    client.script.push_back(nobody_listening);
    client.script.push_back([] { return export_answer(7); });

    std::vector<std::chrono::milliseconds> waits;
    std::string error;
    const auto deadline = std::chrono::steady_clock::now() + std::chrono::minutes{10};
    const auto answer = nats_call(
        client, export_market_data_to_storage_request{}, error, deadline, recorded_policy(waits));

    REQUIRE(answer);
    CHECK(answer->series_count == 7);
    CHECK(client.timeouts.size() == 3);
    REQUIRE(waits.size() == 2);
    // The first wait is jittered within half to all of one second, the second
    // within half to all of two.
    CHECK(waits[0] >= std::chrono::milliseconds{500});
    CHECK(waits[0] <= std::chrono::seconds{1});
    CHECK(waits[1] >= std::chrono::seconds{1});
    CHECK(waits[1] <= std::chrono::seconds{2});
}

TEST_CASE("a_call_no_service_takes_stops_at_the_deadline", "[nats_call]") {
    scripted_client client;
    client.script.push_back(nobody_listening);
    client.script.push_back([] { return export_answer(7); });

    std::vector<std::chrono::milliseconds> waits;
    std::string error;
    const auto deadline = std::chrono::steady_clock::now() - std::chrono::seconds{1};
    const auto answer = nats_call(
        client, export_market_data_to_storage_request{}, error, deadline, recorded_policy(waits));

    CHECK_FALSE(answer);
    CHECK(client.timeouts.size() == 1);
    CHECK(waits.empty());
}
