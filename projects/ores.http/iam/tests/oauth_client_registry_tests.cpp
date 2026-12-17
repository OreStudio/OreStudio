/* -*- mode: c++; tab-width: 4; c-basic-offset: 4; indent-tabs-mode: nil -*-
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
#include "ores.http/routes/iam/oauth_client_registry.hpp"
#include <catch2/catch_test_macros.hpp>
#include <chrono>
#include <string>

namespace {

using namespace ores::http::routes::iam;
using ores::http::client::net::failure;
using ores::http::client::net::failure_kind;
using ores::http::client::net::request_limits;
using ores::http::client::net::response;
using namespace std::chrono_literals;

/*
 * The names in this file are prefixed because the component's test files share
 * one translation unit.
 */
const std::string registry_client_id = "https://client.example/metadata.json";

const std::string registry_document =
    R"({"client_id":"https://client.example/metadata.json","client_name":"Example",)"
    R"("redirect_uris":["http://127.0.0.1:3000/callback"]})";

/// A transport that answers one stored response and counts the reads.
class registry_transport final : public ores::http::client::net::transport {
public:
    std::expected<response, failure> get(std::string_view url,
                                         const request_limits& limits) override {
        ++reads;
        asked = std::string(url);
        asked_limits = limits;
        return answer;
    }

    int reads = 0;
    std::string asked;
    request_limits asked_limits;
    std::expected<response, failure> answer = response{200, "application/json", registry_document};
};

/// A registry on a clock the test moves.
struct registry_fixture final {
    registry_transport transport;
    std::chrono::steady_clock::time_point now{};
    oauth_client_registry registry{transport, oauth_client_registry_options{.now = [this] {
                                       return now;
                                   }}};
};

}

TEST_CASE("a_client_is_read_from_its_own_address_within_tight_bounds", "[oauth][client]") {
    registry_fixture f;

    const auto found = f.registry.find(registry_client_id);

    REQUIRE(found.has_value());
    CHECK(found->name == "Example");
    CHECK(f.transport.asked == registry_client_id);
    CHECK(f.transport.asked_limits.public_hosts_only);
    CHECK(f.transport.asked_limits.max_body_bytes == 5 * 1024);
}

TEST_CASE("a_client_identifier_that_is_no_document_address_is_never_read", "[oauth][client]") {
    registry_fixture f;

    CHECK_FALSE(f.registry.find("http://client.example/metadata.json").has_value());
    CHECK_FALSE(f.registry.find("client-1").has_value());
    CHECK(f.transport.reads == 0);
}

TEST_CASE("a_document_is_kept_for_as_long_as_its_answer_allows", "[oauth][client]") {
    registry_fixture f;
    f.transport.answer->headers["cache-control"] = "public, max-age=60";

    REQUIRE(f.registry.find(registry_client_id).has_value());
    f.now += 59s;
    REQUIRE(f.registry.find(registry_client_id).has_value());
    CHECK(f.transport.reads == 1);

    f.now += 2s;
    REQUIRE(f.registry.find(registry_client_id).has_value());
    CHECK(f.transport.reads == 2);
}

TEST_CASE("a_document_that_forbids_keeping_is_read_each_time", "[oauth][client]") {
    registry_fixture f;
    f.transport.answer->headers["cache-control"] = "no-store";

    REQUIRE(f.registry.find(registry_client_id).has_value());
    REQUIRE(f.registry.find(registry_client_id).has_value());
    CHECK(f.transport.reads == 2);
}

TEST_CASE("a_failed_read_and_a_refused_document_are_not_kept", "[oauth][client]") {
    registry_fixture f;

    f.transport.answer = std::unexpected(failure{failure_kind::network, "unreachable"});
    CHECK_FALSE(f.registry.find(registry_client_id).has_value());

    f.transport.answer = response{404, "application/json", registry_document};
    CHECK_FALSE(f.registry.find(registry_client_id).has_value());

    f.transport.answer = response{200, "text/html", registry_document};
    CHECK_FALSE(f.registry.find(registry_client_id).has_value());

    f.transport.answer = response{200, "application/json", R"({"client_id":"https://other/x"})"};
    CHECK_FALSE(f.registry.find(registry_client_id).has_value());

    f.transport.answer = response{200, "application/json", registry_document};
    CHECK(f.registry.find(registry_client_id).has_value());
    CHECK(f.transport.reads == 5);
}

TEST_CASE("a_lifetime_is_read_from_the_cache_rule", "[oauth][client]") {
    CHECK(oauth_client_lifetime("", 600s) == 600s);
    CHECK(oauth_client_lifetime("public", 600s) == 600s);
    CHECK(oauth_client_lifetime("max-age=120", 600s) == 120s);
    CHECK(oauth_client_lifetime("Public, Max-Age=30", 600s) == 30s);
    CHECK(oauth_client_lifetime("no-store", 600s) == 0s);
    CHECK(oauth_client_lifetime("no-cache, max-age=120", 600s) == 0s);
    CHECK(oauth_client_lifetime("max-age=soon", 600s) == 600s);
    CHECK(oauth_client_lifetime("max-age=0", 600s) == 0s);
    CHECK(oauth_client_lifetime("private, must-revalidate, max-age=45", 600s) == 45s);
    CHECK(oauth_client_lifetime("s-maxage=5, x-max-age=7, not-no-store", 600s) == 600s);
    CHECK(oauth_client_lifetime("max-age=99999999999999999999999", 600s) > 24h);
}

TEST_CASE("a_document_is_read_only_when_it_is_served_as_json", "[oauth][client]") {
    registry_fixture f;

    f.transport.answer = response{200, "application/x-not-json", registry_document};
    CHECK_FALSE(f.registry.find(registry_client_id).has_value());

    f.transport.answer = response{200, "Application/JSON; charset=utf-8", registry_document};
    CHECK(f.registry.find(registry_client_id).has_value());

    f.transport.answer = response{200, "application/cimd+json", registry_document};
    f.transport.answer->headers["cache-control"] = "no-store";
    CHECK(f.registry.find(registry_client_id).has_value());
}

TEST_CASE("the_registry_keeps_no_more_documents_than_its_bound", "[oauth][client]") {
    registry_transport transport;
    std::chrono::steady_clock::time_point now{};
    oauth_client_registry registry{transport,
                                   oauth_client_registry_options{.most_kept = 2, .now = [&] {
                                                                     return now;
                                                                 }}};
    const auto read = [&](const std::string& name) {
        const auto id = "https://client.example/" + name;
        transport.answer = response{200,
                                    "application/json",
                                    R"({"client_id":")" + id +
                                        R"(","client_name":"Example",)"
                                        R"("redirect_uris":["http://127.0.0.1/cb"]})"};
        REQUIRE(registry.find(id).has_value());
    };

    read("first");
    now += 1s;
    read("second");
    now += 1s;
    read("third");
    CHECK(transport.reads == 3);

    read("second");
    read("third");
    CHECK(transport.reads == 3);

    read("first");
    CHECK(transport.reads == 4);
}
