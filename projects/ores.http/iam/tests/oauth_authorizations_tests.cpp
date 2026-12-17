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
#include "ores.http/routes/iam/oauth_authorizations.hpp"
#include <catch2/catch_test_macros.hpp>
#include <chrono>
#include <memory>
#include <string>

namespace {

using namespace ores::http::routes::iam;
using namespace std::chrono_literals;

/*
 * The names in this file are prefixed because the component's test files share
 * one translation unit.
 */
struct authorizations_clock final {
    std::chrono::steady_clock::time_point at{};
};

oauth_authorizations_options authorizations_options(std::shared_ptr<authorizations_clock> clock) {
    oauth_authorizations_options options;
    options.now = [clock] {
        return clock->at;
    };
    options.make_token = [next = 0]() mutable {
        return "token-" + std::to_string(++next);
    };
    return options;
}

oauth_asked authorizations_asked() {
    return oauth_asked{.request = {.client_id = "https://client.example/metadata.json",
                                   .redirect_uri = "https://client.example/callback",
                                   .state = "s",
                                   .code_challenge = "challenge",
                                   .resource = "https://ores.example/mcp"},
                       .client = {.id = "https://client.example/metadata.json", .name = "Example"}};
}

}

TEST_CASE("a_request_waits_to_be_read_until_it_is_decided", "[oauth][authorize]") {
    oauth_authorizations kept(authorizations_options(std::make_shared<authorizations_clock>()));

    const auto id = kept.ask(authorizations_asked());
    REQUIRE(id.has_value());

    const auto shown = kept.find(*id, "alice");
    REQUIRE(shown.has_value());
    CHECK(shown->client.name == "Example");
    CHECK(kept.find(*id, "alice").has_value());
    CHECK_FALSE(kept.find("another", "alice").has_value());
}

TEST_CASE("a_request_is_decided_once", "[oauth][authorize]") {
    oauth_authorizations kept(authorizations_options(std::make_shared<authorizations_clock>()));
    const auto id = kept.ask(authorizations_asked());
    REQUIRE(id.has_value());

    REQUIRE(kept.claim(*id, "alice").has_value());
    CHECK_FALSE(kept.claim(*id, "alice").has_value());

    kept.close(*id);
    CHECK_FALSE(kept.claim(*id, "alice").has_value());
    CHECK_FALSE(kept.find(*id, "alice").has_value());
}

TEST_CASE("a_request_belongs_to_the_first_person_who_reads_it", "[oauth][authorize]") {
    oauth_authorizations kept(authorizations_options(std::make_shared<authorizations_clock>()));
    const auto id = kept.ask(authorizations_asked());
    REQUIRE(id.has_value());

    CHECK_FALSE(kept.find(*id, "").has_value());
    REQUIRE(kept.find(*id, "alice").has_value());

    CHECK_FALSE(kept.find(*id, "bob").has_value());
    CHECK_FALSE(kept.claim(*id, "bob").has_value());
    CHECK(kept.claim(*id, "alice").has_value());
}

TEST_CASE("a_decision_that_could_not_be_made_leaves_the_request_to_decide", "[oauth][authorize]") {
    oauth_authorizations kept(authorizations_options(std::make_shared<authorizations_clock>()));
    const auto id = kept.ask(authorizations_asked());
    REQUIRE(id.has_value());

    REQUIRE(kept.claim(*id, "alice").has_value());
    kept.release(*id);

    CHECK(kept.claim(*id, "alice").has_value());
}

TEST_CASE("a_request_nobody_decided_in_time_is_gone", "[oauth][authorize]") {
    const auto clock = std::make_shared<authorizations_clock>();
    oauth_authorizations kept(authorizations_options(clock));
    const auto id = kept.ask(authorizations_asked());
    REQUIRE(id.has_value());

    clock->at += 10min;

    CHECK_FALSE(kept.find(*id, "alice").has_value());
    CHECK_FALSE(kept.claim(*id, "alice").has_value());
}

TEST_CASE("a_code_is_exchanged_once_and_only_in_time", "[oauth][authorize]") {
    const auto clock = std::make_shared<authorizations_clock>();
    oauth_authorizations kept(authorizations_options(clock));

    const auto code = kept.approve({.request = authorizations_asked().request, .key = "a-key"});
    REQUIRE(code.has_value());
    const auto redeemed = kept.redeem(*code);
    REQUIRE(redeemed.has_value());
    CHECK(redeemed->key == "a-key");
    CHECK(redeemed->request.code_challenge == "challenge");
    CHECK_FALSE(kept.redeem(*code).has_value());

    const auto late = kept.approve({.request = authorizations_asked().request, .key = "a-key"});
    REQUIRE(late.has_value());
    clock->at += 60s;
    CHECK_FALSE(kept.redeem(*late).has_value());
}

TEST_CASE("a_full_store_keeps_no_more_until_one_expires", "[oauth][authorize]") {
    const auto clock = std::make_shared<authorizations_clock>();
    auto options = authorizations_options(clock);
    options.most_kept = 2;
    oauth_authorizations kept(std::move(options));

    REQUIRE(kept.ask(authorizations_asked()).has_value());
    REQUIRE(kept.ask(authorizations_asked()).has_value());
    CHECK_FALSE(kept.ask(authorizations_asked()).has_value());

    clock->at += 10min;
    CHECK(kept.ask(authorizations_asked()).has_value());
}

TEST_CASE("a_store_with_no_random_source_keeps_nothing", "[oauth][authorize]") {
    auto options = authorizations_options(std::make_shared<authorizations_clock>());
    options.make_token = [] {
        return std::string{};
    };
    oauth_authorizations kept(std::move(options));

    CHECK_FALSE(kept.ask(authorizations_asked()).has_value());
    CHECK_FALSE(kept.approve({.request = authorizations_asked().request, .key = "k"}).has_value());
}
