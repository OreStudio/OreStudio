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
#include "ores.http/routes/iam/browser_session.hpp"
#include "ores.http/routes/iam/pending_sign_in.hpp"
#include "ores.logging/logger.hpp"
#include "test_suite.hpp"
#include <catch2/catch_test_macros.hpp>

namespace {

using namespace ores::http::routes::iam;
using namespace ores::logging;

pending_sign_in a_flow(std::string provider_code) {
    return pending_sign_in{.provider_code = std::move(provider_code),
                           .nonce = "a-nonce",
                           .code_verifier = "a-verifier",
                           .redirect_uri = "http://localhost:20401/api/auth/test/callback"};
}

}

TEST_CASE("a_sign_in_in_flight_is_taken_once", "[pending_sign_in]") {
    auto lg(make_logger(test_suite));
    ORES_LOG_SEV(lg, info) << "Testing that the callback that names a state spends it";

    pending_sign_ins flows;
    flows.put("state-1", a_flow("test"));

    REQUIRE(flows.size() == 1);

    const auto taken = flows.take("state-1");

    REQUIRE(taken.has_value());
    REQUIRE(taken->provider_code == "test");
    REQUIRE(taken->nonce == "a-nonce");
    REQUIRE(taken->code_verifier == "a-verifier");
    // A replay of the same state finds nothing, which is the point of spending it.
    REQUIRE_FALSE(flows.take("state-1").has_value());
}

TEST_CASE("a_sign_in_and_a_link_are_held_apart_by_their_intent", "[pending_sign_in]") {
    auto lg(make_logger(test_suite));
    ORES_LOG_SEV(lg, info) << "Testing that the callback can tell what the browser left to do";

    pending_sign_ins flows;
    flows.put("state-1", a_flow("test"));
    flows.put("state-2",
              pending_sign_in{.intent = pending_intent::link,
                              .provider_code = "test",
                              .account_id = "an-account",
                              .nonce = "a-nonce",
                              .code_verifier = "a-verifier",
                              .redirect_uri = "http://localhost:20401/api/auth/test/callback"});

    const auto sign_in = flows.take("state-1");
    const auto link = flows.take("state-2");

    // A flow that names no intent is a sign-in, and a sign-in names no account.
    REQUIRE(sign_in.has_value());
    REQUIRE(sign_in->intent == pending_intent::sign_in);
    REQUIRE(sign_in->account_id.empty());
    REQUIRE(link.has_value());
    REQUIRE(link->intent == pending_intent::link);
    REQUIRE(link->account_id == "an-account");
}

TEST_CASE("an_unknown_state_names_no_sign_in", "[pending_sign_in]") {
    auto lg(make_logger(test_suite));
    ORES_LOG_SEV(lg, info) << "Testing that a state this process never issued is refused";

    pending_sign_ins flows;

    REQUIRE_FALSE(flows.take("never-issued").has_value());
    REQUIRE(flows.size() == 0);
}

TEST_CASE("each_sign_in_in_flight_is_held_under_its_own_state", "[pending_sign_in]") {
    auto lg(make_logger(test_suite));
    ORES_LOG_SEV(lg, info) << "Testing that two browsers signing in at once do not share a flow";

    pending_sign_ins flows;
    flows.put("state-1", a_flow("test"));
    flows.put("state-2", a_flow("google"));

    REQUIRE(flows.size() == 2);

    const auto second = flows.take("state-2");

    REQUIRE(second.has_value());
    REQUIRE(second->provider_code == "google");
    REQUIRE(flows.size() == 1);

    const auto first = flows.take("state-1");

    REQUIRE(first.has_value());
    REQUIRE(first->provider_code == "test");
}

TEST_CASE("a_provider_picture_is_read_only_from_an_https_address", "[pending_sign_in]") {
    auto lg(make_logger(test_suite));
    ORES_LOG_SEV(lg, info) << "Testing which stated picture addresses are read, and at what size";

    // Google states a 96 pixel thumbnail, which the upload rule refuses as too small.
    CHECK(provider_picture_address(
              "https://lh3.googleusercontent.com/a/abc=s96-c") ==
          "https://lh3.googleusercontent.com/a/abc=s256-c");
    // An address with no size suffix is read as stated.
    CHECK(provider_picture_address("https://provider.test/people/7.png") ==
          "https://provider.test/people/7.png");
    CHECK(provider_picture_address("https://provider.test/p?id=small-c") ==
          "https://provider.test/p?id=small-c");
    // A picture is never read in the clear, from a local file, or from nothing.
    CHECK(provider_picture_address("http://provider.test/people/7.png").empty());
    CHECK(provider_picture_address("file:///etc/passwd").empty());
    CHECK(provider_picture_address("").empty());
}
