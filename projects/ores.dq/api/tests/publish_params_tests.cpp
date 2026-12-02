/** -*- mode: c++-ts-mode; tab-width: 4; indent-tabs-mode: nil -*-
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
 * The parameters a bundle publication carries.
 *
 * A publish step whose target publishes for a party is refused when it carries no
 * party, and the party is a fact about the session rather than about the request.
 * Three facts pin the merge: a stated field survives, the party fills a gap, and a
 * request the codec cannot read does not lose the party.
 */
#include "ores.dq.api/messaging/publish_params.hpp"
#include <catch2/catch_test_macros.hpp>
#include <optional>
#include <string>

using ores::dq::messaging::build_params_json;
using ores::dq::messaging::publish_bundle_params;

namespace {

publish_bundle_params parse(const std::string& json) {
    const auto parsed = ores::utility::codec::json::read_expected<publish_bundle_params>(json);
    REQUIRE(parsed);
    return *parsed;
}

}

TEST_CASE("a stated parameter survives the merge, and the party fills the gap",
          "[params][publish]") {
    const auto merged =
        build_params_json(R"({"opted_in_datasets":["a.b","c.d"]})", std::string("party-1"));

    const auto params = parse(merged);
    REQUIRE(params.opted_in_datasets.size() == 2);
    CHECK(params.opted_in_datasets.front() == "a.b");
    REQUIRE(params.party_id);
    CHECK(*params.party_id == "party-1");
}

TEST_CASE("a party the caller stated is not overwritten", "[params][publish]") {
    const auto merged =
        build_params_json(R"({"opted_in_datasets":[],"party_id":"party-of-the-caller"})",
                          std::string("party-of-the-session"));

    const auto params = parse(merged);
    REQUIRE(params.party_id);
    CHECK(*params.party_id == "party-of-the-caller");
}

TEST_CASE("a request the codec cannot read still carries the party", "[params][publish]") {
    const auto merged =
        build_params_json(R"json({"opted_in_datasets":)json", std::string("party-1"));

    const auto params = parse(merged);
    CHECK(params.opted_in_datasets.empty());
    REQUIRE(params.party_id);
    CHECK(*params.party_id == "party-1");
}

TEST_CASE("a session with no party adds none", "[params][publish]") {
    const auto merged = build_params_json("", std::nullopt);

    const auto params = parse(merged);
    CHECK_FALSE(params.party_id);
    CHECK(params.opted_in_datasets.empty());
}
