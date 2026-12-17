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
#include "ores.marketdata.core/messaging/party_forward_blueprints.hpp"
#include "ores.testing/uuid_of.hpp"
#include "party_blueprint_fixture.hpp"
#include <catch2/catch_test_macros.hpp>
#include <string>
#include <vector>

namespace {

using ores::marketdata::messaging::plan_party_forwards;
using ores::marketdata::tests::system_party;
using ores::refdata::domain::fx_forward_blueprint;
using ores::testing::uuid_of;

const auto forward_acme_uk = uuid_of("00000000-0000-4000-8000-0000000000a3");

fx_forward_blueprint forward_blueprint(const std::string& id,
                                       const boost::uuids::uuid& party,
                                       const std::string& base,
                                       const std::string& quote) {
    fx_forward_blueprint blueprint;
    blueprint.version = 2;
    blueprint.id = uuid_of(id);
    blueprint.party_id = party;
    blueprint.base_currency_code = base;
    blueprint.quote_currency_code = quote;
    blueprint.name = base + quote + "_CIP";
    blueprint.method = "covered_interest_parity";
    return blueprint;
}

std::vector<fx_forward_blueprint> system_forwards() {
    return {forward_blueprint("00000000-0000-4000-8000-0000000000f1", system_party, "EUR", "USD"),
            forward_blueprint("00000000-0000-4000-8000-0000000000f2", system_party, "USD", "CLP")};
}

}

TEST_CASE("a party is given its own copy of each forward blueprint of the system",
          "[party_forwards]") {
    const auto plan = plan_party_forwards(system_forwards(), forward_acme_uk, {});

    REQUIRE(plan.blueprints_to_write.size() == 2);
    for (const auto& copy : plan.blueprints_to_write) {
        CHECK(copy.party_id == forward_acme_uk);
        CHECK(copy.version == 0);
        CHECK(copy.method == "covered_interest_parity");
    }
    CHECK(plan.blueprints_to_write.front().id != system_forwards().front().id);
    CHECK(plan.pairs == std::vector<std::string>{"EUR/USD", "USD/CLP"});
}

TEST_CASE("a second plan writes no forward blueprint twice", "[party_forwards]") {
    const auto first = plan_party_forwards(system_forwards(), forward_acme_uk, {});

    const auto second =
        plan_party_forwards(system_forwards(), forward_acme_uk, first.blueprints_to_write);

    CHECK(second.blueprints_to_write.empty());
    CHECK(second.pairs == first.pairs);
}

TEST_CASE("a party keeps the forward blueprint it made for a pair", "[party_forwards]") {
    const auto own =
        forward_blueprint("00000000-0000-4000-8000-0000000000f9", forward_acme_uk, "EUR", "USD");

    const auto plan = plan_party_forwards(system_forwards(), forward_acme_uk, {own});

    REQUIRE(plan.blueprints_to_write.size() == 1);
    CHECK(plan.blueprints_to_write.front().base_currency_code == "USD");
    CHECK(plan.blueprints_to_write.front().quote_currency_code == "CLP");
    CHECK(plan.pairs == std::vector<std::string>{"EUR/USD", "USD/CLP"});
}

TEST_CASE("a party holds the pairs of its own blueprints and no pair of another party",
          "[party_forwards]") {
    const auto own =
        forward_blueprint("00000000-0000-4000-8000-0000000000f8", forward_acme_uk, "GBP", "USD");
    const auto other =
        forward_blueprint("00000000-0000-4000-8000-0000000000f7", system_party, "USD", "JPY");

    const auto plan = plan_party_forwards({}, forward_acme_uk, {own, other});

    CHECK(plan.blueprints_to_write.empty());
    CHECK(plan.pairs == std::vector<std::string>{"GBP/USD"});
}
