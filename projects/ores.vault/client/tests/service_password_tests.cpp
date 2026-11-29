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
#include "ores.nats/config/nats_options.hpp"
#include "ores.security/crypto/key_file.hpp"
#include "ores.testing/scoped_environment_override.hpp"
#include "ores.vault.client/client/service_password.hpp"
#include <catch2/catch_test_macros.hpp>
#include <catch2/matchers/catch_matchers_string.hpp>
#include <stdexcept>
#include <string>

using namespace ores::vault::client;
using Catch::Matchers::ContainsSubstring;

namespace {

// The two variables as names the fixture can set. The suites of this component
// share one translation unit, so these are spelled apart from the constants the
// other suite holds.
std::string named_consumer() {
    return std::string(consumer_variable);
}

std::string named_secret() {
    return std::string(secret_variable);
}

}

TEST_CASE("a_named_process_learns_both_halves_of_its_credential", "[client]") {
    const ores::testing::scoped_environment_override environment(
        {{named_consumer(), "iam_service@system.ores"},
         {named_secret(), "db.iam_service.password"}});

    const auto placed = placed_credential_from_environment();

    REQUIRE(placed.has_value());
    CHECK(placed->consumer == "iam_service@system.ores");
    CHECK(placed->secret == "db.iam_service.password");
}

TEST_CASE("a_process_named_nothing_resolves_nothing", "[client]") {
    const ores::testing::scoped_environment_override environment(
        {}, {named_consumer(), named_secret()});

    CHECK_FALSE(placed_credential_from_environment().has_value());
}

TEST_CASE("a_unit_that_holds_no_database_still_learns_the_consumer_it_runs_as", "[client]") {
    const ores::testing::scoped_environment_override environment(
        {{named_consumer(), "marketdata_official"}}, {named_secret()});

    // A publisher's key is sealed to the account this unit acts for, and asking
    // for it is the same exchange its password would be, so the name alone is
    // what such a unit states.
    CHECK(consumer_from_environment() == std::optional<std::string>("marketdata_official"));
    REQUIRE_THROWS_WITH(placed_credential_from_environment(),
                        ContainsSubstring("ORES_VAULT_PASSWORD_SECRET"));
}

TEST_CASE("a_unit_named_no_consumer_asks_the_vault_for_nothing", "[client]") {
    const ores::testing::scoped_environment_override environment(
        {}, {named_consumer(), named_secret()});

    CHECK_FALSE(consumer_from_environment().has_value());
}

TEST_CASE("a_secret_is_unresolved_where_the_platform_placed_no_key", "[client]") {
    const ores::testing::scoped_environment_override environment(
        {}, {std::string(ores::security::crypto::key_file::directory_variable)});
    const ores::nats::config::nats_options nats;

    // A checkout and a test run place no key, so the call answers nothing rather
    // than waiting on a vault that was never asked.
    CHECK_FALSE(
        resolve_placed_secret(nats, "marketdata_official", "publishers/fred_api_key").has_value());
}

TEST_CASE("half_a_named_unit_is_refused_naming_the_missing_half", "[client]") {
    {
        const ores::testing::scoped_environment_override environment(
            {{named_consumer(), "iam_service@system.ores"}}, {named_secret()});

        REQUIRE_THROWS_WITH(placed_credential_from_environment(),
                            ContainsSubstring("ORES_VAULT_PASSWORD_SECRET"));
    }

    {
        const ores::testing::scoped_environment_override environment(
            {{named_secret(), "db.iam_service.password"}}, {named_consumer()});

        REQUIRE_THROWS_WITH(placed_credential_from_environment(),
                            ContainsSubstring("ORES_VAULT_CONSUMER"));
    }
}
