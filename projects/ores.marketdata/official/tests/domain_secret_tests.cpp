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
#include "ores.marketdata.official/domain/secret.hpp"
#include <catch2/catch_test_macros.hpp>
#include <catch2/matchers/catch_matchers_string.hpp>
#include <expected>
#include <optional>
#include <string>
#include <string_view>

namespace {

using namespace ores::marketdata::official::domain;
using Catch::Matchers::ContainsSubstring;

/// An environment that holds one variable and knows no others.
environment_lookup environment_of(std::string name, std::string value) {
    return [name = std::move(name), value = std::move(value)](const char* asked) {
        if (asked != nullptr && name == asked)
            return std::optional<std::string>(value);
        return std::optional<std::string>{};
    };
}

}

TEST_CASE("a_variable_ref_reads_the_environment_of_the_process", "[domain][secret]") {
    const auto value = resolve_secret("env:ORES_MARKETDATA_BANXICO_API_KEY",
                                      environment_of("ORES_MARKETDATA_BANXICO_API_KEY", "token"));

    REQUIRE(value.has_value());
    CHECK(*value == "token");
}

TEST_CASE("a_vault_ref_asks_the_vault_for_the_secret_it_names", "[domain][secret]") {
    std::string asked;
    const vault_lookup vault =
        [&asked](std::string_view name) -> std::expected<std::string, std::string> {
        asked = std::string(name);
        return "sealed-key";
    };

    const auto value =
        resolve_secret("vault:publishers/banxico_api_key", environment_of("", ""), vault);

    REQUIRE(value.has_value());
    CHECK(*value == "sealed-key");
    CHECK(asked == "publishers/banxico_api_key");
}

TEST_CASE("a_vault_ref_is_refused_by_a_process_that_holds_no_consumer_key", "[domain][secret]") {
    // A checkout places no key pair, so the ref names the vault and this
    // process cannot ask. Reading an environment variable of the same name
    // instead would hand over a value nobody sealed.
    const auto value = resolve_secret("vault:publishers/banxico_api_key",
                                      environment_of("ORES_MARKETDATA_BANXICO_API_KEY", "loose"));

    REQUIRE_FALSE(value.has_value());
    CHECK_THAT(value.error(), ContainsSubstring("holds no consumer key"));
    CHECK_THAT(value.error(), ContainsSubstring("vault:publishers/banxico_api_key"));
}

TEST_CASE("a_vault_ref_that_the_vault_refuses_names_the_ref_and_no_value", "[domain][secret]") {
    const vault_lookup vault = [](std::string_view) -> std::expected<std::string, std::string> {
        return std::unexpected("This secret belongs to another consumer");
    };

    const auto value =
        resolve_secret("vault:publishers/bcch_password", environment_of("", ""), vault);

    REQUIRE_FALSE(value.has_value());
    CHECK_THAT(value.error(), ContainsSubstring("vault:publishers/bcch_password"));
    CHECK_THAT(value.error(), ContainsSubstring("belongs to another consumer"));
}

TEST_CASE("a_ref_of_no_known_form_names_both_forms_it_accepts", "[domain][secret]") {
    const auto value = resolve_secret("banxico-key", environment_of("", ""));

    REQUIRE_FALSE(value.has_value());
    CHECK_THAT(value.error(), ContainsSubstring("env:NAME or vault:NAME"));
}

TEST_CASE("a_ref_of_a_form_with_no_name_says_which_form_it_missed", "[domain][secret]") {
    {
        const auto value = resolve_secret("env:", environment_of("", ""));
        REQUIRE_FALSE(value.has_value());
        CHECK_THAT(value.error(), ContainsSubstring("env:NAME"));
    }

    {
        const auto value = resolve_secret("vault:", environment_of("", ""));
        REQUIRE_FALSE(value.has_value());
        CHECK_THAT(value.error(), ContainsSubstring("vault:NAME"));
    }
}
