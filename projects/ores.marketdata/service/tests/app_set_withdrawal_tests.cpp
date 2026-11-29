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
#include "published_surface_fixture.hpp"
#include "ores.marketdata.core/repository/fx_vol_surface_publish_repository.hpp"
#include "ores.marketdata.service/app/set_withdrawal.hpp"
#include <catch2/catch_test_macros.hpp>

using ores::marketdata::service::app::set_kind;
using ores::marketdata::service::app::withdraw_set;
using ores::marketdata::service::tests::surface_fixture;

namespace {

constexpr const char* set_withdrawal_tags = "[set_withdrawal]";

}

TEST_CASE("a_withdrawn_surface_states_the_account_the_reason_and_the_request",
          set_withdrawal_tags) {
    surface_fixture f(std::chrono::system_clock::now() - std::chrono::minutes{1});

    const auto answer = withdraw_set(*f.party,
                                     set_kind::surface,
                                     f.publish_id(),
                                     "common.stale_data",
                                     "The 3M smile was stale.",
                                     "");

    REQUIRE(answer.success);
    CHECK_FALSE(answer.withdrawn_by.empty());
    CHECK_FALSE(answer.withdrawn_at.empty());

    // The record keeps its publisher and states beside it that it left use.
    ores::marketdata::repository::fx_vol_surface_publish_repository repo;
    const auto stored = repo.read_latest(*f.party, f.publish_id());
    REQUIRE(stored.size() == 1);
    CHECK(stored.front().change_reason_code == "system.surface_withdrawn");
    CHECK(stored.front().change_commentary == "The 3M smile was stale.");
    CHECK(stored.front().modified_by == answer.withdrawn_by);
    CHECK(stored.front().published_by.empty() == false);
}

TEST_CASE("a_surface_already_withdrawn_is_refused_and_says_so", set_withdrawal_tags) {
    surface_fixture f(std::chrono::system_clock::now() - std::chrono::minutes{1});
    REQUIRE(withdraw_set(*f.party, set_kind::surface, f.publish_id(), "common.stale_data", "", "")
                .success);

    const auto again =
        withdraw_set(*f.party, set_kind::surface, f.publish_id(), "common.stale_data", "", "");

    CHECK_FALSE(again.success);
    CHECK(again.message.find("withdrawn") != std::string::npos);
}

TEST_CASE("a_withdrawal_that_names_no_reason_is_refused", set_withdrawal_tags) {
    surface_fixture f(std::chrono::system_clock::now() - std::chrono::minutes{1});

    const auto answer = withdraw_set(*f.party, set_kind::surface, f.publish_id(), "", "", "");

    CHECK_FALSE(answer.success);
    CHECK(answer.message.find("why") != std::string::npos);
}

TEST_CASE("a_set_that_does_not_exist_is_refused_in_words", set_withdrawal_tags) {
    surface_fixture f(std::chrono::system_clock::now() - std::chrono::minutes{1});

    const auto answer = withdraw_set(*f.party,
                                     set_kind::surface,
                                     "00000000-0000-4000-8000-000000000001",
                                     "common.stale_data",
                                     "",
                                     "");

    CHECK_FALSE(answer.success);
    CHECK(answer.message.find("No published surface") != std::string::npos);
}
