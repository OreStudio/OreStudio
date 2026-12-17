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
#include "ores.marketdata.service/app/published_surface_reader.hpp"
#include "published_surface_fixture.hpp"
#include <boost/uuid/random_generator.hpp>
#include <boost/uuid/uuid_io.hpp>
#include <catch2/catch_test_macros.hpp>

using ores::marketdata::service::tests::surface_fixture;

namespace {

constexpr const char* published_surface_tags = "[published_surface]";

/**
 * @brief A list read of one fixture's party.
 *
 * The party is stated because a suite shares one tenant: a read across the
 * tenant would answer every surface the run's other cases published.
 */
ores::marketdata::messaging::list_published_fx_vol_surfaces_request
a_list_request(const surface_fixture& f) {
    ores::marketdata::messaging::list_published_fx_vol_surfaces_request request;
    request.party_id = f.party_id();
    request.limit = 50;
    return request;
}

}

TEST_CASE("the_list_answers_a_partys_published_surfaces_with_what_a_row_needs",
          published_surface_tags) {
    surface_fixture f(std::chrono::system_clock::now() - std::chrono::minutes{1});
    const auto request = a_list_request(f);

    const auto answer =
        ores::marketdata::service::app::list_published_fx_vol_surfaces(*f.party, request);

    REQUIRE(answer.success);
    REQUIRE(answer.total == 1);
    const auto& row = answer.surfaces.front();
    // The blueprint is the surface's name, so the row states it rather than an id.
    CHECK(row.blueprint_id == f.blueprint_id());
    CHECK(row.blueprint_name == "EURUSD_SSVI_FIXTURE");
    CHECK(row.base_currency_code == "EUR");
    CHECK(row.quote_currency_code == "USD");
    CHECK(row.state_code == "published");
    CHECK_FALSE(row.published_by.empty());
    // The store keeps the instant to the precision it was written with, so the
    // row states a publish instant and not the epoch.
    CHECK(row.published_at != std::chrono::system_clock::time_point{});
    // The fixture's publish states no act, so the row says so rather than lying.
    CHECK(row.publication_id.empty());
}

TEST_CASE("a_search_matches_the_blueprints_name_and_nothing_else", published_surface_tags) {
    surface_fixture f(std::chrono::system_clock::now() - std::chrono::minutes{1});
    auto request = a_list_request(f);

    request.search = "eurusd";
    CHECK(ores::marketdata::service::app::list_published_fx_vol_surfaces(*f.party, request).total ==
          1);

    request.search = "no such surface";
    CHECK(ores::marketdata::service::app::list_published_fx_vol_surfaces(*f.party, request).total ==
          0);
}

TEST_CASE("an_act_answers_the_surfaces_it_moved_and_no_other", published_surface_tags) {
    surface_fixture f(std::chrono::system_clock::now() - std::chrono::minutes{1});
    auto request = a_list_request(f);

    request.publication_id = boost::uuids::to_string(boost::uuids::random_generator{}());
    CHECK(ores::marketdata::service::app::list_published_fx_vol_surfaces(*f.party, request).total ==
          0);

    // The set with no act is the one in use, so it is drawn when no act is named.
    request.publication_id.clear();
    const auto answer =
        ores::marketdata::service::app::list_published_fx_vol_surfaces(*f.party, request);
    REQUIRE(answer.total == 1);
    CHECK(answer.surfaces.front().state_code == "published");
}

TEST_CASE("a_read_that_names_sets_answers_those_sets_and_no_other", published_surface_tags) {
    surface_fixture f(std::chrono::system_clock::now() - std::chrono::minutes{1});
    auto request = a_list_request(f);
    const auto every =
        ores::marketdata::service::app::list_published_fx_vol_surfaces(*f.party, request);
    REQUIRE(every.total == 1);

    request.publish_id_one_of = {every.surfaces.front().publish_id};
    CHECK(ores::marketdata::service::app::list_published_fx_vol_surfaces(*f.party, request).total ==
          1);

    request.publish_id_one_of = {boost::uuids::to_string(boost::uuids::random_generator{}())};
    CHECK(ores::marketdata::service::app::list_published_fx_vol_surfaces(*f.party, request).total ==
          0);
}

TEST_CASE("a_page_past_the_end_states_no_row_and_the_size_of_the_set", published_surface_tags) {
    surface_fixture f(std::chrono::system_clock::now() - std::chrono::minutes{1});
    auto request = a_list_request(f);

    request.offset = 10;
    const auto answer =
        ores::marketdata::service::app::list_published_fx_vol_surfaces(*f.party, request);

    CHECK(answer.success);
    CHECK(answer.surfaces.empty());
    CHECK(answer.total == 1);
}
