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
 * FOR A PARTICULAR PURPOSE. See the GNU General Public License for more details.
 *
 * You should have received a copy of the GNU General Public License along with
 * this program; if not, write to the Free Software Foundation, Inc., 51
 * Franklin Street, Fifth Floor, Boston, MA 02110-1301, USA.
 *
 */
#include "ores.logging/logger.hpp"
#include "ores.marketdata.core/repository/feed_repository.hpp"
#include "ores.marketdata.service/app/synthetic_feed.hpp"
#include "ores.testing/scoped_database_helper.hpp"
#include "ores.utility/uuid/tenant_id.hpp"
#include <algorithm>
#include <stdexcept>
#include <catch2/catch_test_macros.hpp>
#include <string>

/**
 * @file app_synthetic_feed_tests.cpp
 * @brief The catalogue row a synthetic source publishes under.
 *
 * The synthetic service publishes its ticks under a source name the catalogue
 * has never held, and the ingest drops a tick whose source it cannot name. The
 * registration is what stops the drop, so these cases read the row it writes
 * back: its provider is one the catalogue accepts, its name is the source the
 * tick states, and a second registration of the same source writes nothing.
 */

namespace {

using ores::marketdata::repository::feed_repository;
using ores::marketdata::service::app::feed_for_synthetic_source;
using ores::marketdata::service::app::synthetic_feed_provider;
using ores::testing::scoped_database_helper;

[[nodiscard]] auto& synthetic_feed_test_lg() {
    static auto instance = ores::logging::make_logger("ores.marketdata.service.tests.synthetic_feed");
    return instance;
}

}

TEST_CASE("a_synthetic_source_becomes_a_catalogue_feed_the_ingest_can_name",
          "[synthetic_feed]") {
    scoped_database_helper h;
    const std::string source = "synthetic.latent.fx.fx_vol_surface.nzdusd.proof";

    const auto id = feed_for_synthetic_source(h.context(), source);

    const auto feeds = feed_repository{}.read_latest(h.context());
    const auto found =
        std::ranges::find_if(feeds, [&id](const auto& feed) { return feed.id == id; });
    REQUIRE(found != feeds.end());
    CHECK(found->name == source);
    // The catalogue validates a provider against the list it holds, so the row
    // states the installation's own provider and not a made-up one.
    CHECK(found->publisher_code == std::string(synthetic_feed_provider));
    CHECK(found->service == "real_time");
}

TEST_CASE("a_second_party_on_the_same_source_costs_a_read_and_no_write",
          "[synthetic_feed]") {
    scoped_database_helper h;
    const std::string source = "synthetic.latent.fx.fx_vol_surface.eurusd.proof";

    const auto first = feed_for_synthetic_source(h.context(), source);
    const auto second = feed_for_synthetic_source(h.context(), source);

    CHECK(first == second);
    const auto feeds = feed_repository{}.read_latest(h.context());
    const auto count =
        std::ranges::count_if(feeds, [&source](const auto& feed) { return feed.name == source; });
    CHECK(count == 1);
}

TEST_CASE("a_source_with_no_name_is_refused", "[synthetic_feed]") {
    scoped_database_helper h;

    CHECK_THROWS_AS(feed_for_synthetic_source(h.context(), ""), std::invalid_argument);
}
