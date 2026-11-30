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
#include "ores.logging/logger.hpp"
#include "ores.marketdata.api/domain/market_fixing.hpp"
#include "ores.marketdata.api/domain/market_fixing_json_io.hpp" // IWYU pragma: keep.
#include "ores.marketdata.api/generators/market_fixing_generator.hpp"
#include "ores.marketdata.api/generators/market_series_generator.hpp"
#include "ores.marketdata.api/messaging/market_fixing_protocol.hpp"
#include "ores.marketdata.core/repository/fixing_read_repository.hpp"
#include "ores.marketdata.core/repository/market_fixing_repository.hpp"
#include "ores.marketdata.core/repository/market_series_repository.hpp"
#include "ores.refdata.api/generators/party_generator.hpp"
#include "ores.refdata.core/repository/party_repository.hpp"
#include "ores.testing/database_helper.hpp"
#include "ores.testing/make_generation_context.hpp"
#include "ores.testing/scoped_database_helper.hpp"
#include "ores.utility/streaming/std_vector.hpp" // IWYU pragma: keep.
#include "test_suite.hpp"
#include <catch2/catch_test_macros.hpp>

using namespace ores::logging;
using namespace ores::marketdata::generators;

using ores::testing::database_helper;
using ores::marketdata::repository::market_series_repository;
using ores::marketdata::repository::market_fixing_repository;

TEST_CASE("insert_single_market_fixing", "[repository]") {
    auto lg(make_logger(test_suite));

    database_helper h;
    auto ctx = ores::testing::make_generation_context(h);

    market_series_repository series_repo;
    auto s = generate_synthetic_market_series(ctx);
    series_repo.write(h.context(), s);

    market_fixing_repository fixings_repo;
    auto f = generate_synthetic_market_fixing(ctx);
    f.series_id = s.id;
    ORES_LOG_SEV(lg, debug) << "Fixing: " << f;
    fixings_repo.insert(h.context(), f);

    const auto read = fixings_repo.read_latest_for_series(h.context(), s.id);
    REQUIRE(read.size() == 1);
    CHECK(read.front().id == f.id);
}

TEST_CASE("insert_multiple_market_fixings", "[repository]") {
    auto lg(make_logger(test_suite));

    database_helper h;
    auto ctx = ores::testing::make_generation_context(h);

    market_series_repository series_repo;
    auto s = generate_synthetic_market_series(ctx);
    series_repo.write(h.context(), s);

    market_fixing_repository fixings_repo;
    auto fixings = generate_synthetic_market_fixings(5, ctx);
    for (auto& f : fixings)
        f.series_id = s.id;
    ORES_LOG_SEV(lg, debug) << "Fixings: " << fixings;
    CHECK_NOTHROW(fixings_repo.insert(h.context(), fixings));
}

TEST_CASE("read_latest_market_fixings_by_series", "[repository]") {
    auto lg(make_logger(test_suite));

    database_helper h;
    auto ctx = ores::testing::make_generation_context(h);

    market_series_repository series_repo;
    auto s = generate_synthetic_market_series(ctx);
    series_repo.write(h.context(), s);

    market_fixing_repository fixings_repo;
    auto written = generate_synthetic_market_fixings(3, ctx);
    for (auto& f : written)
        f.series_id = s.id;
    fixings_repo.insert(h.context(), written);

    auto read = fixings_repo.read_latest_for_series(h.context(), s.id);
    ORES_LOG_SEV(lg, debug) << "Read fixings: " << read;

    CHECK(read.size() == written.size());
    for (const auto& r : read)
        CHECK(r.series_id == s.id);
}

TEST_CASE("the_coverage_counts_what_the_fixings_list_reads_whatever_party_holds_it",
          "[repository]") {
    // The public rates belong to the tenant, not to the reader. A publisher's
    // fixing is written under the party that states it, which is rarely the party
    // the reader acts for, so the coverage must scope itself the way the fixings
    // list does: the tenant's rows and the system tenant's beside them.
    auto lg(make_logger(test_suite));

    ores::testing::scoped_database_helper h;
    auto ctx = ores::testing::make_generation_context(h);

    const auto write_party = [&] {
        auto party = ores::refdata::generators::generate_synthetic_party(ctx);
        party.change_reason_code = "system.test";
        for (const auto& row :
             ores::refdata::repository::party_repository{}.read_latest(h.context()))
            if (row.tenant_id == h.tenant_id() && !row.parent_party_id) {
                party.parent_party_id = row.id;
                break;
            }
        ores::refdata::repository::party_repository{}.write(h.context(), party);
        return party.id;
    };
    const auto holder = write_party();
    const auto reader = write_party();

    market_series_repository series_repo;
    auto s = generate_synthetic_market_series(ctx);
    s.party_id = holder;
    series_repo.write(h.context(), s);

    market_fixing_repository fixings_repo;
    auto written = generate_synthetic_market_fixings(3, ctx);
    for (auto& f : written) {
        f.series_id = s.id;
        f.party_id = holder;
    }
    fixings_repo.insert(h.context(), written);

    // The reader acts for another party of the same tenant.
    h.set_party(reader);
    ores::marketdata::messaging::market_fixings_filter filter;
    filter.series_id_one_of = std::vector<boost::uuids::uuid>{s.id};
    const auto listed = fixings_repo.read_latest(h.context(), 0, 100, {}, filter, std::nullopt);
    REQUIRE(listed.size() == written.size());

    const auto coverage =
        ores::marketdata::repository::fixing_read_repository{}.coverage(h.context(), {s.id});
    REQUIRE(coverage.size() == 1);
    CHECK(coverage.front().series_id == s.id);
    CHECK(coverage.front().count == listed.size());
}
