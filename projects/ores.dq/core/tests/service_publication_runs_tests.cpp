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
 * The publication runs verb, driven through the service.
 *
 * The log has no run table: a run is the rows that share an instance. Three facts
 * pin the read that groups them: two rows under one instance are one run, the run
 * states the sum of what its rows wrote, and the runs are answered newest first
 * with a count of how many the log holds.
 */
#include "ores.database/query_builder/execute.hpp"
#include "ores.dq.core/service/publish_service.hpp"
#include "ores.testing/scoped_database_helper.hpp"
#include <boost/uuid/random_generator.hpp>
#include <boost/uuid/uuid_io.hpp>
#include <catch2/catch_test_macros.hpp>
#include <string>

namespace {

ores::logging::logger_t& publication_runs_lg() {
    static auto instance = ores::logging::make_logger("ores.dq.tests.publication_runs");
    return instance;
}

/** The id of a dataset the store holds, which a recorded run needs. */
std::string dataset_id_of(const ores::database::context& ctx, const std::string& code) {
    const auto rows = ores::database::query_builder::execute_parameterized_multi_column_query(
        ctx,
        "SELECT id::text FROM ores_dq_datasets_tbl WHERE code = $1 "
        "AND valid_to = ores_utility_infinity_timestamp_fn()",
        {code},
        publication_runs_lg(),
        "Reading a dataset id");
    REQUIRE_FALSE(rows.empty());
    return *rows.front().front();
}

/** Records one run of one dataset, as the step that publishes it would. */
void record(const ores::database::context& ctx,
            const std::string& dataset_id,
            const std::string& instance_id,
            int inserted,
            int updated) {
    ores::database::query_builder::execute_parameterized_multi_column_query(
        ctx,
        "SELECT ores_dq_record_publication_fn($1::uuid, $2::uuid, 'upsert', $3, $4, 0, 0, "
        "'published', '[]'::jsonb)",
        {dataset_id, instance_id, std::to_string(inserted), std::to_string(updated)},
        publication_runs_lg(),
        "Recording a publication");
}

}

TEST_CASE("a run is the rows that share an instance, with what they wrote summed",
          "[service][publication-runs]") {
    ores::testing::scoped_database_helper db;
    auto ctx = db.context();
    ores::dq::service::publish_service svc(ctx);

    const auto first = boost::uuids::to_string(boost::uuids::random_generator{}());
    const auto second = boost::uuids::to_string(boost::uuids::random_generator{}());

    // Two datasets published by one run, and one by the run after it.
    record(ctx, dataset_id_of(ctx, "iso.countries"), first, 3, 1);
    record(ctx, dataset_id_of(ctx, "iso.currencies"), first, 5, 0);
    record(ctx, dataset_id_of(ctx, "iso.countries"), second, 7, 2);

    const auto resp = svc.list_publication_runs(50, 0);
    REQUIRE(resp.success);
    CHECK(resp.error_message.empty());
    REQUIRE(resp.total >= 2);

    const auto find = [&](const std::string& instance) {
        for (const auto& run : resp.runs) {
            if (run.instance_id == instance)
                return run;
        }
        return ores::dq::messaging::publication_run{};
    };

    // The first run states two datasets and the sum of their counts, so the read
    // groups the rows rather than answering the latest row of each.
    const auto grouped = find(first);
    CHECK(grouped.dataset_count == 2);
    CHECK(grouped.records_inserted == 8);
    CHECK(grouped.records_updated == 1);
    CHECK(grouped.failed_count == 0);
    CHECK(grouped.mode == "upsert");
    CHECK_FALSE(grouped.published_at.empty());

    const auto later = find(second);
    CHECK(later.dataset_count == 1);
    CHECK(later.records_inserted == 7);
    CHECK(later.records_updated == 2);

    // Newest first, which is the order a history is read in.
    REQUIRE(resp.runs.size() >= 2);
    CHECK(resp.runs.front().instance_id == second);
}

TEST_CASE("a page of runs states the whole history's count and not the page's",
          "[service][publication-runs]") {
    ores::testing::scoped_database_helper db;
    auto ctx = db.context();
    ores::dq::service::publish_service svc(ctx);

    // Counted from where the log already stands: the test tenant is shared, so a
    // page is compared with what the history held before this test wrote to it.
    const auto before = svc.list_publication_runs(1, 0).total;

    const auto first = boost::uuids::to_string(boost::uuids::random_generator{}());
    const auto second = boost::uuids::to_string(boost::uuids::random_generator{}());
    record(ctx, dataset_id_of(ctx, "iso.countries"), first, 1, 0);
    record(ctx, dataset_id_of(ctx, "iso.currencies"), second, 2, 0);

    const auto page = svc.list_publication_runs(1, 0);
    REQUIRE(page.success);
    CHECK(page.runs.size() == 1);
    // The count is of runs, so one page of one run does not claim a history of one.
    CHECK(page.total == before + 2);
    CHECK(page.runs.front().instance_id == second);
}
