/* -*- mode: c++; tab-width: 4; indent-tabs-mode: nil; c-basic-offset: 4 -*-
 *
 * Copyright (C) 2025 Marco Craveiro <marco.craveiro@gmail.com>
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
#include "ores.database/query_builder/execute.hpp"
#include "ores.logging/logger.hpp"
#include "ores.telemetry.core/messaging/logs_protocol.hpp"
#include "ores.telemetry.core/messaging/nats_samples_protocol.hpp"
#include "ores.telemetry.database/repository/telemetry_repository.hpp"
#include "ores.testing/scoped_database_helper.hpp"
#include "test_suite.hpp"
#include <boost/uuid/random_generator.hpp>
#include <boost/uuid/uuid_io.hpp>
#include <algorithm>
#include <catch2/catch_test_macros.hpp>
#include <set>

namespace {

/**
 * @brief Creates a test telemetry log entry.
 */
ores::telemetry::messaging::telemetry_log_entry make_test_entry() {
    boost::uuids::random_generator gen;

    ores::telemetry::messaging::telemetry_log_entry entry;
    entry.id = gen();
    entry.timestamp = std::chrono::system_clock::now();
    entry.source = ores::telemetry::domain::telemetry_source::client;
    entry.source_name = "test-application";
    entry.session_id = gen();
    entry.account_id = gen();
    entry.level = "info";
    entry.component = "test.component";
    entry.message = "Test log message from integration test";
    entry.tag = "integration-test";
    entry.recorded_at = std::chrono::system_clock::now();

    return entry;
}

/**
 * @brief Builds a query that selects one tag over a one-hour window.
 */
ores::telemetry::messaging::telemetry_query
make_tag_query(const std::string& tag, const std::chrono::system_clock::time_point& reference) {
    ores::telemetry::messaging::telemetry_query q;
    q.start_time = reference - std::chrono::hours(1);
    q.end_time = reference + std::chrono::hours(1);
    q.tag = tag;
    q.limit = 100;
    return q;
}

}

using namespace ores::telemetry::domain;
using namespace ores::telemetry::messaging;
using namespace ores::telemetry::database::repository;
using ores::testing::scoped_database_helper;
using namespace ores::logging;

TEST_CASE("create_single_telemetry_entry", "[repository]") {
    auto lg(make_logger(test_suite));

    scoped_database_helper h;
    telemetry_repository repo;

    auto entry = make_test_entry();
    ORES_LOG_SEV(lg, debug) << "Entry ID: " << boost::uuids::to_string(entry.id);

    repo.create(h.context(), entry);

    const auto results =
        repo.query(h.context(), make_tag_query("integration-test", entry.timestamp));

    REQUIRE(results.size() == 1);
    CHECK(results[0].message == "Test log message from integration test");
    CHECK(results[0].component == "test.component");
    CHECK(results[0].source_name == "test-application");
    CHECK(results[0].source == telemetry_source::client);
    CHECK(results[0].level == "info");

    ORES_LOG_SEV(lg, debug) << "Telemetry entry created and read back successfully";
}

TEST_CASE("create_and_query_telemetry_entry", "[repository]") {
    auto lg(make_logger(test_suite));

    scoped_database_helper h;
    telemetry_repository repo;

    auto entry = make_test_entry();
    entry.message = "Unique query test message";
    entry.tag = "query-test";
    ORES_LOG_SEV(lg, debug) << "Creating entry with ID: " << boost::uuids::to_string(entry.id);

    repo.create(h.context(), entry);

    // Query for the entry
    telemetry_query q;
    q.start_time = entry.timestamp - std::chrono::hours(1);
    q.end_time = entry.timestamp + std::chrono::hours(1);
    q.tag = "query-test";
    q.limit = 100;

    auto results = repo.query(h.context(), q);
    ORES_LOG_SEV(lg, debug) << "Query returned " << results.size() << " entries";

    REQUIRE(results.size() >= 1);

    // Find our specific entry
    auto it = std::find_if(results.begin(), results.end(), [&entry](const telemetry_log_entry& e) {
        return e.id == entry.id;
    });

    REQUIRE(it != results.end());
    CHECK(it->message == "Unique query test message");
    CHECK(it->tag == "query-test");
    CHECK(it->source == telemetry_source::client);
    CHECK(it->source_name == "test-application");
}

TEST_CASE("create_batch_telemetry_entries", "[repository]") {
    auto lg(make_logger(test_suite));

    scoped_database_helper h;
    telemetry_repository repo;

    telemetry_batch batch;
    batch.source = telemetry_source::server;
    batch.source_name = "batch-test-service";

    // Add multiple entries
    for (int i = 0; i < 5; ++i) {
        auto entry = make_test_entry();
        entry.message = "Batch entry " + std::to_string(i);
        entry.tag = "batch-test";
        batch.entries.push_back(std::move(entry));
    }

    ORES_LOG_SEV(lg, debug) << "Creating batch of " << batch.size() << " entries";

    auto count = repo.create_batch(h.context(), batch);

    CHECK(count == 5);

    const auto results =
        repo.query(h.context(), make_tag_query("batch-test", std::chrono::system_clock::now()));

    REQUIRE(results.size() == 5);
    std::set<std::string> messages;
    for (const auto& entry : results) {
        CHECK(entry.tag == "batch-test");
        CHECK(entry.source == telemetry_source::server);
        CHECK(entry.source_name == "batch-test-service");
        messages.insert(entry.message);
    }
    CHECK(messages ==
          std::set<std::string>{
              "Batch entry 0", "Batch entry 1", "Batch entry 2", "Batch entry 3", "Batch entry 4"});

    ORES_LOG_SEV(lg, debug) << "Batch created and read back successfully";
}

TEST_CASE("read_by_session", "[repository]") {
    auto lg(make_logger(test_suite));

    scoped_database_helper h;
    telemetry_repository repo;

    boost::uuids::random_generator gen;
    auto session_id = gen();

    // Create entries with the same session
    for (int i = 0; i < 3; ++i) {
        auto entry = make_test_entry();
        entry.session_id = session_id;
        entry.tag = "session-test";
        entry.message = "Session test message " + std::to_string(i);
        repo.create(h.context(), entry);
    }

    ORES_LOG_SEV(lg, debug) << "Reading entries for session: "
                            << boost::uuids::to_string(session_id);

    auto results = repo.read_by_session(h.context(), session_id);
    ORES_LOG_SEV(lg, debug) << "Read " << results.size() << " entries";

    REQUIRE(results.size() == 3);

    std::set<std::string> messages;
    for (const auto& entry : results) {
        REQUIRE(entry.session_id.has_value());
        CHECK(*entry.session_id == session_id);
        messages.insert(entry.message);
    }
    CHECK(messages == std::set<std::string>{"Session test message 0",
                                            "Session test message 1",
                                            "Session test message 2"});
}

TEST_CASE("count_telemetry_entries", "[repository]") {
    auto lg(make_logger(test_suite));

    scoped_database_helper h;
    telemetry_repository repo;

    auto entry = make_test_entry();
    entry.tag = "count-test";

    const auto q = make_tag_query("count-test", entry.timestamp);
    const auto before = repo.count(h.context(), q);

    repo.create(h.context(), entry);

    const auto after = repo.count(h.context(), q);
    ORES_LOG_SEV(lg, debug) << "Count before: " << before << ", after: " << after;

    CHECK(before == 0);
    CHECK(after == 1);
    CHECK(after == before + 1);
}

TEST_CASE("histogram_counts_entries_per_bucket_and_level", "[repository]") {
    auto lg(make_logger(test_suite));

    scoped_database_helper h;
    telemetry_repository repo;

    const auto tag =
        "histogram-test-" + boost::uuids::to_string(boost::uuids::random_generator()());
    const auto base =
        std::chrono::time_point_cast<std::chrono::minutes>(std::chrono::system_clock::now());

    const auto entry_at =
        [&](std::chrono::seconds offset, const std::string& level, const std::string& source_name) {
            auto entry = make_test_entry();
            entry.timestamp = base + offset;
            entry.level = level;
            entry.source_name = source_name;
            entry.tag = tag;
            return entry;
        };

    repo.create(h.context(), entry_at(std::chrono::seconds(10), "error", "service.a"));
    repo.create(h.context(), entry_at(std::chrono::seconds(20), "warn", "service.a"));
    repo.create(h.context(), entry_at(std::chrono::seconds(70), "info", "service.b"));
    repo.create(h.context(), entry_at(std::chrono::seconds(75), "debug", "service.b"));
    repo.create(h.context(), entry_at(std::chrono::seconds(80), "trace", "service.b"));

    telemetry_query q;
    q.start_time = base;
    q.end_time = base + std::chrono::minutes(3);
    q.tag = tag;
    // The chart counts the whole filter, so a page of one changes nothing.
    q.limit = 1;

    const auto all = repo.histogram(h.context(), q, 60);
    REQUIRE(all.bucket_count == 3);
    CHECK(all.bucket_seconds == 60);
    CHECK(all.start == base);
    CHECK(all.error_count == std::vector<int>{1, 0, 0});
    CHECK(all.warn_count == std::vector<int>{1, 0, 0});
    CHECK(all.info_count == std::vector<int>{0, 1, 0});
    CHECK(all.debug_count == std::vector<int>{0, 1, 0});
    CHECK(all.other_count == std::vector<int>{0, 1, 0});

    q.source_names = {"service.a"};
    const auto one = repo.histogram(h.context(), q, 60);
    CHECK(one.error_count == std::vector<int>{1, 0, 0});
    CHECK(one.warn_count == std::vector<int>{1, 0, 0});
    CHECK(one.info_count == std::vector<int>{0, 0, 0});
    CHECK(one.debug_count == std::vector<int>{0, 0, 0});
    CHECK(one.other_count == std::vector<int>{0, 0, 0});

    ORES_LOG_SEV(lg, debug) << "Histogram counted " << all.bucket_count << " buckets";
}

TEST_CASE("get_telemetry_summary", "[repository]") {
    auto lg(make_logger(test_suite));

    scoped_database_helper h;
    telemetry_repository repo;

    const auto before = repo.get_summary(h.context(), 24);

    // Create entries at different levels
    auto info_entry = make_test_entry();
    info_entry.level = "info";
    info_entry.tag = "summary-test-info";
    repo.create(h.context(), info_entry);

    auto error_entry = make_test_entry();
    error_entry.level = "error";
    error_entry.tag = "summary-test-error";
    repo.create(h.context(), error_entry);

    const auto after = repo.get_summary(h.context(), 24);
    ORES_LOG_SEV(lg, debug) << "Summary delta: total=" << (after.total_logs - before.total_logs)
                            << " errors=" << (after.error_count - before.error_count);

    CHECK(after.total_logs - before.total_logs == 2);
    CHECK(after.error_count - before.error_count == 1);
}

TEST_CASE("create_and_list_service_sample", "[repository]") {
    auto lg(make_logger(test_suite));

    scoped_database_helper h;
    telemetry_repository repo;

    boost::uuids::random_generator gen;
    service_sample sample;
    sample.sampled_at = std::chrono::system_clock::now();
    sample.service_name = "ores.test.service";
    sample.instance_id = boost::uuids::to_string(gen());
    sample.host_id = boost::uuids::to_string(gen());
    sample.version = "1.0.0-test";
    ORES_LOG_SEV(lg, debug) << "Instance ID: " << sample.instance_id;

    repo.insert_service_sample(h.context(), sample);

    const auto samples = repo.list_service_samples(h.context());
    const auto it = std::find_if(samples.begin(), samples.end(), [&](const service_sample& s) {
        return s.instance_id == sample.instance_id;
    });

    REQUIRE(it != samples.end());
    CHECK(it->service_name == sample.service_name);
    CHECK(it->host_id == sample.host_id);
    CHECK(it->version == sample.version);

    ORES_LOG_SEV(lg, debug) << "Service sample read back with host id " << it->host_id;
}

TEST_CASE("list_service_roster_states_every_expected_instance", "[repository]") {
    auto lg(make_logger(test_suite));

    scoped_database_helper h;
    telemetry_repository repo;

    boost::uuids::random_generator gen;
    const auto suffix = boost::uuids::to_string(gen());
    const auto reporting = "ores.test.roster-" + suffix + ".service";
    const auto silent = "ores.test.silent-" + suffix + ".service";
    const std::string insert_expected =
        "INSERT INTO ores_telemetry_services_tbl "
        "(service_name, replicas, display_name, description, service_account) "
        "VALUES ($1, $2::integer, $3, $4, nullif($5, ''))";
    ores::database::query_builder::execute_parameterized_command(
        h.context(),
        insert_expected,
        {reporting, "2", "Roster Test Service", "Reports for the test.", "roster_test_user"},
        lg,
        "Expecting the reporting service");
    ores::database::query_builder::execute_parameterized_command(
        h.context(),
        insert_expected,
        {silent, "1", "Silent Test Service", "Never reports.", ""},
        lg,
        "Expecting the silent service");

    const auto disabled = "ores.test.disabled-" + suffix + ".service";
    ores::database::query_builder::execute_parameterized_command(
        h.context(),
        "INSERT INTO ores_telemetry_services_tbl "
        "(service_name, replicas, display_name, description, enabled) "
        "VALUES ($1, $2::integer, $3, $4, false)",
        {disabled, "1", "Disabled Test Service", "Not expected."},
        lg,
        "Expecting the disabled service");

    const auto now = std::chrono::system_clock::now();
    const auto report =
        [&](const std::string& instance, std::chrono::minutes age, const std::string& host) {
            service_sample sample;
            sample.sampled_at = now - age;
            sample.service_name = reporting;
            sample.instance_id = instance;
            sample.host_id = host;
            sample.version = "1.0.0-test";
            repo.insert_service_sample(h.context(), sample);
        };
    // An older instance on a host that has a newer one is a restart's leftover and
    // fills no slot, so the quiet instance runs on a host of its own.
    report("leftover", std::chrono::minutes(180), "roster-test-host");
    report("quiet", std::chrono::minutes(10), "roster-test-quiet-host");
    report("fresh", std::chrono::minutes(1), "roster-test-host");

    const auto roster = repo.list_service_roster(h.context(), now);
    std::vector<service_roster_slot> reporting_slots;
    std::vector<service_roster_slot> silent_slots;
    for (const auto& slot : roster) {
        if (slot.service_name == reporting)
            reporting_slots.push_back(slot);
        else if (slot.service_name == silent)
            silent_slots.push_back(slot);
    }
    ORES_LOG_SEV(lg, debug) << "Roster slots: reporting=" << reporting_slots.size()
                            << " silent=" << silent_slots.size();

    REQUIRE(reporting_slots.size() == 2);
    CHECK(reporting_slots[0].display_name == "Roster Test Service");
    CHECK(reporting_slots[0].description == "Reports for the test.");
    CHECK(reporting_slots[0].service_account == std::optional<std::string>("roster_test_user"));
    CHECK(reporting_slots[0].slot == 1);
    CHECK(reporting_slots[0].instance_id == std::optional<std::string>("fresh"));
    CHECK(reporting_slots[0].state == ores::telemetry::domain::service_state::running);
    CHECK(reporting_slots[1].slot == 2);
    CHECK(reporting_slots[1].instance_id == std::optional<std::string>("quiet"));
    CHECK(reporting_slots[1].state == ores::telemetry::domain::service_state::lost);
    CHECK(reporting_slots[1].host_id == std::optional<std::string>("roster-test-quiet-host"));
    CHECK(reporting_slots[1].sampled_at.has_value());

    REQUIRE(silent_slots.size() == 1);
    CHECK(silent_slots[0].slot == 1);
    CHECK_FALSE(silent_slots[0].service_account.has_value());
    CHECK(silent_slots[0].state == ores::telemetry::domain::service_state::missing);
    CHECK_FALSE(silent_slots[0].instance_id.has_value());
    CHECK_FALSE(silent_slots[0].sampled_at.has_value());

    std::size_t disabled_slots = 0;
    for (const auto& slot : roster) {
        if (slot.service_name == disabled) {
            ++disabled_slots;
        }
    }
    CHECK(disabled_slots == 0);

    ores::database::query_builder::execute_parameterized_command(
        h.context(),
        "DELETE FROM ores_telemetry_services_tbl WHERE service_name IN ($1, $2, $3)",
        {reporting, silent, disabled},
        lg,
        "Removing the test's catalogue entries");
}

TEST_CASE("service_details_reads_the_entry_and_its_rows", "[repository]") {
    auto lg(make_logger(test_suite));

    scoped_database_helper h;
    telemetry_repository repo;

    boost::uuids::random_generator gen;
    const auto suffix = boost::uuids::to_string(gen());
    const auto name = "ores.test.details-" + suffix + ".service";

    ores::database::query_builder::execute_parameterized_command(
        h.context(),
        "INSERT INTO ores_telemetry_services_tbl "
        "(service_name, display_name, description, summary, email, replicas, enabled) "
        "VALUES ($1, $2, $3, $4, $5, $6::integer, true)",
        {name, "Details Test Service", "Details", "Reads the rows it states.", "details@test", "2"},
        lg,
        "Expecting the details test service");
    ores::database::query_builder::execute_parameterized_command(
        h.context(),
        "INSERT INTO ores_telemetry_service_db_access_tbl "
        "(service_name, psql_var, env_key, iam_role) "
        "VALUES ($1, 'details_service', 'DETAILS_SERVICE', 'DetailsService')",
        {name},
        lg,
        "Expecting the details test database access");
    ores::database::query_builder::execute_parameterized_command(
        h.context(),
        "INSERT INTO ores_telemetry_service_dependencies_tbl "
        "(service_name, depends_on_service_name) VALUES ($1, 'ores.iam.service')",
        {name},
        lg,
        "Expecting the details test dependency");
    ores::database::query_builder::execute_parameterized_command(
        h.context(),
        "INSERT INTO ores_telemetry_service_grants_tbl "
        "(service_name, grant_kind, prefix, comment) "
        "VALUES ($1, 'dml', 'ores_test_', 'The test writes its table.')",
        {name},
        lg,
        "Expecting the details test grant");
    ores::database::query_builder::execute_parameterized_command(
        h.context(),
        "INSERT INTO ores_telemetry_service_secret_refs_tbl "
        "(service_name, ref_kind, name) VALUES ($1, 'publisher_key', 'test_key')",
        {name},
        lg,
        "Expecting the details test secret reference");

    const auto details = repo.service_details(h.context(), name);
    REQUIRE(details.has_value());
    CHECK(details->display_name == "Details Test Service");
    CHECK(details->description == "Details");
    CHECK(details->summary == "Reads the rows it states.");
    CHECK(details->email == "details@test");
    CHECK(details->replicas == 2);
    CHECK(details->enabled);
    CHECK_FALSE(details->service_account.has_value());

    REQUIRE(details->dependencies.size() == 1);
    CHECK(details->dependencies[0] == "ores.iam.service");

    REQUIRE(details->grants.size() == 1);
    CHECK(details->grants[0].grant_kind == "dml");
    CHECK(details->grants[0].prefix == "ores_test_");
    CHECK(details->grants[0].comment == "The test writes its table.");

    REQUIRE(details->db_access.has_value());
    CHECK(details->db_access->iam_role == "DetailsService");
    CHECK(details->db_access->env_key == "DETAILS_SERVICE");

    REQUIRE(details->secret_refs.size() == 1);
    CHECK(details->secret_refs[0].ref_kind == "publisher_key");
    CHECK(details->secret_refs[0].name == "test_key");

    CHECK_FALSE(repo.service_details(h.context(), name + "-missing").has_value());

    ores::database::query_builder::execute_parameterized_command(
        h.context(),
        "DELETE FROM ores_telemetry_services_tbl WHERE service_name = $1",
        {name},
        lg,
        "Removing the test's catalogue entry");
}

TEST_CASE("service_catalogue_lists_every_entry_ordered_by_display_name", "[repository]") {
    auto lg(make_logger(test_suite));

    scoped_database_helper h;
    telemetry_repository repo;

    boost::uuids::random_generator gen;
    const auto suffix = boost::uuids::to_string(gen());
    const auto first = "ores.test.catalogue.aaa-" + suffix;
    const auto second = "ores.test.catalogue.zzz-" + suffix;
    const std::string insert = "INSERT INTO ores_telemetry_services_tbl "
                               "(service_name, display_name, description, replicas, enabled) "
                               "VALUES ($1, $2, $3, $4::integer, $5::boolean)";

    ores::database::query_builder::execute_parameterized_command(
        h.context(),
        insert,
        {first, "Aaa Catalogue Test", "The first of the pair.", "1", "true"},
        lg,
        "Expecting the first catalogue test service");
    ores::database::query_builder::execute_parameterized_command(
        h.context(),
        insert,
        {second, "Zzz Catalogue Test", "The second, disabled.", "2", "false"},
        lg,
        "Expecting the second catalogue test service");

    const auto catalogue = repo.service_catalogue(h.context());
    std::optional<std::size_t> first_at;
    std::optional<std::size_t> second_at;
    for (auto i = std::size_t{0}; i < catalogue.size(); ++i) {
        if (catalogue[i].service_name == first)
            first_at = i;
        if (catalogue[i].service_name == second)
            second_at = i;
    }

    REQUIRE(first_at.has_value());
    REQUIRE(second_at.has_value());
    CHECK(first_at < second_at);
    CHECK_FALSE(catalogue[*second_at].enabled);
    CHECK(catalogue[*second_at].replicas == 2);
    CHECK(catalogue[*first_at].display_name == "Aaa Catalogue Test");

    ores::database::query_builder::execute_parameterized_command(
        h.context(),
        "DELETE FROM ores_telemetry_services_tbl WHERE service_name IN ($1, $2)",
        {first, second},
        lg,
        "Removing the catalogue test services");
}

TEST_CASE("read_by_account_reads_the_account_inside_the_window", "[repository]") {
    scoped_database_helper h;
    telemetry_repository repo;

    boost::uuids::random_generator gen;
    const auto account_id = gen();
    const auto now = std::chrono::system_clock::now();
    for (int i = 0; i < 2; ++i) {
        auto entry = make_test_entry();
        entry.tag = "read-by-account";
        entry.account_id = account_id;
        entry.timestamp = now - std::chrono::minutes(i);
        repo.create(h.context(), entry);
    }
    auto outside = make_test_entry();
    outside.tag = "read-by-account";
    outside.account_id = account_id;
    outside.timestamp = now - std::chrono::hours(5);
    repo.create(h.context(), outside);

    const auto results = repo.read_by_account(
        h.context(), account_id, now - std::chrono::hours(1), now + std::chrono::minutes(1), 10);

    REQUIRE(results.size() == 2);
    CHECK(results.front().timestamp >= results.back().timestamp);
}

TEST_CASE("count_errors_counts_only_the_source_errors", "[repository]") {
    scoped_database_helper h;
    telemetry_repository repo;

    const auto source =
        "count-errors-" + boost::uuids::to_string(boost::uuids::random_generator()());
    for (const auto* level : {"error", "error", "info"}) {
        auto entry = make_test_entry();
        entry.tag = "count-errors";
        entry.source_name = source;
        entry.level = level;
        repo.create(h.context(), entry);
    }

    CHECK(repo.count_errors(h.context(), source, 1) == 2);
}

TEST_CASE("delete_old_logs_removes_only_older_entries", "[repository]") {
    scoped_database_helper h;
    telemetry_repository repo;

    const auto tag = "delete-old-" + boost::uuids::to_string(boost::uuids::random_generator()());
    const auto now = std::chrono::system_clock::now();
    auto old_entry = make_test_entry();
    old_entry.tag = tag;
    old_entry.timestamp = now - std::chrono::hours(48);
    repo.create(h.context(), old_entry);
    auto new_entry = make_test_entry();
    new_entry.tag = tag;
    repo.create(h.context(), new_entry);

    repo.delete_old_logs(h.context(), now - std::chrono::hours(24));

    ores::telemetry::messaging::telemetry_query q;
    q.start_time = now - std::chrono::hours(72);
    q.end_time = now + std::chrono::minutes(1);
    q.tag = tag;
    const auto left = repo.query(h.context(), q);
    REQUIRE(left.size() == 1);
    CHECK(left.front().id == new_entry.id);
}

TEST_CASE("nats_server_samples_round_trip", "[repository]") {
    scoped_database_helper h;
    telemetry_repository repo;

    const auto now = std::chrono::system_clock::now();
    ores::telemetry::messaging::nats_server_sample sample;
    sample.sampled_at = now;
    sample.in_msgs = static_cast<std::uint64_t>(now.time_since_epoch().count() % 1000000007);
    sample.out_msgs = 7;
    repo.insert_server_sample(h.context(), sample);

    ores::telemetry::messaging::nats_server_samples_query q;
    q.start_time = now - std::chrono::minutes(1);
    q.end_time = now + std::chrono::minutes(1);
    const auto results = repo.query_server_samples(h.context(), q);

    const auto found =
        std::ranges::find_if(results, [&](const auto& s) { return s.in_msgs == sample.in_msgs; });
    REQUIRE(found != results.end());
    CHECK(found->out_msgs == 7);
}

TEST_CASE("nats_stream_samples_round_trip", "[repository]") {
    scoped_database_helper h;
    telemetry_repository repo;

    const auto now = std::chrono::system_clock::now();
    const auto stream = "stream_" + boost::uuids::to_string(boost::uuids::random_generator()());
    std::vector<ores::telemetry::messaging::nats_stream_sample> samples(2);
    for (std::size_t i = 0; i < samples.size(); ++i) {
        samples[i].sampled_at = now - std::chrono::seconds(i);
        samples[i].stream_name = stream;
        samples[i].messages = 10 + i;
    }
    repo.insert_stream_samples(h.context(), samples);

    ores::telemetry::messaging::nats_stream_samples_query q;
    q.stream_name = stream;
    q.start_time = now - std::chrono::minutes(1);
    q.end_time = now + std::chrono::minutes(1);
    const auto results = repo.query_stream_samples(h.context(), q);

    REQUIRE(results.size() == 2);
    CHECK(results.front().messages == 10);
    CHECK(results.back().messages == 11);
}
