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
#include "ores.reporting.api/domain/report_metric.hpp"
#include "ores.reporting.core/repository/report_input_bundle_entity.hpp"
#include "ores.reporting.core/repository/report_input_bundle_repository.hpp"
#include "ores.reporting.core/repository/report_metric_repository.hpp"
#include "ores.reporting.core/service/run_comparison_service.hpp"
#include "ores.testing/make_generation_context.hpp"
#include "ores.testing/scoped_database_helper.hpp"
#include "report_instance_test_fixture.hpp"
#include "test_suite.hpp"
#include <boost/uuid/nil_generator.hpp>
#include <boost/uuid/random_generator.hpp>
#include <boost/uuid/uuid_io.hpp>
#include <algorithm>
#include <catch2/catch_approx.hpp>
#include <catch2/catch_test_macros.hpp>
#include <chrono>
#include <limits>
#include <optional>
#include <string>
#include <vector>

/**
 * @file service_run_comparison_tests.cpp
 * @brief The comparison of two runs, read back from the database.
 *
 * Two runs are written with keys that moved, stood still, or appear in one run
 * only, some with no scenario, and the comparison is read at the trade and the
 * measure level. The input check is read over two bundles that disagree on a
 * trade's version and on a series.
 */

namespace {

using namespace ores::logging;
using ores::reporting::messaging::run_comparison_row;
using ores::reporting::service::run_comparison_service;

struct comparison_runs final {
    boost::uuids::uuid baseline = boost::uuids::random_generator()();
    boost::uuids::uuid candidate = boost::uuids::random_generator()();
    boost::uuids::uuid definition = boost::uuids::random_generator()();
};

ores::reporting::domain::report_metric a_compared_metric(const ores::database::context& ctx,
                                                         const boost::uuids::uuid& run,
                                                         const boost::uuids::uuid& definition,
                                                         const std::string& family,
                                                         const std::string& trade,
                                                         double value,
                                                         const std::string& scenario = "") {
    static int line = 0;
    ores::reporting::domain::report_metric m;
    m.tenant_id = ctx.tenant_id();
    m.id = boost::uuids::random_generator()();
    m.party_id = *ctx.party_id();
    m.report_instance_id = run;
    m.result_id = boost::uuids::random_generator()();
    m.as_of = std::chrono::system_clock::now();
    m.measure = "NPV";
    m.source = "npv.csv";
    m.line = ++line;
    m.report_definition_id = definition;
    m.family = family;
    m.subject_type = "trade";
    m.subject_id = trade;
    m.currency = "EUR";
    m.scenario = scenario;
    m.value = value;
    return m;
}

/*
 * The baseline and the candidate: T1 moves from 100 to 110, T2 stands still with
 * no scenario and under the scenario Up, T3 is the baseline's alone and T4 the
 * candidate's alone. The baseline also stores a family the candidate does not.
 */
comparison_runs two_compared_runs(const ores::database::context& ctx) {
    comparison_runs runs;
    ores::reporting::repository::report_metric_repository repo;
    const auto& b = runs.baseline;
    const auto& c = runs.candidate;
    const auto& d = runs.definition;
    repo.write(ctx,
               std::vector{a_compared_metric(ctx, b, d, "npv_report", "T1", 100),
                           a_compared_metric(ctx, b, d, "npv_report", "T2", 50),
                           a_compared_metric(ctx, b, d, "npv_report", "T2", 51, "Up"),
                           a_compared_metric(ctx, b, d, "npv_report", "T3", 7),
                           a_compared_metric(ctx, b, d, "xva_report", "T1", 3),
                           a_compared_metric(ctx, c, d, "npv_report", "T1", 110),
                           a_compared_metric(ctx, c, d, "npv_report", "T2", 50),
                           a_compared_metric(ctx, c, d, "npv_report", "T2", 51, "Up"),
                           a_compared_metric(ctx, c, d, "npv_report", "T4", 9)});
    return runs;
}

std::vector<run_comparison_row> rows_in(const std::vector<run_comparison_row>& rows,
                                        const std::string& section) {
    std::vector<run_comparison_row> out;
    std::ranges::copy_if(
        rows, std::back_inserter(out), [&](const auto& r) { return r.section == section; });
    return out;
}

void write_compared_bundle(const ores::database::context& ctx,
                           const boost::uuids::uuid& run,
                           const std::string& trade_versions,
                           const std::string& series_ids) {
    ores::reporting::repository::report_input_bundle_entity bundle;
    const auto id = boost::uuids::to_string(run);
    bundle.id = boost::uuids::to_string(boost::uuids::random_generator()());
    bundle.tenant_id = ctx.tenant_id().to_string();
    bundle.report_instance_id = id;
    bundle.definition_id = boost::uuids::to_string(boost::uuids::random_generator()());
    bundle.trades_storage_key = id + "/trades.msgpack";
    bundle.market_data_storage_key = id + "/market_data.txt";
    bundle.fixings_storage_key = id + "/fixings.txt";
    bundle.trade_versions = trade_versions;
    bundle.series_ids = series_ids;
    bundle.created_at = std::chrono::system_clock::now();
    ores::reporting::repository::report_input_bundle_repository().create(ctx, bundle);
}

}

TEST_CASE("a_comparison_lists_the_key_that_moved_and_the_keys_in_one_run_only",
          "[run_comparison]") {
    auto lg(make_logger(test_suite));
    ores::testing::scoped_database_helper h;
    auto gen = ores::testing::make_generation_context(h);
    const auto ctx = ores::reporting::tests::write_party_and_scope_context(h, gen);
    const auto runs = two_compared_runs(ctx);

    const auto rows = run_comparison_service(ctx).rows(boost::uuids::to_string(runs.baseline),
                                                       boost::uuids::to_string(runs.candidate),
                                                       "trade",
                                                       0,
                                                       true);
    ORES_LOG_SEV(lg, debug) << "Rows at the trade level: " << rows.size();

    // Only the key that moved is listed; the two that stood still are not, and
    // the key with no scenario on each side joined rather than reading as two.
    const auto moved = rows_in(rows, "result");
    REQUIRE(moved.size() == 1);
    CHECK(moved.at(0).group_key == "T1");
    CHECK(moved.at(0).scenario.empty());
    CHECK(moved.at(0).baseline_value == 100.0);
    CHECK(moved.at(0).candidate_value == 110.0);
    CHECK(moved.at(0).change == 10.0);
    REQUIRE(moved.at(0).change_pct.has_value());
    CHECK(*moved.at(0).change_pct == Catch::Approx(10.0));

    const auto baseline_only = rows_in(rows, "baseline_only");
    REQUIRE(baseline_only.size() == 1);
    CHECK(baseline_only.at(0).group_key == "T3");
    CHECK(baseline_only.at(0).baseline_value == 7.0);
    CHECK_FALSE(baseline_only.at(0).candidate_value.has_value());

    const auto candidate_only = rows_in(rows, "candidate_only");
    REQUIRE(candidate_only.size() == 1);
    CHECK(candidate_only.at(0).group_key == "T4");

    // A family one run stores alone is a difference of the definitions, so its
    // keys are not listed as keys in one run only.
    const auto families = rows_in(rows, "family_one_run_only");
    REQUIRE(families.size() == 1);
    CHECK(families.at(0).family == "xva_report");
    CHECK(families.at(0).baseline_only == 1);
    CHECK(families.at(0).candidate_only == 0);
}

TEST_CASE("a_comparison_keeps_the_unmoved_keys_when_asked", "[run_comparison]") {
    auto lg(make_logger(test_suite));
    ores::testing::scoped_database_helper h;
    auto gen = ores::testing::make_generation_context(h);
    const auto ctx = ores::reporting::tests::write_party_and_scope_context(h, gen);
    const auto runs = two_compared_runs(ctx);

    const auto rows = run_comparison_service(ctx).rows(boost::uuids::to_string(runs.baseline),
                                                       boost::uuids::to_string(runs.candidate),
                                                       "trade",
                                                       0,
                                                       false);
    const auto result = rows_in(rows, "result");
    ORES_LOG_SEV(lg, debug) << "Result rows with the unmoved kept: " << result.size();
    REQUIRE(result.size() == 3);
    const auto unmoved =
        std::ranges::count_if(result, [](const auto& r) { return r.unchanged == 1; });
    CHECK(unmoved == 2);
    const auto under_up =
        std::ranges::count_if(result, [](const auto& r) { return r.scenario == "Up"; });
    CHECK(under_up == 1);
}

TEST_CASE("a_comparison_at_the_measure_level_states_each_runs_total", "[run_comparison]") {
    auto lg(make_logger(test_suite));
    ores::testing::scoped_database_helper h;
    auto gen = ores::testing::make_generation_context(h);
    const auto ctx = ores::reporting::tests::write_party_and_scope_context(h, gen);
    const auto runs = two_compared_runs(ctx);

    const auto rows = run_comparison_service(ctx).rows(boost::uuids::to_string(runs.baseline),
                                                       boost::uuids::to_string(runs.candidate),
                                                       "measure",
                                                       0,
                                                       false);
    const auto result = rows_in(rows, "result");
    const auto no_scenario =
        std::ranges::find_if(result, [](const auto& r) { return r.scenario.empty(); });
    REQUIRE(no_scenario != result.end());
    ORES_LOG_SEV(lg, debug) << "Totals: " << no_scenario->baseline_value.value_or(0) << " against "
                            << no_scenario->candidate_value.value_or(0);

    // A group's figure is each run's whole figure for it, the keys in one run
    // only included, and the counts say what its keys did.
    CHECK(no_scenario->baseline_value == 157.0);
    CHECK(no_scenario->candidate_value == 169.0);
    CHECK(no_scenario->change == 12.0);
    CHECK(no_scenario->moved == 1);
    CHECK(no_scenario->unchanged == 1);
    CHECK(no_scenario->baseline_only == 1);
    CHECK(no_scenario->candidate_only == 1);
}

TEST_CASE("a_change_within_the_tolerance_is_not_a_move", "[run_comparison]") {
    auto lg(make_logger(test_suite));
    ores::testing::scoped_database_helper h;
    auto gen = ores::testing::make_generation_context(h);
    const auto ctx = ores::reporting::tests::write_party_and_scope_context(h, gen);
    const auto runs = two_compared_runs(ctx);

    const auto rows = run_comparison_service(ctx).rows(boost::uuids::to_string(runs.baseline),
                                                       boost::uuids::to_string(runs.candidate),
                                                       "trade",
                                                       20,
                                                       true);
    ORES_LOG_SEV(lg, debug) << "Rows within a tolerance of 20: " << rows.size();
    CHECK(rows_in(rows, "result").empty());
}

TEST_CASE("a_comparison_refuses_a_level_it_does_not_answer_at", "[run_comparison]") {
    auto lg(make_logger(test_suite));
    ores::testing::scoped_database_helper h;
    auto gen = ores::testing::make_generation_context(h);
    const auto ctx = ores::reporting::tests::write_party_and_scope_context(h, gen);
    CHECK_THROWS_AS(run_comparison_service(ctx).rows(
                        boost::uuids::to_string(boost::uuids::random_generator()()),
                        boost::uuids::to_string(boost::uuids::random_generator()()),
                        "desk",
                        0,
                        true),
                    std::invalid_argument);
}

TEST_CASE("a_comparison_refuses_a_tolerance_that_is_not_finite", "[run_comparison]") {
    auto lg(make_logger(test_suite));
    ores::testing::scoped_database_helper h;
    auto gen = ores::testing::make_generation_context(h);
    const auto ctx = ores::reporting::tests::write_party_and_scope_context(h, gen);
    const auto baseline = boost::uuids::to_string(boost::uuids::random_generator()());
    const auto candidate = boost::uuids::to_string(boost::uuids::random_generator()());
    for (const double tolerance :
         {std::numeric_limits<double>::quiet_NaN(), std::numeric_limits<double>::infinity(), -1.0})
        CHECK_THROWS_AS(
            run_comparison_service(ctx).rows(baseline, candidate, "measure", tolerance, true),
            std::invalid_argument);
}

TEST_CASE("a_request_with_a_tolerance_that_is_not_finite_is_refused_not_thrown",
          "[run_comparison]") {
    auto lg(make_logger(test_suite));
    ores::testing::scoped_database_helper h;
    auto gen = ores::testing::make_generation_context(h);
    const auto ctx = ores::reporting::tests::write_party_and_scope_context(h, gen);
    const auto runs = two_compared_runs(ctx);

    ores::reporting::messaging::compare_runs_request request;
    request.baseline_id = boost::uuids::to_string(runs.baseline);
    request.candidate_id = boost::uuids::to_string(runs.candidate);
    request.level = "trade";
    request.check_inputs = false;
    request.classify = true;
    request.tolerance = std::numeric_limits<double>::infinity();
    const auto answer = run_comparison_service(ctx).compare(request, boost::uuids::nil_uuid());
    CHECK(answer.result.outcome != ores::utility::domain::outcome::ok);
    CHECK(answer.result.code == "bad_request");
    CHECK(answer.classified.empty());
}

TEST_CASE("two_runs_that_read_different_inputs_name_each_difference", "[run_comparison]") {
    auto lg(make_logger(test_suite));
    ores::testing::scoped_database_helper h;
    auto gen = ores::testing::make_generation_context(h);
    const auto ctx = ores::reporting::tests::write_party_and_scope_context(h, gen);
    const auto baseline = boost::uuids::random_generator()();
    const auto candidate = boost::uuids::random_generator()();
    write_compared_bundle(ctx, baseline, R"({"T1": 1, "T2": 4})", R"(["s1"])");
    write_compared_bundle(ctx, candidate, R"({"T1": 2, "T2": 4})", R"(["s1", "s2"])");

    const auto differences = run_comparison_service(ctx).differences(
        boost::uuids::to_string(baseline), boost::uuids::to_string(candidate));
    ORES_LOG_SEV(lg, debug) << "Differences: " << differences.size();
    REQUIRE(differences.size() == 2);

    const auto series =
        std::ranges::find_if(differences, [](const auto& d) { return d.input == "series"; });
    REQUIRE(series != differences.end());
    CHECK(series->subject == "s2");
    CHECK_FALSE(series->baseline.has_value());
    CHECK(series->candidate == "read");

    const auto trade =
        std::ranges::find_if(differences, [](const auto& d) { return d.input == "trade"; });
    REQUIRE(trade != differences.end());
    CHECK(trade->subject == "T1");
    CHECK(trade->baseline == "1");
    CHECK(trade->candidate == "2");
}

TEST_CASE("two_runs_that_read_one_data_body_differ_in_nothing", "[run_comparison]") {
    auto lg(make_logger(test_suite));
    ores::testing::scoped_database_helper h;
    auto gen = ores::testing::make_generation_context(h);
    const auto ctx = ores::reporting::tests::write_party_and_scope_context(h, gen);
    const auto baseline = boost::uuids::random_generator()();
    const auto candidate = boost::uuids::random_generator()();
    write_compared_bundle(ctx, baseline, R"({"T1": 1})", R"(["s1", "s2"])");
    write_compared_bundle(ctx, candidate, R"({"T1": 1})", R"(["s2", "s1"])");

    const auto differences = run_comparison_service(ctx).differences(
        boost::uuids::to_string(baseline), boost::uuids::to_string(candidate));
    ORES_LOG_SEV(lg, debug) << "Differences: " << differences.size();
    CHECK(differences.empty());
}

namespace {

using ores::reporting::messaging::classified_difference;

std::vector<classified_difference> in_class(const std::vector<classified_difference>& rows,
                                            const std::string& class_code) {
    std::vector<classified_difference> out;
    std::ranges::copy_if(
        rows, std::back_inserter(out), [&](const auto& r) { return r.class_code == class_code; });
    return out;
}

}

TEST_CASE("a_difference_an_expected_change_names_is_expected_and_the_rest_unexpected",
          "[run_comparison]") {
    auto lg(make_logger(test_suite));
    ores::testing::scoped_database_helper h;
    auto gen = ores::testing::make_generation_context(h);
    const auto ctx = ores::reporting::tests::write_party_and_scope_context(h, gen);
    const auto runs = two_compared_runs(ctx);

    const auto rows = run_comparison_service(ctx).classified(
        boost::uuids::to_string(runs.baseline),
        boost::uuids::to_string(runs.candidate),
        0,
        R"([{"id":"e1","family":"npv_report","change_kind":"moved","description":"Moves"},)"
        R"( {"id":"e2","family":"cashflow_report","change_kind":"new","description":"Flows"}])");
    ORES_LOG_SEV(lg, debug) << "Sorted differences: " << rows.size();

    // T1 moved and the expected move explains it; the key only one run holds
    // is a difference no expected change names.
    const auto expected = in_class(rows, "expected");
    REQUIRE(expected.size() == 1);
    CHECK(expected.at(0).subject_id == "T1");
    CHECK(expected.at(0).family == "npv_report");
    CHECK(expected.at(0).expected_change_id == std::optional<std::string>("e1"));
    CHECK(expected.at(0).change == 10.0);

    const auto unexpected = in_class(rows, "unexpected");
    REQUIRE(unexpected.size() == 3);
    CHECK(std::ranges::count(
              unexpected, std::string("removed"), &classified_difference::difference) == 2);
    CHECK(std::ranges::count(unexpected, std::string("new"), &classified_difference::difference) ==
          1);

    // The new cashflows were expected and no cashflow is in either run.
    const auto missing = in_class(rows, "expected_missing");
    REQUIRE(missing.size() == 1);
    CHECK(missing.at(0).expected_change_id == std::optional<std::string>("e2"));
    CHECK(missing.at(0).description == "Flows");

    const auto counts = run_comparison_service::counts_of(rows);
    CHECK(counts.expected == 1);
    CHECK(counts.unexpected == 3);
    CHECK(counts.missing == 1);
}

TEST_CASE("an_expected_change_for_one_trade_type_explains_only_that_type", "[run_comparison]") {
    auto lg(make_logger(test_suite));
    ores::testing::scoped_database_helper h;
    auto gen = ores::testing::make_generation_context(h);
    const auto ctx = ores::reporting::tests::write_party_and_scope_context(h, gen);

    comparison_runs runs;
    auto baseline = a_compared_metric(ctx, runs.baseline, runs.definition, "npv_report", "S1", 100);
    auto candidate =
        a_compared_metric(ctx, runs.candidate, runs.definition, "npv_report", "S1", 200);
    baseline.qualifiers = R"({"TradeType":"Swaption"})";
    candidate.qualifiers = R"({"TradeType":"Swaption"})";
    ores::reporting::repository::report_metric_repository().write(ctx,
                                                                  std::vector{baseline, candidate});
    const auto b = boost::uuids::to_string(runs.baseline);
    const auto c = boost::uuids::to_string(runs.candidate);
    run_comparison_service svc(ctx);

    const auto swap =
        svc.classified(b, c, 0, R"([{"id":"e1","trade_type":"Swap","change_kind":"moved"}])");
    REQUIRE(in_class(swap, "unexpected").size() == 1);
    CHECK(in_class(swap, "unexpected").at(0).trade_type == "Swaption");
    CHECK(in_class(swap, "expected_missing").size() == 1);

    const auto swaption =
        svc.classified(b, c, 0, R"([{"id":"e1","trade_type":"Swaption","change_kind":"moved"}])");
    REQUIRE(in_class(swaption, "expected").size() == 1);
    CHECK(in_class(swaption, "unexpected").empty());
    CHECK(in_class(swaption, "expected_missing").empty());
}

TEST_CASE("an_expected_move_explains_only_a_move_within_its_tolerance", "[run_comparison]") {
    auto lg(make_logger(test_suite));
    ores::testing::scoped_database_helper h;
    auto gen = ores::testing::make_generation_context(h);
    const auto ctx = ores::reporting::tests::write_party_and_scope_context(h, gen);
    const auto runs = two_compared_runs(ctx);
    const auto b = boost::uuids::to_string(runs.baseline);
    const auto c = boost::uuids::to_string(runs.candidate);
    run_comparison_service svc(ctx);

    const auto narrow = svc.classified(
        b, c, 0, R"([{"id":"e1","family":"npv_report","change_kind":"moved","tolerance":5}])");
    CHECK(in_class(narrow, "expected").empty());
    CHECK(std::ranges::count(in_class(narrow, "unexpected"),
                             std::string("moved"),
                             &classified_difference::difference) == 1);
    REQUIRE(in_class(narrow, "expected_missing").size() == 1);
    CHECK(in_class(narrow, "expected_missing").at(0).expected_change_id ==
          std::optional<std::string>("e1"));

    const auto bound = svc.classified(
        b, c, 0, R"([{"id":"e1","family":"npv_report","change_kind":"moved","tolerance":10}])");
    REQUIRE(in_class(bound, "expected").size() == 1);
    CHECK(in_class(bound, "expected").at(0).subject_id == "T1");
    CHECK(in_class(bound, "expected_missing").empty());
}

TEST_CASE("a_comparison_with_no_expected_changes_finds_every_difference_unexpected",
          "[run_comparison]") {
    auto lg(make_logger(test_suite));
    ores::testing::scoped_database_helper h;
    auto gen = ores::testing::make_generation_context(h);
    const auto ctx = ores::reporting::tests::write_party_and_scope_context(h, gen);
    const auto runs = two_compared_runs(ctx);

    const auto rows = run_comparison_service(ctx).classified(
        boost::uuids::to_string(runs.baseline), boost::uuids::to_string(runs.candidate), 0, "");
    CHECK(rows.size() == 4);
    CHECK(in_class(rows, "unexpected").size() == 4);
}
