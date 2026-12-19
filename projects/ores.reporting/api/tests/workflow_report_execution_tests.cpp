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
#include "ores.reporting.api/messaging/report_operations_protocol.hpp"
#include "ores.reporting.api/workflow/report_execution_workflow.hpp"
#include "ores.utility/codec/json_codec.hpp"
#include "ores.workflow.api/service/workflow_definition.hpp"
#include "ores.workflow.api/service/workflow_registry.hpp"
#include <algorithm>
#include <catch2/catch_test_macros.hpp>
#include <optional>
#include <stdexcept>
#include <string>
#include <utility>
#include <vector>

// The chain is the observable result: the engine rebuilds it from the start
// message on every dispatch, so these assert the step names a run configuration
// produces, and the commands its consumers build from the results before them.

namespace {

namespace wf = ores::reporting::workflow;
namespace msg = ores::reporting::messaging;
namespace svc = ores::workflow::service;

/**
 * @brief The run's start payload, as the trigger handler writes it.
 */
std::string run_request(std::string pre_processing,
                        std::string prepared_input_key,
                        std::string post_processing,
                        std::optional<std::string> kind = std::nullopt) {
    const msg::report_execution_request req{.report_instance_id = "instance",
                                            .definition_id = "definition",
                                            .tenant_id = "tenant",
                                            .correlation_id = "corr",
                                            .pre_processing = std::move(pre_processing),
                                            .prepared_input_key = std::move(prepared_input_key),
                                            .post_processing = std::move(post_processing),
                                            .kind = std::move(kind)};
    return ores::utility::codec::json::write(req);
}

std::vector<svc::workflow_step_def> steps_for(const std::string& request_json) {
    svc::workflow_registry registry;
    wf::register_report_execution_workflow(registry);
    const auto* def = registry.find("report_execution_workflow");
    REQUIRE(def != nullptr);
    return def->build_steps(request_json, "tenant", "corr");
}

std::vector<std::string> names_of(const std::vector<svc::workflow_step_def>& steps) {
    std::vector<std::string> names;
    names.reserve(steps.size());
    for (const auto& s : steps)
        names.push_back(s.name);
    return names;
}

std::string packaging_result(const std::string& uri) {
    return ores::utility::codec::json::write(msg::prepare_ore_package_result{
        .success = true, .message = "input ready", .tarball_uris = {uri}});
}

}

TEST_CASE("a run that executes every phase builds the chain it always built",
          "[workflow][reporting]") {
    const auto steps = steps_for(run_request("execute", "", "execute"));

    CHECK(names_of(steps) == std::vector<std::string>{"resolve_market_readiness",
                                                      "gather_trades",
                                                      "gather_market_data",
                                                      "assemble_bundle",
                                                      "prepare_ore_package",
                                                      "submit_compute",
                                                      "collect_compute_results",
                                                      "post_process_results",
                                                      "finalise"});
}

TEST_CASE("the gathering step is told the trades the market answered", "[workflow][reporting]") {
    const auto json = run_request("execute", "", "execute");
    const auto steps = steps_for(json);
    REQUIRE(steps[0].name == "resolve_market_readiness");
    REQUIRE(steps[1].name == "gather_trades");

    msg::resolve_market_readiness_result readiness;
    readiness.success = true;
    readiness.message = "1 of 2 trade(s) complete; 1 left out";
    readiness.book_ids = {"book-a", "book-b"};
    readiness.trade_ids = {"trade-2"};
    readiness.booked_count = 2;
    readiness.complete_count = 1;
    readiness.excluded_count = 1;
    const std::vector<svc::workflow_step_result> prev{
        {.name = "resolve_market_readiness",
         .response_json = ores::utility::codec::json::write(readiness)}};

    const auto cmd = ores::utility::codec::json::read_expected<msg::gather_trades_request>(
        steps[1].build_command(json, prev));
    REQUIRE(cmd.has_value());
    // The readiness step decided the set, so the export writes what it decided and not what
    // the books happen to hold.
    CHECK(cmd->book_ids == std::vector<std::string>{"book-a", "book-b"});
    CHECK(cmd->trade_ids == std::vector<std::string>{"trade-2"});
}

TEST_CASE("gathering without a readiness answer fails at command build", "[workflow][reporting]") {
    const auto json = run_request("execute", "", "execute");
    const auto steps = steps_for(json);
    CHECK_THROWS_AS(steps[1].build_command(json, {}), std::runtime_error);
}

TEST_CASE("a run that replaces both phases builds the substituted chain", "[workflow][reporting]") {
    const auto steps = steps_for(run_request("substitute", "prepared/input.tar.gz", "ignore"));

    CHECK(names_of(steps) ==
          std::vector<std::string>{
              "resolve_prepared_input", "submit_compute", "ignore_compute_results", "finalise"});
}

TEST_CASE("a run substitutes one phase at a time", "[workflow][reporting]") {
    CHECK(names_of(steps_for(run_request("substitute", "prepared/input.tar.gz", "execute"))) ==
          std::vector<std::string>{"resolve_prepared_input",
                                   "submit_compute",
                                   "collect_compute_results",
                                   "post_process_results",
                                   "finalise"});

    CHECK(names_of(steps_for(run_request("execute", "", "ignore"))) ==
          std::vector<std::string>{"resolve_market_readiness",
                                   "gather_trades",
                                   "gather_market_data",
                                   "assemble_bundle",
                                   "prepare_ore_package",
                                   "submit_compute",
                                   "ignore_compute_results",
                                   "finalise"});
}

TEST_CASE("submission reads whichever step filled the input role", "[workflow][reporting]") {
    const auto json = run_request("substitute", "prepared/input.tar.gz", "execute");
    const auto steps = steps_for(json);
    REQUIRE(steps[1].name == "submit_compute");

    const std::vector<svc::workflow_step_result> prev{
        {.name = "resolve_prepared_input",
         .response_json = packaging_result("prepared/input.tar.gz")}};
    const auto cmd = ores::utility::codec::json::read_expected<msg::submit_compute_request>(
        steps[1].build_command(json, prev));

    REQUIRE(cmd.has_value());
    CHECK(cmd->tarball_uris == std::vector<std::string>{"prepared/input.tar.gz"});
}

TEST_CASE("the grid is told the device the run prices on", "[workflow][reporting]") {
    auto req = ores::utility::codec::json::read_expected<msg::report_execution_request>(
        run_request("execute", "", "execute"));
    REQUIRE(req.has_value());
    req->device = "gpu_double";
    const auto json = ores::utility::codec::json::write(*req);
    const auto steps = steps_for(json);
    REQUIRE(steps[5].name == "submit_compute");

    const auto cmd = ores::utility::codec::json::read_expected<msg::submit_compute_request>(
        steps[5].build_command(
            json,
            {{.name = "prepare_ore_package", .response_json = packaging_result("a.tar.gz")}}));

    REQUIRE(cmd.has_value());
    CHECK(cmd->device == "gpu_double");
}

TEST_CASE("the substitute is indistinguishable to the step that follows it",
          "[workflow][reporting]") {
    const auto json = run_request("execute", "", "execute");
    const auto executed = steps_for(json);
    const auto substituted =
        steps_for(run_request("substitute", "prepared/input.tar.gz", "execute"));

    // The same answer, produced by the phase and by its replacement, must yield
    // the same command; anything else would make the substitution observable.
    const std::vector<svc::workflow_step_result> from_phase{
        {.name = "prepare_ore_package", .response_json = packaging_result("a.tar.gz")}};
    const std::vector<svc::workflow_step_result> from_substitute{
        {.name = "resolve_prepared_input", .response_json = packaging_result("a.tar.gz")}};

    CHECK(executed[5].name == "submit_compute");
    CHECK(substituted[1].name == "submit_compute");
    CHECK(executed[5].build_command(json, from_phase) ==
          substituted[1].build_command(json, from_substitute));
}

TEST_CASE("a consumer whose result is absent fails rather than guessing", "[workflow][reporting]") {
    const auto json = run_request("execute", "", "execute");
    const auto steps = steps_for(json);

    // gather_trades answered nothing, so bundle assembly has no input.
    CHECK_THROWS_AS(steps[3].build_command(json, {}), std::runtime_error);
}

TEST_CASE("a consumer whose result cannot be read fails rather than guessing",
          "[workflow][reporting]") {
    const auto json = run_request("execute", "", "execute");
    const auto steps = steps_for(json);

    const std::vector<svc::workflow_step_result> prev{
        {.name = "gather_trades", .response_json = R"({"not":"a trades result"})"}};
    CHECK_THROWS_AS(steps[3].build_command(json, prev), std::runtime_error);
}

TEST_CASE("finalisation needs no result from the phase before it", "[workflow][reporting]") {
    const auto json = run_request("execute", "", "ignore");
    const auto steps = steps_for(json);
    REQUIRE(steps.back().name == "finalise");

    const auto cmd = ores::utility::codec::json::read_expected<msg::finalise_report_request>(
        steps.back().build_command(json, {}));
    REQUIRE(cmd.has_value());
    CHECK(cmd->report_instance_id == "instance");
}

TEST_CASE("the bundle is told the version of each trade the run read", "[workflow][reporting]") {
    const auto json = run_request("execute", "", "execute");
    const auto steps = steps_for(json);
    REQUIRE(steps[3].name == "assemble_bundle");

    msg::gather_trades_result trades;
    trades.storage_key = "trades";
    trades.trade_count = 2;
    trades.trade_versions = R"({"033b4053-fe1d-5901-bc2f-7d95afe91f00":3})";
    msg::gather_market_data_result market_data;
    market_data.storage_key = "market";
    market_data.fixings_storage_key = "fixings";
    const std::vector<svc::workflow_step_result> prev{
        {.name = "gather_trades", .response_json = ores::utility::codec::json::write(trades)},
        {.name = "gather_market_data",
         .response_json = ores::utility::codec::json::write(market_data)}};

    const auto cmd = ores::utility::codec::json::read_expected<msg::assemble_bundle_request>(
        steps[3].build_command(json, prev));
    REQUIRE(cmd.has_value());
    // The manifest is the only record of which trade versions the run priced,
    // so the gather step's answer has to reach the bundle unchanged.
    CHECK(cmd->trade_versions == R"({"033b4053-fe1d-5901-bc2f-7d95afe91f00":3})");
}

TEST_CASE("packaging names the report definition the run belongs to", "[workflow][reporting]") {
    const auto json = run_request("execute", "", "execute");
    const auto steps = steps_for(json);
    REQUIRE(steps[4].name == "prepare_ore_package");

    msg::assemble_bundle_result bundle;
    bundle.bundle_id = "bundle";
    msg::gather_trades_result trades;
    trades.storage_key = "trades";
    msg::gather_market_data_result market_data;
    market_data.storage_key = "market";
    market_data.fixings_storage_key = "fixings";
    const std::vector<svc::workflow_step_result> prev{
        {.name = "gather_trades", .response_json = ores::utility::codec::json::write(trades)},
        {.name = "gather_market_data",
         .response_json = ores::utility::codec::json::write(market_data)},
        {.name = "assemble_bundle", .response_json = ores::utility::codec::json::write(bundle)}};

    const auto cmd = ores::utility::codec::json::read_expected<msg::prepare_ore_package_request>(
        steps[4].build_command(json, prev));
    REQUIRE(cmd.has_value());
    CHECK(cmd->definition_id == "definition");
    CHECK(cmd->bundle_id == "bundle");
    CHECK(cmd->fixings_storage_key == "fixings");
}

namespace {

/**
 * @brief One result per step that hands a result on, so every command is built.
 *
 * The compensation of a step is built from the command that step was sent, so
 * the chain is walked the way the engine walks it. The results are the shapes
 * the steps consume and nothing more: no engine runs, and no command is
 * dispatched.
 */
std::vector<svc::workflow_step_result> results_along_the_chain() {
    msg::resolve_market_readiness_result readiness;
    readiness.success = true;
    readiness.book_ids = {"book-a"};
    msg::gather_trades_result trades;
    trades.storage_key = "trades";
    msg::gather_market_data_result market_data;
    market_data.storage_key = "market";
    market_data.fixings_storage_key = "fixings";
    msg::assemble_bundle_result bundle;
    bundle.bundle_id = "bundle";
    msg::prepare_ore_package_result package;
    package.success = true;
    package.tarball_uris = {"input.tar.gz"};
    msg::submit_compute_result submitted;
    submitted.success = true;
    submitted.batch_id = "batch";

    return {
        {.name = "resolve_market_readiness",
         .response_json = ores::utility::codec::json::write(readiness)},
        {.name = "gather_trades", .response_json = ores::utility::codec::json::write(trades)},
        {.name = "gather_market_data",
         .response_json = ores::utility::codec::json::write(market_data)},
        {.name = "assemble_bundle", .response_json = ores::utility::codec::json::write(bundle)},
        {.name = "prepare_ore_package",
         .response_json = ores::utility::codec::json::write(package)},
        {.name = "submit_compute", .response_json = ores::utility::codec::json::write(submitted)}};
}

/**
 * @brief What a step's compensation states, read from the message it writes.
 */
msg::fail_report_request compensation_of(const svc::workflow_step_def& step,
                                         const std::string& command,
                                         const std::string& failure) {
    REQUIRE(step.build_compensation);
    const auto json = step.build_compensation(command, "", failure);
    const auto req = ores::utility::codec::json::read_expected<msg::fail_report_request>(json);
    REQUIRE(req.has_value());
    return *req;
}

}

TEST_CASE("every step's compensation states the phase of the step it rolls back",
          "[workflow][reporting]") {
    const auto json = run_request("execute", "", "execute");
    const auto steps = steps_for(json);
    const auto prev = results_along_the_chain();

    // The phase each step belongs to, written out here rather than read from the
    // code under test, so a phase renamed on both sides still fails the test.
    const std::vector<std::pair<std::string, std::string>> production{
        {"resolve_market_readiness", "preprocess"},
        {"gather_trades", "preprocess"},
        {"gather_market_data", "preprocess"},
        {"assemble_bundle", "preprocess"},
        {"prepare_ore_package", "preprocess"},
        {"submit_compute", "preprocess"},
        {"collect_compute_results", "postprocess"},
        {"post_process_results", "postprocess"},
        {"finalise", "postprocess"}};

    REQUIRE(steps.size() == production.size());
    for (std::size_t i = 0; i < steps.size(); ++i) {
        CHECK(steps[i].name == production[i].first);
        const auto command = steps[i].build_command(json, prev);
        const auto req = compensation_of(steps[i], command, "the step failed");
        CHECK(req.phase_code == production[i].second);
        // The reason the run states is the failure of the step it was given, and
        // the run it names is the run's own.
        CHECK(req.error_message == "the step failed");
        CHECK(req.report_instance_id == "instance");
    }
}

TEST_CASE("a run that ignores its results states the phase of the step that refused",
          "[workflow][reporting]") {
    const auto json = run_request("execute", "", "ignore");
    const auto steps = steps_for(json);
    const auto prev = results_along_the_chain();
    const auto ignore =
        std::ranges::find(steps, "ignore_compute_results", &svc::workflow_step_def::name);
    REQUIRE(ignore != steps.end());

    const auto command = ignore->build_command(json, prev);
    const auto req = compensation_of(*ignore, command, "the step failed");
    CHECK(req.phase_code == "postprocess");
}

TEST_CASE("a run that substitutes its input states preprocessing when it refuses",
          "[workflow][reporting]") {
    const auto json = run_request("substitute", "prepared/input.tar.gz", "execute");
    const auto steps = steps_for(json);
    REQUIRE(steps.front().name == "resolve_prepared_input");

    const auto command = steps.front().build_command(json, {});
    const auto req = compensation_of(steps.front(), command, "the step failed");
    CHECK(req.phase_code == "preprocess");
}

TEST_CASE("a configuration nobody implements builds no chain", "[workflow][reporting]") {
    CHECK_THROWS_AS(steps_for(run_request("magic", "", "execute")), std::runtime_error);
    CHECK_THROWS_AS(steps_for(run_request("execute", "", "magic")), std::runtime_error);
}

TEST_CASE("substituting without naming an input fails at chain build", "[workflow][reporting]") {
    CHECK_THROWS_AS(steps_for(run_request("substitute", "", "execute")), std::runtime_error);
}

TEST_CASE("a package instance prepares the input and stops before the grid",
          "[workflow][reporting]") {
    const auto steps = steps_for(run_request("execute", "", "execute", "package"));

    CHECK(names_of(steps) == std::vector<std::string>{"resolve_market_readiness",
                                                      "gather_trades",
                                                      "gather_market_data",
                                                      "assemble_bundle",
                                                      "prepare_ore_package",
                                                      "finalise"});
}

TEST_CASE("the post-processing of a package instance changes nothing, because nothing computes",
          "[workflow][reporting]") {
    CHECK(names_of(steps_for(run_request("execute", "", "ignore", "package"))) ==
          names_of(steps_for(run_request("execute", "", "execute", "package"))));
}

TEST_CASE("a package instance runs the very steps a production instance runs",
          "[workflow][reporting]") {
    const auto package = steps_for(run_request("execute", "", "execute", "package"));
    const auto production = steps_for(run_request("execute", "", "execute", "production"));

    REQUIRE(package.size() == 6);
    REQUIRE(production.size() == 9);
    // The package steps are the first five of the production chain, and finalise: none
    // of them is a variant made for the package.
    for (std::size_t i = 0; i < 5; ++i) {
        CHECK(package[i].name == production[i].name);
        CHECK(package[i].command_subject == production[i].command_subject);
        CHECK(package[i].compensation_subject == production[i].compensation_subject);
    }
    CHECK(package[5].name == production[8].name);
}

TEST_CASE("an instance that names no kind is a production instance", "[workflow][reporting]") {
    CHECK(names_of(steps_for(run_request("execute", "", "execute", std::nullopt))) ==
          names_of(steps_for(run_request("execute", "", "execute", "production"))));
}

TEST_CASE("a report that substitutes its input has no packages to build", "[workflow][reporting]") {
    CHECK_THROWS_AS(
        steps_for(run_request("substitute", "prepared/input.tar.gz", "execute", "package")),
        std::runtime_error);
}

TEST_CASE("an instance kind nobody implements is refused before a step is dispatched",
          "[workflow][reporting]") {
    CHECK_THROWS_AS(steps_for(run_request("execute", "", "execute", "rehearsal")),
                    std::runtime_error);
}

TEST_CASE("the instance kinds this component implements are production and package",
          "[workflow][reporting]") {
    CHECK(wf::is_known_instance_kind("production"));
    CHECK(wf::is_known_instance_kind("package"));
    CHECK_FALSE(wf::is_known_instance_kind("rehearsal"));
    CHECK_FALSE(wf::is_known_instance_kind(""));
}

TEST_CASE("finalise waits for the step whose result it completes", "[workflow][reporting]") {
    // A step that waits for nothing is dispatched at once, so a finalise with no
    // dependency races the chain it exists to close: it marks the instance complete
    // while the run is still setting it running, and the state machine refuses a move
    // from pending to completed.
    const auto waits_for = [](const svc::workflow_step_def& step, const std::string& name) {
        for (const auto& consumed : step.consumes) {
            if (consumed == name)
                return true;
        }
        return false;
    };

    const auto package = steps_for(run_request("execute", "", "execute", "package"));
    REQUIRE(package.back().name == "finalise");
    CHECK(waits_for(package.back(), "prepare_ore_package"));

    const auto collected = steps_for(run_request("execute", "", "execute", "production"));
    REQUIRE(collected.back().name == "finalise");
    CHECK(waits_for(collected.back(), "post_process_results"));

    const auto ignored = steps_for(run_request("execute", "", "ignore", "production"));
    REQUIRE(ignored.back().name == "finalise");
    CHECK(waits_for(ignored.back(), "ignore_compute_results"));
}

TEST_CASE("the gather step names the trade set the previous step wrote", "[workflow][reporting]") {
    /*
     * The market data a run gathers is the data its own trades need, so the step reads the
     * manifest gather_trades left and names its trade ids. A manifest the run cannot read
     * leaves the set empty, which gathers the tenant's market data as a run that names no set
     * asks for, rather than failing a run over another step's payload.
     */
    const auto request = run_request("execute", "", "execute");
    const msg::gather_trades_result trades{.success = true,
                                           .message = "Gathered 2 trades",
                                           .trade_count = 2,
                                           .storage_key = "trades",
                                           .trade_versions = R"({"b": 3, "a": 1})"};
    const svc::workflow_step_results prev{
        {.name = "gather_trades", .response_json = ores::utility::codec::json::write(trades)}};

    auto steps = steps_for(request);
    const auto* gather = [&]() -> const svc::workflow_step_def* {
        for (const auto& step : steps)
            if (step.name == "gather_market_data")
                return &step;
        return nullptr;
    }();
    REQUIRE(gather != nullptr);

    const auto command = ores::utility::codec::json::try_read<msg::gather_market_data_request>(
        gather->build_command(request, prev));
    REQUIRE(command);
    CHECK(command->trade_ids == std::vector<std::string>{"a", "b"});

    // A manifest the step cannot read names no set rather than failing the run.
    const svc::workflow_step_results unreadable{
        {.name = "gather_trades", .response_json = R"({"trade_versions": "not json"})"}};
    const auto empty = ores::utility::codec::json::try_read<msg::gather_market_data_request>(
        gather->build_command(request, unreadable));
    REQUIRE(empty);
    CHECK(empty->trade_ids.empty());
}
