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
#ifndef ORES_REPORTING_API_WORKFLOW_REPORT_EXECUTION_WORKFLOW_HPP
#define ORES_REPORTING_API_WORKFLOW_REPORT_EXECUTION_WORKFLOW_HPP

#include "ores.reporting.api/domain/run_phase.hpp"
#include "ores.reporting.api/messaging/report_operations_protocol.hpp"
#include "ores.utility/codec/json_codec.hpp"
#include "ores.workflow.api/service/workflow_definition.hpp"
#include "ores.workflow.api/service/workflow_registry.hpp"
#include <map>
#include <stdexcept>
#include <string>
#include <string_view>
#include <vector>

namespace ores::reporting::workflow {

// The budgets a step states belong to the engine's vocabulary, so a definition
// reads them from one place rather than inventing its own numbers.
using ores::workflow::service::data_step_timeout;
using ores::workflow::service::write_step_timeout;

/**
 * @brief The budget for a step that waits on the compute grid.
 *
 * A pricing run is the tenant's own work and takes as long as it takes: a
 * large portfolio on a small grid is hours, not minutes. The hour here is a
 * deadline for a grid that has gone, not a target for how fast a run should
 * be; a deployment whose runs are longer states its own.
 */
inline constexpr std::chrono::seconds compute_step_timeout{3600};

/**
 * @brief The workflow type that executes a report, and the only one that knows the kinds.
 */
constexpr std::string_view report_execution_workflow_type = "report_execution_workflow";

/**
 * @brief The run configuration codes a report definition states.
 *
 * Pre-processing either generates the engine's input or resolves a prepared
 * archive the definition names. Post-processing either ingests the engine's
 * results or records only that they were produced. The codes are stated here
 * because the trigger validates them and the chain builder reads them.
 */
constexpr std::string_view pre_processing_execute = "execute";
constexpr std::string_view pre_processing_substitute = "substitute";
constexpr std::string_view post_processing_execute = "execute";
constexpr std::string_view post_processing_ignore = "ignore";

/**
 * @brief The kinds of report instance.
 *
 * A production instance prepares the engine's input, computes it on the grid and records
 * the results. A package instance prepares the input and stops, so the packages the grid
 * would receive can be inspected and run locally. The codes are the rows of the report
 * instance kinds lookup.
 */
constexpr std::string_view instance_kind_production = "production";
constexpr std::string_view instance_kind_package = "package";

/**
 * @brief Whether @p value names a kind of report instance this component implements.
 */
[[nodiscard]] constexpr bool is_known_instance_kind(std::string_view value) {
    return value == instance_kind_production || value == instance_kind_package;
}

/**
 * @brief Whether @p value names a pre-processing behaviour this component implements.
 */
[[nodiscard]] constexpr bool is_known_pre_processing(std::string_view value) {
    return value == pre_processing_execute || value == pre_processing_substitute;
}

/**
 * @brief Whether @p value names a post-processing behaviour this component implements.
 */
[[nodiscard]] constexpr bool is_known_post_processing(std::string_view value) {
    return value == post_processing_execute || value == post_processing_ignore;
}

namespace detail {

using ores::workflow::service::find_step_result;
using ores::workflow::service::workflow_step_def;
using ores::workflow::service::workflow_step_results;

/**
 * @brief The payload of the named step, read as @p Result.
 *
 * A consumer that cannot find what it consumes, or cannot read it, stops the
 * run. Falling back to an empty field would hand the next phase a command that
 * looks well formed and is not.
 */
template <typename Result>
[[nodiscard]] inline Result require_step_result(const workflow_step_results& results,
                                                std::string_view step_name,
                                                std::string_view consumer) {
    const auto* json = find_step_result(results, step_name);
    if (!json)
        throw std::runtime_error(std::string(consumer) + ": the step '" + std::string(step_name) +
                                 "' has produced no result");
    auto parsed = ores::utility::codec::json::try_read<Result>(*json);
    if (!parsed)
        throw std::runtime_error(std::string(consumer) + ": cannot read the result of step '" +
                                 std::string(step_name) + "'");
    return *parsed;
}

/**
 * @brief The trade ids the named step wrote, read from its manifest.
 *
 * The gather step leaves the trades in object storage and travels only the
 * manifest of versions keyed by trade id, so the set a later step names is that
 * manifest's keys. A manifest the run cannot read leaves the set empty, which
 * gathers the tenant's market data as a run that names no set does, rather than
 * failing a run over a manifest this step does not own.
 */
[[nodiscard]] inline std::vector<std::string> trade_ids_of(const workflow_step_results& results,
                                                           std::string_view step_name) {
    std::vector<std::string> out;
    const auto* json = find_step_result(results, step_name);
    if (!json)
        return out;
    auto trades =
        ores::utility::codec::json::try_read<ores::reporting::messaging::gather_trades_result>(
            *json);
    if (!trades || trades->trade_versions.empty())
        return out;
    auto manifest =
        ores::utility::codec::json::try_read<std::map<std::string, int>>(trades->trade_versions);
    if (!manifest)
        return out;
    out.reserve(manifest->size());
    for (const auto& [id, version] : *manifest)
        out.push_back(id);
    return out;
}

/**
 * @brief The run's request, or a loud failure.
 */
[[nodiscard]] inline ores::reporting::messaging::report_execution_request
require_run_request(const std::string& request_json, std::string_view consumer) {
    auto req =
        ores::utility::codec::json::try_read<ores::reporting::messaging::report_execution_request>(
            request_json);
    if (!req)
        throw std::runtime_error(std::string(consumer) +
                                 ": cannot read the run's report_execution_request");
    return *req;
}

/**
 * @brief The compensation every step of this workflow shares: fail the report.
 *
 * The report reads the error of the step that failed, not of the step being
 * rolled back, because the first compensation to run sets the report's message.
 *
 * The phase is the one the step being rolled back belongs to, and it is the
 * closest phase the platform can state here: the engine compensates the steps
 * that completed and never the step that failed, so the phase of the failure
 * travels on the failing step's own error row. This one answers a run whose
 * step stopped without a word.
 */
template <typename Command>
[[nodiscard]] inline std::string fail_report_from(const std::string& cmd_json,
                                                  std::string_view error_message,
                                                  domain::run_phase phase) {
    using namespace ores::reporting::messaging;
    auto cmd = ores::utility::codec::json::try_read<Command>(cmd_json);
    if (!cmd)
        return "{}";
    return ores::utility::codec::json::write(
        fail_report_request{.phase_code = std::string(domain::to_code(phase)),
                            .report_instance_id = cmd->report_instance_id,
                            .tenant_id = cmd->tenant_id,
                            .correlation_id = cmd->correlation_id,
                            .error_message = std::string(error_message)});
}

/**
 * @brief The step that decides what the run may value, and comes before anything is written.
 */
[[nodiscard]] inline workflow_step_def make_resolve_market_readiness() {
    using namespace ores::reporting::messaging;
    workflow_step_def s;
    s.name = "resolve_market_readiness";
    s.description = "Decide which trades the market can answer, and record the cause for the rest.";
    s.command_subject = std::string(resolve_market_readiness_request::nats_subject);
    s.timeout = data_step_timeout;
    s.compensation_subject = std::string(fail_report_request::nats_subject);

    s.build_command = [](const std::string& request_json,
                         const workflow_step_results&) -> std::string {
        const auto req = require_run_request(request_json, "resolve_market_readiness");
        return ores::utility::codec::json::write(
            resolve_market_readiness_request{.report_instance_id = req.report_instance_id,
                                             .definition_id = req.definition_id,
                                             .tenant_id = req.tenant_id,
                                             .correlation_id = req.correlation_id});
    };

    s.build_compensation = [](const std::string& cmd_json,
                              const std::string&,
                              const std::string& failure) -> std::string {
        return fail_report_from<resolve_market_readiness_request>(
            cmd_json, failure, domain::run_phase::preprocess);
    };

    return s;
}

[[nodiscard]] inline workflow_step_def make_gather_trades() {
    using namespace ores::reporting::messaging;
    workflow_step_def s;
    s.name = "gather_trades";
    s.description = "Fetch the trades the market answered, from the report's book scope.";
    s.command_subject = std::string(gather_trades_request::nats_subject);
    s.timeout = data_step_timeout;
    s.compensation_subject = std::string(fail_report_request::nats_subject);
    // What the run writes is what the readiness step decided, so this step reads it.
    s.consumes = {"resolve_market_readiness"};

    s.build_command = [](const std::string& request_json,
                         const workflow_step_results& prev) -> std::string {
        const auto req = require_run_request(request_json, "gather_trades");
        const auto readiness = require_step_result<resolve_market_readiness_result>(
            prev, "resolve_market_readiness", "gather_trades");
        return ores::utility::codec::json::write(
            gather_trades_request{.report_instance_id = req.report_instance_id,
                                  .definition_id = req.definition_id,
                                  .tenant_id = req.tenant_id,
                                  .correlation_id = req.correlation_id,
                                  .book_ids = readiness.book_ids,
                                  .trade_ids = readiness.trade_ids});
    };

    s.build_compensation = [](const std::string& cmd_json,
                              const std::string&,
                              const std::string& failure) -> std::string {
        return fail_report_from<gather_trades_request>(
            cmd_json, failure, domain::run_phase::preprocess);
    };

    return s;
}

[[nodiscard]] inline workflow_step_def make_gather_market_data() {
    using namespace ores::reporting::messaging;
    workflow_step_def s;
    s.name = "gather_market_data";
    s.description = "Fetch market data (price series) for the report period.";
    s.command_subject = std::string(gather_market_data_request::nats_subject);
    s.timeout = data_step_timeout;
    s.compensation_subject = std::string(fail_report_request::nats_subject);
    // The market data a run gathers is the data its own trades need, so this step reads the
    // trade set the previous one wrote rather than the whole tenant's market.
    s.consumes = {"gather_trades"};

    s.build_command = [](const std::string& request_json,
                         const workflow_step_results& prev) -> std::string {
        const auto req = require_run_request(request_json, "gather_market_data");
        return ores::utility::codec::json::write(
            gather_market_data_request{.report_instance_id = req.report_instance_id,
                                       .definition_id = req.definition_id,
                                       .tenant_id = req.tenant_id,
                                       .correlation_id = req.correlation_id,
                                       .trade_ids = trade_ids_of(prev, "gather_trades")});
    };

    s.build_compensation = [](const std::string& cmd_json,
                              const std::string&,
                              const std::string& failure) -> std::string {
        return fail_report_from<gather_market_data_request>(
            cmd_json, failure, domain::run_phase::preprocess);
    };

    return s;
}

[[nodiscard]] inline workflow_step_def make_assemble_bundle() {
    using namespace ores::reporting::messaging;
    workflow_step_def s;
    s.name = "assemble_bundle";
    s.description = "Assemble aggregated input data bundle from trades and market data.";
    s.command_subject = std::string(assemble_bundle_request::nats_subject);
    s.timeout = data_step_timeout;
    s.compensation_subject = std::string(fail_report_request::nats_subject);
    s.consumes = {"gather_trades", "gather_market_data"};

    s.build_command = [](const std::string& request_json,
                         const workflow_step_results& prev) -> std::string {
        const auto req = require_run_request(request_json, "assemble_bundle");
        const auto trades =
            require_step_result<gather_trades_result>(prev, "gather_trades", "assemble_bundle");
        const auto market_data = require_step_result<gather_market_data_result>(
            prev, "gather_market_data", "assemble_bundle");

        return ores::utility::codec::json::write(
            assemble_bundle_request{.report_instance_id = req.report_instance_id,
                                    .definition_id = req.definition_id,
                                    .tenant_id = req.tenant_id,
                                    .correlation_id = req.correlation_id,
                                    .trades_storage_key = trades.storage_key,
                                    .market_data_storage_key = market_data.storage_key,
                                    .fixings_storage_key = market_data.fixings_storage_key,
                                    .trade_count = trades.trade_count,
                                    .trade_versions = trades.trade_versions,
                                    .series_count = market_data.series_count,
                                    .series_ids = market_data.series_ids});
    };

    s.build_compensation = [](const std::string& cmd_json,
                              const std::string&,
                              const std::string& failure) -> std::string {
        return fail_report_from<assemble_bundle_request>(
            cmd_json, failure, domain::run_phase::preprocess);
    };

    return s;
}

[[nodiscard]] inline workflow_step_def make_resolve_prepared_input() {
    using namespace ores::reporting::messaging;
    workflow_step_def s;
    s.name = "resolve_prepared_input";
    s.description = "Resolve the prepared input archive the run configuration names.";
    s.command_subject = std::string(resolve_prepared_input_request::nats_subject);
    s.timeout = data_step_timeout;
    s.compensation_subject = std::string(fail_report_request::nats_subject);

    s.build_command = [](const std::string& request_json,
                         const workflow_step_results&) -> std::string {
        const auto req = require_run_request(request_json, "resolve_prepared_input");
        return ores::utility::codec::json::write(
            resolve_prepared_input_request{.report_instance_id = req.report_instance_id,
                                           .tenant_id = req.tenant_id,
                                           .correlation_id = req.correlation_id,
                                           .prepared_input_key = req.prepared_input_key});
    };

    s.build_compensation = [](const std::string& cmd_json,
                              const std::string&,
                              const std::string& failure) -> std::string {
        return fail_report_from<resolve_prepared_input_request>(
            cmd_json, failure, domain::run_phase::preprocess);
    };

    return s;
}

[[nodiscard]] inline workflow_step_def make_prepare_ore_package() {
    using namespace ores::reporting::messaging;
    workflow_step_def s;
    s.name = "prepare_ore_package";
    s.description =
        "Package the run document, its configuration, trades and market data for compute.";
    s.command_subject = std::string(prepare_ore_package_request::nats_subject);
    s.timeout = data_step_timeout;
    s.compensation_subject = std::string(fail_report_request::nats_subject);
    s.consumes = {"assemble_bundle", "gather_trades", "gather_market_data"};

    s.build_command = [](const std::string& request_json,
                         const workflow_step_results& prev) -> std::string {
        const auto req = require_run_request(request_json, "prepare_ore_package");
        const auto bundle = require_step_result<assemble_bundle_result>(
            prev, "assemble_bundle", "prepare_ore_package");
        const auto trades =
            require_step_result<gather_trades_result>(prev, "gather_trades", "prepare_ore_package");
        const auto market_data = require_step_result<gather_market_data_result>(
            prev, "gather_market_data", "prepare_ore_package");

        return ores::utility::codec::json::write(
            prepare_ore_package_request{.report_instance_id = req.report_instance_id,
                                        .definition_id = req.definition_id,
                                        .bundle_id = bundle.bundle_id,
                                        .tenant_id = req.tenant_id,
                                        .party_id = req.party_id,
                                        .run_grant_id = req.run_grant_id,
                                        .correlation_id = req.correlation_id,
                                        .trades_storage_key = trades.storage_key,
                                        .market_data_storage_key = market_data.storage_key,
                                        .fixings_storage_key = market_data.fixings_storage_key,
                                        .device = req.device});
    };

    s.build_compensation = [](const std::string& cmd_json,
                              const std::string&,
                              const std::string& failure) -> std::string {
        return fail_report_from<prepare_ore_package_request>(
            cmd_json, failure, domain::run_phase::preprocess);
    };

    return s;
}

/**
 * @brief Submission, reading whichever step filled the pre-processing role.
 */
[[nodiscard]] inline workflow_step_def make_submit_compute(std::string input_step) {
    using namespace ores::reporting::messaging;
    workflow_step_def s;
    s.name = "submit_compute";
    s.description = "Submit ORE packages to the compute grid for pricing.";
    s.command_subject = std::string(submit_compute_request::nats_subject);
    s.timeout = compute_step_timeout;
    s.compensation_subject = std::string(fail_report_request::nats_subject);
    s.consumes = {input_step};

    s.build_command =
        [input_step = std::move(input_step)](const std::string& request_json,
                                             const workflow_step_results& prev) -> std::string {
        const auto req = require_run_request(request_json, "submit_compute");
        const auto input =
            require_step_result<prepare_ore_package_result>(prev, input_step, "submit_compute");

        return ores::utility::codec::json::write(
            submit_compute_request{.report_instance_id = req.report_instance_id,
                                   .tenant_id = req.tenant_id,
                                   .party_id = req.party_id,
                                   .run_grant_id = req.run_grant_id,
                                   .correlation_id = req.correlation_id,
                                   .tarball_uris = input.tarball_uris,
                                   .app_version_id = req.app_version_id,
                                   .device = req.device});
    };

    s.build_compensation = [](const std::string& cmd_json,
                              const std::string&,
                              const std::string& failure) -> std::string {
        return fail_report_from<submit_compute_request>(
            cmd_json, failure, domain::run_phase::preprocess);
    };

    return s;
}

[[nodiscard]] inline workflow_step_def make_collect_compute_results() {
    using namespace ores::reporting::messaging;
    workflow_step_def s;
    s.name = "collect_compute_results";
    s.description = "Collect and aggregate compute grid results.";
    s.command_subject = std::string(collect_compute_results_request::nats_subject);
    s.timeout = compute_step_timeout;
    s.compensation_subject = std::string(fail_report_request::nats_subject);
    s.consumes = {"submit_compute"};

    s.build_command = [](const std::string& request_json,
                         const workflow_step_results& prev) -> std::string {
        const auto req = require_run_request(request_json, "collect_compute_results");
        const auto submitted = require_step_result<submit_compute_result>(
            prev, "submit_compute", "collect_compute_results");

        return ores::utility::codec::json::write(
            collect_compute_results_request{.report_instance_id = req.report_instance_id,
                                            .tenant_id = req.tenant_id,
                                            .correlation_id = req.correlation_id,
                                            .batch_id = submitted.batch_id});
    };

    s.build_compensation = [](const std::string& cmd_json,
                              const std::string&,
                              const std::string& failure) -> std::string {
        return fail_report_from<collect_compute_results_request>(
            cmd_json, failure, domain::run_phase::postprocess);
    };

    return s;
}

/**
 * @brief Post-processing: the rows the node marshalled are loaded.
 *
 * Retrieval fetched the archive and answered where the run's output is; this
 * step answers what the run says, by reading the canonical rows and writing
 * them to the result table in one statement.
 */
[[nodiscard]] inline workflow_step_def make_post_process_results() {
    using namespace ores::reporting::messaging;
    workflow_step_def s;
    s.name = "post_process_results";
    s.description = "Load the run's canonical rows into the result table.";
    s.command_subject = std::string(post_process_results_request::nats_subject);
    s.timeout = compute_step_timeout;
    s.compensation_subject = std::string(fail_report_request::nats_subject);
    // The batch is named by the submission, which is what the rows are about.
    s.consumes = {"submit_compute"};

    s.build_command = [](const std::string& request_json,
                         const workflow_step_results& prev) -> std::string {
        const auto req = require_run_request(request_json, "post_process_results");
        const auto submitted = require_step_result<submit_compute_result>(
            prev, "submit_compute", "post_process_results");

        return ores::utility::codec::json::write(
            post_process_results_request{.report_instance_id = req.report_instance_id,
                                         .tenant_id = req.tenant_id,
                                         .correlation_id = req.correlation_id,
                                         .batch_id = submitted.batch_id,
                                         .skipped_families = req.skipped_families.value_or("")});
    };

    s.build_compensation = [](const std::string& cmd_json,
                              const std::string&,
                              const std::string& failure) -> std::string {
        return fail_report_from<post_process_results_request>(
            cmd_json, failure, domain::run_phase::postprocess);
    };

    return s;
}

/**
 * @brief Post-processing, substituted: the batch is named and not read.
 */
[[nodiscard]] inline workflow_step_def make_ignore_compute_results() {
    using namespace ores::reporting::messaging;
    workflow_step_def s;
    s.name = "ignore_compute_results";
    s.description = "Record the compute batch and leave its results unread.";
    s.command_subject = std::string(ignore_compute_results_request::nats_subject);
    s.timeout = data_step_timeout;
    s.compensation_subject = std::string(fail_report_request::nats_subject);
    s.consumes = {"submit_compute"};

    s.build_command = [](const std::string& request_json,
                         const workflow_step_results& prev) -> std::string {
        const auto req = require_run_request(request_json, "ignore_compute_results");
        const auto submitted = require_step_result<submit_compute_result>(
            prev, "submit_compute", "ignore_compute_results");

        return ores::utility::codec::json::write(
            ignore_compute_results_request{.report_instance_id = req.report_instance_id,
                                           .tenant_id = req.tenant_id,
                                           .correlation_id = req.correlation_id,
                                           .batch_id = submitted.batch_id});
    };

    s.build_compensation = [](const std::string& cmd_json,
                              const std::string&,
                              const std::string& failure) -> std::string {
        return fail_report_from<ignore_compute_results_request>(
            cmd_json, failure, domain::run_phase::postprocess);
    };

    return s;
}

/**
 * @brief The step that completes a run.
 *
 * It waits for the step whose completion is the run's result. A step with
 * nothing to wait for is dispatched at once, so a finalise that declares no
 * dependency races the chain it exists to close, and can mark the instance
 * complete while the run is still setting it running.
 */
[[nodiscard]] inline workflow_step_def make_finalise(std::string previous_step) {
    using namespace ores::reporting::messaging;
    workflow_step_def s;
    s.name = "finalise";
    s.description = "Mark the report instance as completed.";
    s.command_subject = std::string(finalise_report_request::nats_subject);
    s.timeout = data_step_timeout;
    s.compensation_subject = std::string(fail_report_request::nats_subject);
    s.consumes = {std::move(previous_step)};

    s.build_command = [](const std::string& request_json,
                         const workflow_step_results&) -> std::string {
        const auto req = require_run_request(request_json, "finalise");
        return ores::utility::codec::json::write(
            finalise_report_request{.report_instance_id = req.report_instance_id,
                                    .tenant_id = req.tenant_id,
                                    .correlation_id = req.correlation_id});
    };

    s.build_compensation = [](const std::string& cmd_json,
                              const std::string&,
                              const std::string& failure) -> std::string {
        return fail_report_from<finalise_report_request>(
            cmd_json, failure, domain::run_phase::postprocess);
    };

    return s;
}

} // namespace detail

/**
 * @brief The chain a report execution runs, as a pure function of its request.
 *
 * The chain is a pure function of the run configuration carried in the start
 * message, because the engine rebuilds it on every dispatch and on recovery.
 * A run that executes every phase is: resolve_market_readiness, gather_trades,
 * gather_market_data, assemble_bundle, prepare_ore_package, submit_compute,
 * collect_compute_results, post_process_results, finalise. The first step
 * decides which of the scope's trades the market can answer, so everything after
 * it gathers what it decided. A package instance runs the first five and
 * finalise, and never reaches the grid. A run that substitutes pre-processing
 * replaces those five with resolve_prepared_input; one that ignores results
 * replaces collect_compute_results and post_process_results with
 * ignore_compute_results.
 *
 * A composite that launches the run reads the same chain to budget its wait.
 *
 * Compensation: fail_report marks the instance as failed on any step failure.
 */
[[nodiscard]] inline std::vector<ores::workflow::service::workflow_step_def>
build_report_execution_steps(const ores::reporting::messaging::report_execution_request& req) {
    using ores::workflow::service::workflow_step_def;
    std::vector<workflow_step_def> steps;

    std::string input_step;
    if (req.pre_processing == pre_processing_substitute) {
        // The substitute resolves an archive the definition names, so a run
        // that names none has no chain to build. Refusing here fails the run
        // before a step is dispatched rather than at the step that needs it.
        if (req.prepared_input_key.empty())
            throw std::runtime_error("report_execution_workflow: pre-processing is "
                                     "substituted but no prepared input is named");
        input_step = "resolve_prepared_input";
        steps.push_back(detail::make_resolve_prepared_input());
    } else if (req.pre_processing == pre_processing_execute) {
        input_step = "prepare_ore_package";
        steps.push_back(detail::make_resolve_market_readiness());
        steps.push_back(detail::make_gather_trades());
        steps.push_back(detail::make_gather_market_data());
        steps.push_back(detail::make_assemble_bundle());
        steps.push_back(detail::make_prepare_ore_package());
    } else {
        throw std::runtime_error("report_execution_workflow: unknown pre-processing '" +
                                 req.pre_processing + "'");
    }

    // A package instance stops once the input is prepared: the packages are what it
    // is for, and the grid never sees the run.
    const auto kind = req.kind.value_or(std::string(instance_kind_production));
    if (!is_known_instance_kind(kind))
        throw std::runtime_error("report_execution_workflow: unknown instance kind '" + kind + "'");
    if (kind == instance_kind_package) {
        if (req.pre_processing != pre_processing_execute)
            throw std::runtime_error(
                "report_execution_workflow: a report that substitutes its input has no "
                "packages to build, because the archive it names is its package");
        steps.push_back(detail::make_finalise(std::move(input_step)));
        return steps;
    }

    steps.push_back(detail::make_submit_compute(std::move(input_step)));

    std::string results_step;
    if (req.post_processing == post_processing_ignore) {
        results_step = "ignore_compute_results";
        steps.push_back(detail::make_ignore_compute_results());
    } else if (req.post_processing == post_processing_execute) {
        results_step = "post_process_results";
        steps.push_back(detail::make_collect_compute_results());
        steps.push_back(detail::make_post_process_results());
    } else {
        throw std::runtime_error("report_execution_workflow: unknown post-processing '" +
                                 req.post_processing + "'");
    }

    steps.push_back(detail::make_finalise(std::move(results_step)));
    return steps;
}

/**
 * @brief The sum of the deadlines of a chain's steps.
 *
 * The steps of a chain run one after another, so the longest a chain can take
 * before one of its own deadlines fails it is the sum of them all.
 */
[[nodiscard]] inline std::chrono::seconds
chain_budget(const std::vector<ores::workflow::service::workflow_step_def>& steps) {
    std::chrono::seconds total{0};
    for (const auto& step : steps)
        total += step.timeout;
    return total;
}

/**
 * @brief Registers the report_execution_workflow definition.
 */
inline void
register_report_execution_workflow(ores::workflow::service::workflow_registry& registry) {

    using namespace ores::workflow::service;

    workflow_definition def;
    def.type_name = std::string(report_execution_workflow_type);
    def.description = "Executes a risk report end-to-end: prepares the engine's input, "
                      "submits it to the compute grid, records the results, and finalises "
                      "the report.";

    def.build_steps = [](const std::string& request_json,
                         const std::string& /*tenant_id*/,
                         const std::string& /*correlation_id*/) -> std::vector<workflow_step_def> {
        return build_report_execution_steps(
            detail::require_run_request(request_json, "build_steps"));
    };

    registry.register_definition(std::move(def));
}

}

#endif
