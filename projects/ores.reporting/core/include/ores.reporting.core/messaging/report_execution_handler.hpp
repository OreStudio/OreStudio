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
#ifndef ORES_REPORTING_MESSAGING_REPORT_EXECUTION_HANDLER_HPP
#define ORES_REPORTING_MESSAGING_REPORT_EXECUTION_HANDLER_HPP

#include "ores.database/domain/context.hpp"
#include "ores.logging/logger.hpp"
#include "ores.nats/domain/delivery.hpp"
#include "ores.nats/domain/message.hpp"
#include "ores.nats/service/client.hpp"
#include "ores.nats/service/nats_client.hpp"
#include "ores.reporting.api/domain/report_instance.hpp"
#include "ores.reporting.api/domain/run_phase.hpp"
#include "ores.reporting.core/export.hpp"
#include "ores.reporting.core/service/engine_log_row.hpp"
#include "ores.reporting.core/service/run_failure_message.hpp"
#include "ores.service/service/cache/run_token_cache.hpp"
#include "ores.workflow.core/service/fsm_state_map.hpp"
#include <cstddef>
#include <optional>
#include <string>
#include <vector>

namespace ores::reporting::messaging {

/**
 * @brief Workflow step handlers for report execution.
 *
 * Handles fire-and-forget commands dispatched by the workflow engine:
 *
 *  reporting.v1.ops.resolve_market_readiness — the trades the market can answer
 *  reporting.v1.ops.gather_trades           — trades in the report's scope
 *  reporting.v1.ops.gather_market_data      — the series those trades need
 *  reporting.v1.ops.assemble_bundle         — persists the gathered input
 *  reporting.v1.ops.resolve_prepared_input  — pre-processing, substituted
 *  reporting.v1.ops.collect_compute_results — post-processing
 *  reporting.v1.ops.ignore_compute_results  — post-processing, substituted
 *  reporting.v1.ops.finalise_report                — marks instance as completed
 *  reporting.v1.ops.fail_report                    — marks instance as failed (compensation)
 *
 * One durable consumer carries the whole family, so each method settles its own
 * delivery: it commits once it has recorded the step's outcome, rejects a
 * delivery that carries no step context, and on any other exit drops it
 * unsettled, which rolls it back to be retried.
 */
class ORES_REPORTING_CORE_EXPORT report_execution_handler {
private:
    inline static std::string_view logger_name =
        "ores.reporting.messaging.report_execution_handler";

    [[nodiscard]] static auto& lg() {
        using namespace ores::logging;
        static auto instance = make_logger(logger_name);
        return instance;
    }

public:
    report_execution_handler(ores::nats::service::client& nats,
                             const ores::database::context& ctx,
                             ores::nats::service::nats_client svc_nats,
                             ores::workflow::service::fsm_state_map instance_states,
                             std::string http_base_url);

    /**
     * @brief Decides which of the scope's trades the party's market can answer.
     *
     * The step runs before anything is exported, because it decides what is
     * exported: a trade whose requirements the market does not answer is left
     * out here rather than failed by the engine. It records the readiness at the
     * three grains a reader asks it at, and a run with no complete trade fails
     * here, in preprocessing, naming the causes.
     */
    void resolve_market_readiness(ores::nats::delivery delivery);
    void gather_trades(ores::nats::delivery delivery);
    void gather_market_data(ores::nats::delivery delivery);
    void assemble_bundle(ores::nats::delivery delivery);
    void collect_results(ores::nats::delivery delivery);
    void resolve_prepared_input(ores::nats::delivery delivery);
    /**
     * @brief Loads the canonical rows the run's node marshalled into the result table.
     *
     * Retrieval answers where the output is; this answers what it says. The rows
     * are read from the results location the compute result names, checked against
     * the loader's contract, and written in one statement, so a run's rows arrive
     * together or not at all.
     */
    void post_process_results(ores::nats::delivery delivery);
    void ignore_compute_results(ores::nats::delivery delivery);
    void finalise(ores::nats::delivery delivery);
    void fail(ores::nats::delivery delivery);

private:
    /**
     * @brief Marks the run failed, and writes the run's own error row.
     *
     * The phase is the part of the run the failure is of, and the caller states
     * it because the caller is the step that failed. A step that reports the
     * engine's own failure states the engine phase, even though this side of
     * the wire is what reads it.
     */
    void mark_instance_failed(const std::string& tenant_id,
                              const std::string& instance_id,
                              const std::string& error_message,
                              domain::run_phase phase);

    /**
     * @brief Tells the run's parent composite that one of its children is terminal.
     *
     * A run no composite started has no parent and nothing happens. A failure
     * here is logged and not thrown: the child's own outcome is already
     * recorded, and the composite's wait checks again on its own deadline.
     */
    void answer_parent(const std::string& tenant_id, const domain::report_instance& run);

    /**
     * @brief Reads the log rows the node wrote for one compute result.
     *
     * The node alone knows how the engine writes its log, so the service reads
     * the rows it marshalled: the run's log is the node's contract, not the
     * engine's file.
     */
    [[nodiscard]] std::vector<service::engine_log_row>
    read_run_log_rows(const std::string& tenant_id,
                      const std::string& report_instance_id,
                      const std::string& result_id);

    /**
     * @brief Reads the log rows of the trades the run's package left out.
     *
     * The package leaves out a trade whose ORE XML it cannot write and states
     * why beside itself. Most runs leave nothing out and store no such log, so
     * an absent one is not a failure.
     */
    [[nodiscard]] std::vector<service::engine_log_row>
    read_package_log_rows(const std::string& tenant_id, const std::string& report_instance_id);

    /**
     * @brief Records the log of every result of one run, in one write.
     *
     * A run is stored against its errors once, so the rows of all its results
     * are gathered here and written together. A call per result would keep only
     * the first, because the recorder knows when a run already holds its errors.
     *
     * @return What the run holds after the write, which is what a reader finds
     * in its Errors, and nothing when the write did not happen.
     */
    service::run_problems record_run_logs(const std::string& tenant_id,
                                          const std::string& report_instance_id,
                                          const std::vector<std::string>& result_ids);

    /**
     * @brief A client that carries the run's token, for calls to an owner.
     *
     * The token comes from the cache, keyed by the grant the report instance
     * recorded at admission and the run. @p renew drops the held token first,
     * which is how a caller that read =token_expired= exchanges once and
     * repeats its request.
     *
     * @return The client, or nothing when the instance holds no grant or the
     * exchange refuses; @p error then says why.
     */
    std::optional<ores::nats::service::nats_client> run_token_client(const std::string& tenant_id,
                                                                     const std::string& run_id,
                                                                     bool renew,
                                                                     std::string& error);

    /**
     * @brief The run's token, for a call to storage rather than to an owner.
     *
     * An owner is reached over the bus, where the token rides as a delegation
     * and @ref run_token_client builds the client. Storage is reached over
     * HTTP, which takes the token as a bearer, so the bearer is what this
     * answers.
     *
     * @return The token, or empty when the instance holds no grant or the
     * exchange refuses; @p error then says why.
     */
    std::string
    run_token(const std::string& tenant_id, const std::string& run_id, std::string& error);

    ores::nats::service::client& nats_;
    ores::database::context ctx_;
    ores::nats::service::nats_client svc_nats_;
    ores::service::service::cache::run_token_cache run_tokens_;
    ores::workflow::service::fsm_state_map instance_states_;
    std::string http_base_url_;
};

}

#endif
