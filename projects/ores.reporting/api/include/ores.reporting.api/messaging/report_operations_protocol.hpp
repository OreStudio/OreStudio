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
/**
 * AUTO-GENERATED FILE - DO NOT EDIT MANUALLY
 * Template: cpp_protocol.hpp.mustache
 * To modify, update the template and regenerate.
 */
#ifndef ORES_REPORTING_API_MESSAGING_REPORT_OPERATIONS_PROTOCOL_HPP
#define ORES_REPORTING_API_MESSAGING_REPORT_OPERATIONS_PROTOCOL_HPP

#include "ores.reporting.api/domain/cut.hpp"
#include "ores.reporting.api/domain/cut_approval_detail.hpp"
#include "ores.reporting.api/domain/cut_gap.hpp"
#include "ores.reporting.api/domain/cut_kind.hpp"
#include "ores.reporting.api/export.hpp"
#include "ores.utility/codec/wire_fields.hpp"
#include "ores.utility/codec/wire_traits_fwd.hpp"
#include "ores.utility/domain/protocol.hpp"
#include <boost/uuid/uuid.hpp>
#include <cstddef>
#include <cstdint>
#include <optional>
#include <span>
#include <string>
#include <string_view>
#include <tuple>
#include <vector>

namespace ores::reporting::messaging {

struct trigger_report_instance_request {
    using response_type = struct trigger_report_instance_response;
    static constexpr std::string_view nats_subject = "reporting.v1.ops.trigger_report_instance";
    /**
     * @brief Whether the caller must have established a session first.
     *
     * An operation that produces the session cannot present one, so a client
     * reads this rather than assuming every call carries a token.
     */
    static constexpr bool requires_session = true;
    boost::uuids::uuid report_definition_id;
    boost::uuids::uuid tenant_id;
    std::int64_t job_instance_id = 0;
    std::string kind = "production";
    std::string covered_date = "";
    std::string scope_code = "";
    std::string business_centre_code = "";
    std::string app_version_id = "";
    std::string parent_instance_id = "";
    std::string member_role = "";
    std::string cut_id = "";
    std::string device = "";

    friend bool operator==(const trigger_report_instance_request&,
                           const trigger_report_instance_request&) = default;
};

struct trigger_report_instance_response {
    ores::utility::domain::result result;
    std::string report_instance_id;

    friend bool operator==(const trigger_report_instance_response&,
                           const trigger_report_instance_response&) = default;
};

/**
 * @brief Reads one run's health word and the state it was derived from.
 *
 * The run is named rather than scoped to the caller's party: the answer is
 * scoped by row-level security on the tables, as the web's read of the same
 * runs is.
 */
struct get_run_health_request {
    using response_type = struct get_run_health_response;
    static constexpr std::string_view nats_subject = "reporting.v1.ops.get_run_health";
    /**
     * @brief Whether the caller must have established a session first.
     *
     * An operation that produces the session cannot present one, so a client
     * reads this rather than assuming every call carries a token.
     */
    static constexpr bool requires_session = true;
    /** @brief The run to state the health of. */
    boost::uuids::uuid report_instance_id;

    friend bool operator==(const get_run_health_request&, const get_run_health_request&) = default;
};

struct get_run_health_response {
    ores::utility::domain::result result;
    /**
     * @brief The name of the run's lifecycle state, as the store holds it.
     *
     * Empty when the run has no state, or when the session cannot read the
     * state. The word is then empty too, so a caller is told what the word was
     * derived from rather than left guessing.
     */
    std::string state_name;
    /**
     * @brief One of =failed=, =completed with errors=, =running= or
     * =completed clean=, or empty when the state has no word.
     *
     * =never run= is not a word here: a run that never started has no run to
     * ask about.
     */
    std::string health;

    friend bool operator==(const get_run_health_response&,
                           const get_run_health_response&) = default;
};

/**
 * @brief Records the date a run priced at, and why it moved when it did.
 *
 * The packaging step is the only place that knows both dates: the run document
 * asks for one, and the gathered market data carries another. The step states
 * the date it used on the run itself, so the screen that shows the run can say
 * which date it priced at without parsing a message. The run is named rather
 * than scoped to the caller's party: the write is scoped by row-level security
 * on the table, as the run reads are.
 */
struct record_run_pricing_request {
    using response_type = struct record_run_pricing_response;
    static constexpr std::string_view nats_subject = "reporting.v1.ops.record_run_pricing";
    /**
     * @brief Whether the caller must have established a session first.
     *
     * An operation that produces the session cannot present one, so a client
     * reads this rather than assuming every call carries a token.
     */
    static constexpr bool requires_session = true;
    /** @brief The run the date was priced for. */
    boost::uuids::uuid report_instance_id;
    /**
     * @brief The date the run priced at, as an ISO 8601 date (YYYY-MM-DD).
     *
     * A date and not a timestamp: the engine prices one day, and the time of
     * day the packaging step ran is not part of the answer.
     */
    std::string priced_at;
    /**
     * @brief Why the run priced at that date, in the step's own words.
     *
     * Empty when the run priced at the date it asked for.
     */
    std::string price_note;

    friend bool operator==(const record_run_pricing_request&,
                           const record_run_pricing_request&) = default;
};

struct record_run_pricing_response {
    ores::utility::domain::result result;

    friend bool operator==(const record_run_pricing_response&,
                           const record_run_pricing_response&) = default;
};

struct schedule_report_definitions_request {
    using response_type = struct schedule_report_definitions_response;
    static constexpr std::string_view nats_subject = "reporting.v1.ops.schedule_report_definitions";
    /**
     * @brief Whether the caller must have established a session first.
     *
     * An operation that produces the session cannot present one, so a client
     * reads this rather than assuming every call carries a token.
     */
    static constexpr bool requires_session = true;
    std::vector<std::string> ids;
    std::string schedule_expression;

    friend bool operator==(const schedule_report_definitions_request&,
                           const schedule_report_definitions_request&) = default;
};

struct schedule_report_definitions_response {
    bool success = false;
    std::string message;
    int scheduled_count = 0;
    std::vector<std::string> failed_ids;

    friend bool operator==(const schedule_report_definitions_response&,
                           const schedule_report_definitions_response&) = default;
};

struct unschedule_report_definitions_request {
    using response_type = struct unschedule_report_definitions_response;
    static constexpr std::string_view nats_subject =
        "reporting.v1.ops.unschedule_report_definitions";
    /**
     * @brief Whether the caller must have established a session first.
     *
     * An operation that produces the session cannot present one, so a client
     * reads this rather than assuming every call carries a token.
     */
    static constexpr bool requires_session = true;
    std::vector<std::string> ids;

    friend bool operator==(const unschedule_report_definitions_request&,
                           const unschedule_report_definitions_request&) = default;
};

struct unschedule_report_definitions_response {
    bool success = false;
    std::string message;
    int unscheduled_count = 0;
    std::vector<std::string> failed_ids;

    friend bool operator==(const unschedule_report_definitions_response&,
                           const unschedule_report_definitions_response&) = default;
};

/**
 * @brief The workflow step that publishes a DQ-cleared report definitions bundle.
 *
 * A trigger rather than a request: the DQ publisher sends it and reads no
 * reply, so it states a subject and no response. Its body is the DQ artefact
 * the server-side function knows how to expand, which is why it declares no
 * fields. It is declared here, and referenced rather than spelled out, because
 * the SQL function name the handler derives from it depends on the spelling.
 */
struct publish_report_definitions_from_dq_request {
    static constexpr std::string_view nats_subject =
        "reporting.v1.ops.publish_report_definitions_from_dq";
    /**
     * @brief Whether the caller must have established a session first.
     *
     * An operation that produces the session cannot present one, so a client
     * reads this rather than assuming every call carries a token.
     */
    static constexpr bool requires_session = true;

    friend bool operator==(const publish_report_definitions_from_dq_request&,
                           const publish_report_definitions_from_dq_request&) = default;
};

/**
 * @brief The workflow step that publishes a DQ-cleared risk report configs bundle.
 *
 * The same trigger shape as publish_report_definitions_from_dq_request, and
 * declared the same way: the SQL function name the handler derives from the
 * subject depends on the spelling.
 */
struct publish_risk_report_configs_from_dq_request {
    static constexpr std::string_view nats_subject =
        "reporting.v1.ops.publish_risk_report_configs_from_dq";
    /**
     * @brief Whether the caller must have established a session first.
     *
     * An operation that produces the session cannot present one, so a client
     * reads this rather than assuming every call carries a token.
     */
    static constexpr bool requires_session = true;

    friend bool operator==(const publish_risk_report_configs_from_dq_request&,
                           const publish_risk_report_configs_from_dq_request&) = default;
};

/**
 * @brief The workflow step that publishes a DQ-cleared engine settings bundle.
 *
 * The same trigger shape as publish_risk_report_configs_from_dq_request, and
 * declared the same way: the SQL function name the handler derives from the
 * subject depends on the spelling.
 */
struct publish_engine_settings_from_dq_request {
    static constexpr std::string_view nats_subject =
        "reporting.v1.ops.publish_engine_settings_from_dq";
    /**
     * @brief Whether the caller must have established a session first.
     *
     * An operation that produces the session cannot present one, so a client
     * reads this rather than assuming every call carries a token.
     */
    static constexpr bool requires_session = true;

    friend bool operator==(const publish_engine_settings_from_dq_request&,
                           const publish_engine_settings_from_dq_request&) = default;
};

/**
 * @brief Asks the run to decide which trades its market can answer.
 *
 * The decision is preprocessing and it comes first, because everything after it
 * gathers what it decided: a trade the market cannot answer never reaches the
 * engine, so there is no case for exporting it and leaving it out later.
 */
struct resolve_market_readiness_request {
    using response_type = struct resolve_market_readiness_result;
    static constexpr std::string_view nats_subject = "reporting.v1.ops.resolve_market_readiness";
    /**
     * @brief Whether the caller must have established a session first.
     *
     * An operation that produces the session cannot present one, so a client
     * reads this rather than assuming every call carries a token.
     */
    static constexpr bool requires_session = true;
    std::string report_instance_id;
    std::string definition_id;
    std::string tenant_id;
    std::string correlation_id;

    friend bool operator==(const resolve_market_readiness_request&,
                           const resolve_market_readiness_request&) = default;
};

struct resolve_market_readiness_result {
    bool success = false;
    /**
     * @brief What the run states about its readiness, in one sentence.
     *
     * A run with no complete trade never reaches the next step, so this sentence is
     * the account of what it lacked, and it names the causes rather than a count.
     */
    std::string message;
    /**
     * @brief The books the run's scope resolved to.
     *
     * The step that gathers the trades reads them, so the scope is resolved once and
     * every later step gathers the same set.
     */
    std::vector<std::string> book_ids;
    /**
     * @brief The trades the market answered in full, which are the ones to export.
     */
    std::vector<std::string> trade_ids;
    /**
     * @brief How many trades the scope holds.
     */
    int booked_count = 0;
    /**
     * @brief How many of them the market answered in full.
     */
    int complete_count = 0;
    /**
     * @brief How many the run leaves out. The counts partition the population.
     */
    int excluded_count = 0;

    friend bool operator==(const resolve_market_readiness_result&,
                           const resolve_market_readiness_result&) = default;
};

struct gather_trades_request {
    using response_type = struct gather_trades_result;
    static constexpr std::string_view nats_subject = "reporting.v1.ops.gather_trades";
    /**
     * @brief Whether the caller must have established a session first.
     *
     * An operation that produces the session cannot present one, so a client
     * reads this rather than assuming every call carries a token.
     */
    static constexpr bool requires_session = true;
    std::string report_instance_id;
    std::string definition_id;
    std::string tenant_id;
    std::string correlation_id;
    /**
     * @brief The books the run's scope resolved to, read from the readiness step.
     */
    std::vector<std::string> book_ids;
    /**
     * @brief The trades to write: the ones the market answered in full.
     *
     * Empty means every trade of the books. The readiness step never sends it
     * empty, because a run with no complete trade fails there.
     */
    std::vector<std::string> trade_ids;

    friend bool operator==(const gather_trades_request&, const gather_trades_request&) = default;
};

struct gather_trades_result {
    bool success = false;
    std::string message;
    int trade_count = 0;
    std::string storage_key;
    /**
     * @brief The version of each trade the export wrote, as a JSON object keyed by
     * trade id. Empty when the export wrote none.
     *
     * The trades themselves stay in object storage, so only this manifest travels
     * with the run. A command line cannot fill a map, and the run carries the
     * manifest to the bundle unchanged, so the JSON text is what both messages
     * state.
     */
    std::string trade_versions;

    friend bool operator==(const gather_trades_result&, const gather_trades_result&) = default;
};

struct gather_market_data_request {
    using response_type = struct gather_market_data_result;
    static constexpr std::string_view nats_subject = "reporting.v1.ops.gather_market_data";
    /**
     * @brief Whether the caller must have established a session first.
     *
     * An operation that produces the session cannot present one, so a client
     * reads this rather than assuming every call carries a token.
     */
    static constexpr bool requires_session = true;
    std::string report_instance_id;
    std::string definition_id;
    std::string tenant_id;
    std::string correlation_id;
    /**
     * @brief The trade set the run prices, as trade ids.
     *
     * The market data a run gathers is the data its own trades need, and only the
     * trades can say what that is. An empty set gathers the tenant's market data as
     * a whole, which is what a caller that names no set still asks for.
     */
    std::vector<std::string> trade_ids;

    friend bool operator==(const gather_market_data_request&,
                           const gather_market_data_request&) = default;
};

struct gather_market_data_result {
    bool success = false;
    std::string message;
    int series_count = 0;
    /**
     * @brief The series the export wrote, as a JSON array of their ids. Empty when
     * it wrote none.
     *
     * A comparison of two runs checks that both read the same series, so the run
     * carries their identities to the bundle and not only their count.
     */
    std::string series_ids = "";
    std::string storage_key;
    /**
     * @brief Where the gather step put the fixings body.
     *
     * The engine reads fixings through a file its run document names, and the
     * export writes them apart from the market data, so the run carries the key
     * the packaging step fetches it from.
     */
    std::string fixings_storage_key;

    friend bool operator==(const gather_market_data_result&,
                           const gather_market_data_result&) = default;
};

struct assemble_bundle_request {
    using response_type = struct assemble_bundle_result;
    static constexpr std::string_view nats_subject = "reporting.v1.ops.assemble_bundle";
    /**
     * @brief Whether the caller must have established a session first.
     *
     * An operation that produces the session cannot present one, so a client
     * reads this rather than assuming every call carries a token.
     */
    static constexpr bool requires_session = true;
    std::string report_instance_id;
    std::string definition_id;
    std::string tenant_id;
    std::string correlation_id;
    std::string trades_storage_key;
    std::string market_data_storage_key;
    /**
     * @brief Where the gather step put the fixings body.
     *
     * The engine reads fixings through a file its run document names, and the
     * export writes them apart from the market data, so the run carries the key
     * the packaging step fetches it from.
     */
    std::string fixings_storage_key;
    int trade_count = 0;
    /**
     * @brief The version of each trade the run read, as the JSON object the gather
     * step received. Empty when the run read no trades.
     *
     * The bundle stores it in its own column, because an error the engine raises for
     * a trade names the version of the trade the engine was given.
     */
    std::string trade_versions = "";
    int series_count = 0;
    /**
     * @brief The series the run read, as the JSON array the gather step returned.
     * Empty when the run read none.
     *
     * The bundle stores it so a comparison can name a series one run read and the
     * other did not.
     */
    std::string series_ids = "";

    friend bool operator==(const assemble_bundle_request&,
                           const assemble_bundle_request&) = default;
};

struct assemble_bundle_result {
    bool success = false;
    std::string message;
    std::string bundle_id;

    friend bool operator==(const assemble_bundle_result&, const assemble_bundle_result&) = default;
};

struct prepare_ore_package_request {
    using response_type = struct prepare_ore_package_result;
    static constexpr std::string_view nats_subject = "ore.v1.ops.prepare_ore_package";
    /**
     * @brief Whether the caller must have established a session first.
     *
     * An operation that produces the session cannot present one, so a client
     * reads this rather than assuming every call carries a token.
     */
    static constexpr bool requires_session = true;
    std::string report_instance_id;
    std::string definition_id;
    std::string bundle_id;
    std::string tenant_id;
    std::string party_id;
    std::string run_grant_id;
    std::string correlation_id;
    std::string trades_storage_key;
    std::string market_data_storage_key;
    /**
     * @brief Where the run's fixings body is, so the package can place it where
     * the engine reads it.
     */
    std::string fixings_storage_key;
    std::string device = "";

    friend bool operator==(const prepare_ore_package_request&,
                           const prepare_ore_package_request&) = default;
};

struct prepare_ore_package_result {
    bool success = false;
    std::string message;
    std::vector<std::string> tarball_uris;

    friend bool operator==(const prepare_ore_package_result&,
                           const prepare_ore_package_result&) = default;
};

struct submit_compute_request {
    using response_type = struct submit_compute_result;
    static constexpr std::string_view nats_subject = "compute.v1.ops.submit_compute";
    /**
     * @brief Whether the caller must have established a session first.
     *
     * An operation that produces the session cannot present one, so a client
     * reads this rather than assuming every call carries a token.
     */
    static constexpr bool requires_session = true;
    std::string report_instance_id;
    std::string tenant_id;
    std::string party_id;
    std::string run_grant_id;
    std::string correlation_id;
    std::vector<std::string> tarball_uris;
    std::string app_version_id = "";
    std::string device = "";

    friend bool operator==(const submit_compute_request&, const submit_compute_request&) = default;
};

struct submit_compute_result {
    bool success = false;
    std::string message;
    std::string batch_id;

    friend bool operator==(const submit_compute_result&, const submit_compute_result&) = default;
};

struct collect_compute_results_request {
    using response_type = struct collect_compute_results_result;
    static constexpr std::string_view nats_subject = "reporting.v1.ops.collect_compute_results";
    /**
     * @brief Whether the caller must have established a session first.
     *
     * An operation that produces the session cannot present one, so a client
     * reads this rather than assuming every call carries a token.
     */
    static constexpr bool requires_session = true;
    std::string report_instance_id;
    std::string tenant_id;
    std::string correlation_id;
    std::string batch_id;

    friend bool operator==(const collect_compute_results_request&,
                           const collect_compute_results_request&) = default;
};

struct collect_compute_results_result {
    bool success = false;
    std::string message;

    friend bool operator==(const collect_compute_results_result&,
                           const collect_compute_results_result&) = default;
};

struct post_process_results_request {
    using response_type = struct post_process_results_result;
    static constexpr std::string_view nats_subject = "reporting.v1.ops.post_process_results";
    /**
     * @brief Whether the caller must have established a session first.
     *
     * An operation that produces the session cannot present one, so a client
     * reads this rather than assuming every call carries a token.
     */
    static constexpr bool requires_session = true;
    std::string report_instance_id;
    std::string tenant_id;
    std::string correlation_id;
    std::string batch_id;
    std::string skipped_families;

    friend bool operator==(const post_process_results_request&,
                           const post_process_results_request&) = default;
};

struct post_process_results_result {
    bool success = false;
    std::string message;
    int rows_loaded = 0;

    friend bool operator==(const post_process_results_result&,
                           const post_process_results_result&) = default;
};

struct finalise_report_request {
    using response_type = struct finalise_report_result;
    static constexpr std::string_view nats_subject = "reporting.v1.ops.finalise_report";
    /**
     * @brief Whether the caller must have established a session first.
     *
     * An operation that produces the session cannot present one, so a client
     * reads this rather than assuming every call carries a token.
     */
    static constexpr bool requires_session = true;
    std::string report_instance_id;
    std::string tenant_id;
    std::string correlation_id;

    friend bool operator==(const finalise_report_request&,
                           const finalise_report_request&) = default;
};

struct finalise_report_result {
    bool success = false;
    std::string message;

    friend bool operator==(const finalise_report_result&, const finalise_report_result&) = default;
};

struct fail_report_request {
    using response_type = struct fail_report_result;
    static constexpr std::string_view nats_subject = "reporting.v1.ops.fail_report";
    /**
     * @brief Whether the caller must have established a session first.
     *
     * An operation that produces the session cannot present one, so a client
     * reads this rather than assuming every call carries a token.
     */
    static constexpr bool requires_session = true;
    std::string phase_code;
    std::string report_instance_id;
    std::string tenant_id;
    std::string correlation_id;
    std::string error_message;

    friend bool operator==(const fail_report_request&, const fail_report_request&) = default;
};

struct fail_report_result {
    bool success = false;
    std::string message;

    friend bool operator==(const fail_report_result&, const fail_report_result&) = default;
};

struct report_execution_request {
    std::string report_instance_id;
    std::string definition_id;
    std::string tenant_id;
    std::string party_id;
    std::string run_grant_id;
    std::string correlation_id;
    std::string pre_processing;
    std::string prepared_input_key;
    std::string post_processing;
    std::optional<std::string> skipped_families;
    std::optional<std::string> kind;
    std::string app_version_id = "";
    std::string device = "";
    int await_budget_seconds = 0;

    friend bool operator==(const report_execution_request&,
                           const report_execution_request&) = default;
};

struct resolve_prepared_input_request {
    using response_type = struct prepare_ore_package_result;
    static constexpr std::string_view nats_subject = "reporting.v1.ops.resolve_prepared_input";
    /**
     * @brief Whether the caller must have established a session first.
     *
     * An operation that produces the session cannot present one, so a client
     * reads this rather than assuming every call carries a token.
     */
    static constexpr bool requires_session = true;
    std::string report_instance_id;
    std::string tenant_id;
    std::string correlation_id;
    std::string prepared_input_key;

    friend bool operator==(const resolve_prepared_input_request&,
                           const resolve_prepared_input_request&) = default;
};

struct ignore_compute_results_request {
    using response_type = struct collect_compute_results_result;
    static constexpr std::string_view nats_subject = "reporting.v1.ops.ignore_compute_results";
    /**
     * @brief Whether the caller must have established a session first.
     *
     * An operation that produces the session cannot present one, so a client
     * reads this rather than assuming every call carries a token.
     */
    static constexpr bool requires_session = true;
    std::string report_instance_id;
    std::string tenant_id;
    std::string correlation_id;
    std::string batch_id;

    friend bool operator==(const ignore_compute_results_request&,
                           const ignore_compute_results_request&) = default;
};

struct definition_next_fire {
    boost::uuids::uuid definition_id;
    std::optional<std::string> next_fire_at;

    friend bool operator==(const definition_next_fire&, const definition_next_fire&) = default;
};

struct get_next_fire_request {
    using response_type = struct get_next_fire_response;
    static constexpr std::string_view nats_subject = "reporting.v1.ops.get_next_fire";
    /**
     * @brief Whether the caller must have established a session first.
     *
     * An operation that produces the session cannot present one, so a client
     * reads this rather than assuming every call carries a token.
     */
    static constexpr bool requires_session = true;
    std::vector<std::string> definition_ids;

    friend bool operator==(const get_next_fire_request&, const get_next_fire_request&) = default;
};

struct get_next_fire_response {
    ores::utility::domain::result result;
    std::vector<definition_next_fire> schedules;

    friend bool operator==(const get_next_fire_response&, const get_next_fire_response&) = default;
};

struct resolve_cut_request {
    using response_type = struct resolve_cut_response;
    static constexpr std::string_view nats_subject = "reporting.v1.ops.resolve_cut";
    /**
     * @brief Whether the caller must have established a session first.
     *
     * An operation that produces the session cannot present one, so a client
     * reads this rather than assuming every call carries a token.
     */
    static constexpr bool requires_session = true;
    boost::uuids::uuid report_definition_id;
    std::string covered_date;
    std::string scope_code;
    std::string business_centre_code;
    bool preview = false;
    std::string market_data_snapshot_id = "";
    std::string deal_population_id = "";
    std::string reference_data_version = "";
    std::string engine_version = "";
    std::string code_version = "";

    friend bool operator==(const resolve_cut_request&, const resolve_cut_request&) = default;
};

struct resolve_cut_response {
    ores::utility::domain::result result;
    std::string cut_id;
    std::string cut_label;
    std::string cut_kind_code;
    std::string cut_timepoint;
    std::string cut_state;
    bool output_is_indicative = false;
    std::string refusal;

    friend bool operator==(const resolve_cut_response&, const resolve_cut_response&) = default;
};

struct list_cut_rows_request {
    using response_type = struct list_cut_rows_response;
    static constexpr std::string_view nats_subject = "reporting.v1.ops.list_cut_rows";
    /**
     * @brief Whether the caller must have established a session first.
     *
     * An operation that produces the session cannot present one, so a client
     * reads this rather than assuming every call carries a token.
     */
    static constexpr bool requires_session = true;
    std::string kind_code = "";
    std::string month = "";
    std::string search = "";
    std::string state = "";
    std::uint32_t offset = 0;
    std::uint32_t limit = 0;

    friend bool operator==(const list_cut_rows_request&, const list_cut_rows_request&) = default;
};

struct cut_row {
    std::string cut_id;
    std::string label;
    std::string state;
    std::string kind_code;
    std::string kind_name;
    std::string timepoint;
    std::string timepoint_timezone;
    std::string scope_code;
    std::string business_centre_code;
    std::string taken_by;
    std::string taken_at = "";
    std::string approved_by = "";
    std::string approved_at = "";
    std::string refused_at = "";
    bool requires_authorisation = false;
    bool output_is_indicative = false;
    int take_ordinal = 0;
    int run_count = 0;
    std::string superseded_by_id = "";

    friend bool operator==(const cut_row&, const cut_row&) = default;
};

struct list_cut_rows_response {
    ores::utility::domain::result result;
    std::vector<cut_row> rows;
    int total = 0;

    friend bool operator==(const list_cut_rows_response&, const list_cut_rows_response&) = default;
};

struct get_cut_record_request {
    using response_type = struct get_cut_record_response;
    static constexpr std::string_view nats_subject = "reporting.v1.ops.get_cut_record";
    /**
     * @brief Whether the caller must have established a session first.
     *
     * An operation that produces the session cannot present one, so a client
     * reads this rather than assuming every call carries a token.
     */
    static constexpr bool requires_session = true;
    boost::uuids::uuid cut_id;

    friend bool operator==(const get_cut_record_request&, const get_cut_record_request&) = default;
};

struct get_cut_record_response {
    ores::utility::domain::result result;
    ores::reporting::domain::cut cut;
    ores::reporting::domain::cut_kind kind;
    std::string label;
    std::string state;
    std::string superseded_by_id = "";
    std::vector<ores::reporting::domain::cut_gap> gaps;
    int run_count = 0;
    std::optional<ores::reporting::domain::cut_approval_detail> detail;

    friend bool operator==(const get_cut_record_response&,
                           const get_cut_record_response&) = default;
};

struct take_cut_request {
    using response_type = struct take_cut_response;
    static constexpr std::string_view nats_subject = "reporting.v1.ops.take_cut";
    /**
     * @brief Whether the caller must have established a session first.
     *
     * An operation that produces the session cannot present one, so a client
     * reads this rather than assuming every call carries a token.
     */
    static constexpr bool requires_session = true;
    std::string kind_code;
    std::string scope_code;
    std::string business_centre_code;
    std::string timepoint;
    std::string timepoint_timezone;
    std::string cut_time_code = "";
    std::string reason;
    bool preview = false;

    friend bool operator==(const take_cut_request&, const take_cut_request&) = default;
};

struct cut_body_part {
    std::string part_code;
    std::string state;
    std::string summary;
    std::string reference;
    std::string item = "";
    std::string reason = "";
    std::string remedy = "";
    std::string snapshot_note = "";

    friend bool operator==(const cut_body_part&, const cut_body_part&) = default;
};

struct cut_authorisation_subject {
    std::string request_id;
    std::string cut_id;
    std::string label;
    std::string kind_code;
    std::string kind_name;
    std::string timepoint;
    std::string timepoint_timezone;
    std::string scope_code;
    std::string business_centre_code;
    std::string state;
    int deal_count = 0;
    int market_data_set_count = 0;
    int gap_count = 0;
    std::string applied_by = "";
    std::string applied_at = "";

    friend bool operator==(const cut_authorisation_subject&,
                           const cut_authorisation_subject&) = default;
};

struct list_cut_authorisation_subjects_request {
    using response_type = struct list_cut_authorisation_subjects_response;
    static constexpr std::string_view nats_subject =
        "reporting.v1.ops.list_cut_authorisation_subjects";
    /**
     * @brief Whether the caller must have established a session first.
     *
     * An operation that produces the session cannot present one, so a client
     * reads this rather than assuming every call carries a token.
     */
    static constexpr bool requires_session = true;
    std::vector<std::string> request_ids;

    friend bool operator==(const list_cut_authorisation_subjects_request&,
                           const list_cut_authorisation_subjects_request&) = default;
};

struct list_cut_authorisation_subjects_response {
    ores::utility::domain::result result;
    std::vector<cut_authorisation_subject> subjects;

    friend bool operator==(const list_cut_authorisation_subjects_response&,
                           const list_cut_authorisation_subjects_response&) = default;
};

struct take_cut_response {
    ores::utility::domain::result result;
    std::string cut_id = "";
    std::string cut_label = "";
    std::string cut_state = "";
    bool requires_authorisation = false;
    bool output_is_indicative = false;
    int retention_months = 0;
    std::string retention_destination_code = "";
    std::string approval_request_id = "";
    std::string approval_kind_code = "";
    std::string approval_kind_name = "";
    std::string decide_permission_code = "";
    std::vector<cut_body_part> parts;
    std::vector<ores::reporting::domain::cut_gap> gaps;
    int deal_count = 0;
    int market_data_set_count = 0;
    std::string reference_data_version = "";
    std::string engine_version = "";
    std::string code_version = "";

    friend bool operator==(const take_cut_response&, const take_cut_response&) = default;
};

struct market_readiness_gap {
    std::string oresmd_uri;
    std::string gap_cause;
    std::string remedy_code;

    friend bool operator==(const market_readiness_gap&, const market_readiness_gap&) = default;
};

struct market_readiness_trade {
    std::string book_id;
    std::string trade_id;
    bool complete = false;
    std::vector<market_readiness_gap> gaps;

    friend bool operator==(const market_readiness_trade&, const market_readiness_trade&) = default;
};

struct market_readiness_book {
    std::string book_id;
    std::int64_t booked = 0;
    std::int64_t complete = 0;
    std::int64_t excluded = 0;

    friend bool operator==(const market_readiness_book&, const market_readiness_book&) = default;
};

struct market_readiness_break {
    std::string gap_cause;
    std::string remedy_code;
    std::int64_t addresses = 0;
    std::int64_t trades = 0;
    std::int64_t books = 0;
    std::int64_t trades_freed = 0;

    friend bool operator==(const market_readiness_break&, const market_readiness_break&) = default;
};

/**
 * @brief Asks what the market answers of a book set at a date.
 *
 * This is the question a run answers about itself before it decides, asked by a
 * person instead: the same requirements, the same coverage and the same decision,
 * with no run, no export and no record. A caller asks it again once data is
 * published, so an answer is never stale, and asks it of a book set rather than a
 * report so it can be asked before any report exists.
 */
struct get_market_readiness_request {
    using response_type = struct get_market_readiness_response;
    static constexpr std::string_view nats_subject = "reporting.v1.ops.get_market_readiness";
    /**
     * @brief Whether the caller must have established a session first.
     *
     * An operation that produces the session cannot present one, so a client
     * reads this rather than assuming every call carries a token.
     */
    static constexpr bool requires_session = true;
    /**
     * @brief The books whose trades are judged.
     *
     * A read names them. Which books a party holds is a reference data question,
     * and a read that answered a population the caller did not name would state
     * counts about trades nobody asked about.
     */
    std::vector<std::string> book_ids;
    /**
     * @brief The date the points are read at, as an ISO 8601 date, or nothing
     * for today.
     *
     * A bare date is read at the close of its day, as a run's own as-of is.
     */
    std::optional<std::string> as_of;

    friend bool operator==(const get_market_readiness_request&,
                           const get_market_readiness_request&) = default;
};

struct get_market_readiness_response {
    ores::utility::domain::result result;
    /**
     * @brief How many trades the scope holds. With @c complete and @c excluded it
     * is a partition of the population, so the three never disagree.
     */
    std::int64_t booked = 0;
    /** @brief How many of them the market answers in full, which a run would value. */
    std::int64_t complete = 0;
    /** @brief How many it does not, which is @c booked less @c complete. */
    std::int64_t excluded = 0;
    std::vector<market_readiness_break> breaks;
    std::vector<market_readiness_book> books;
    std::vector<market_readiness_trade> trades;

    friend bool operator==(const get_market_readiness_response&,
                           const get_market_readiness_response&) = default;
};

/**
 * @brief The members of trigger_report_instance_request, named as the wire names them and in the
 * order the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<trigger_report_instance_request>) {
    return ::ores::utility::codec::field_list{
        ::ores::utility::codec::field{"report_definition_id",
                                      &trigger_report_instance_request::report_definition_id},
        ::ores::utility::codec::field{"tenant_id", &trigger_report_instance_request::tenant_id},
        ::ores::utility::codec::field{"job_instance_id",
                                      &trigger_report_instance_request::job_instance_id},
        ::ores::utility::codec::field{"kind", &trigger_report_instance_request::kind},
        ::ores::utility::codec::field{"covered_date",
                                      &trigger_report_instance_request::covered_date},
        ::ores::utility::codec::field{"scope_code", &trigger_report_instance_request::scope_code},
        ::ores::utility::codec::field{"business_centre_code",
                                      &trigger_report_instance_request::business_centre_code},
        ::ores::utility::codec::field{"app_version_id",
                                      &trigger_report_instance_request::app_version_id},
        ::ores::utility::codec::field{"parent_instance_id",
                                      &trigger_report_instance_request::parent_instance_id},
        ::ores::utility::codec::field{"member_role", &trigger_report_instance_request::member_role},
        ::ores::utility::codec::field{"cut_id", &trigger_report_instance_request::cut_id},
        ::ores::utility::codec::field{"device", &trigger_report_instance_request::device},
    };
}

/**
 * @brief The members of trigger_report_instance_response, named as the wire names them and in the
 * order the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<trigger_report_instance_response>) {
    return ::ores::utility::codec::field_list{
        ::ores::utility::codec::field{"result", &trigger_report_instance_response::result},
        ::ores::utility::codec::field{"report_instance_id",
                                      &trigger_report_instance_response::report_instance_id},
    };
}

/**
 * @brief The members of get_run_health_request, named as the wire names them and in the order
 * the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<get_run_health_request>) {
    return ::ores::utility::codec::field_list{
        ::ores::utility::codec::field{"report_instance_id",
                                      &get_run_health_request::report_instance_id},
    };
}

/**
 * @brief The members of get_run_health_response, named as the wire names them and in the order
 * the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<get_run_health_response>) {
    return ::ores::utility::codec::field_list{
        ::ores::utility::codec::field{"result", &get_run_health_response::result},
        ::ores::utility::codec::field{"state_name", &get_run_health_response::state_name},
        ::ores::utility::codec::field{"health", &get_run_health_response::health},
    };
}

/**
 * @brief The members of record_run_pricing_request, named as the wire names them and in the order
 * the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<record_run_pricing_request>) {
    return ::ores::utility::codec::field_list{
        ::ores::utility::codec::field{"report_instance_id",
                                      &record_run_pricing_request::report_instance_id},
        ::ores::utility::codec::field{"priced_at", &record_run_pricing_request::priced_at},
        ::ores::utility::codec::field{"price_note", &record_run_pricing_request::price_note},
    };
}

/**
 * @brief The members of record_run_pricing_response, named as the wire names them and in the order
 * the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<record_run_pricing_response>) {
    return ::ores::utility::codec::field_list{
        ::ores::utility::codec::field{"result", &record_run_pricing_response::result},
    };
}

/**
 * @brief The members of schedule_report_definitions_request, named as the wire names them and in
 * the order the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<schedule_report_definitions_request>) {
    return ::ores::utility::codec::field_list{
        ::ores::utility::codec::field{"ids", &schedule_report_definitions_request::ids},
        ::ores::utility::codec::field{"schedule_expression",
                                      &schedule_report_definitions_request::schedule_expression},
    };
}

/**
 * @brief The members of schedule_report_definitions_response, named as the wire names them and in
 * the order the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<schedule_report_definitions_response>) {
    return ::ores::utility::codec::field_list{
        ::ores::utility::codec::field{"success", &schedule_report_definitions_response::success},
        ::ores::utility::codec::field{"message", &schedule_report_definitions_response::message},
        ::ores::utility::codec::field{"scheduled_count",
                                      &schedule_report_definitions_response::scheduled_count},
        ::ores::utility::codec::field{"failed_ids",
                                      &schedule_report_definitions_response::failed_ids},
    };
}

/**
 * @brief The members of unschedule_report_definitions_request, named as the wire names them and in
 * the order the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto
wire_fields(std::type_identity<unschedule_report_definitions_request>) {
    return ::ores::utility::codec::field_list{
        ::ores::utility::codec::field{"ids", &unschedule_report_definitions_request::ids},
    };
}

/**
 * @brief The members of unschedule_report_definitions_response, named as the wire names them and in
 * the order the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto
wire_fields(std::type_identity<unschedule_report_definitions_response>) {
    return ::ores::utility::codec::field_list{
        ::ores::utility::codec::field{"success", &unschedule_report_definitions_response::success},
        ::ores::utility::codec::field{"message", &unschedule_report_definitions_response::message},
        ::ores::utility::codec::field{"unscheduled_count",
                                      &unschedule_report_definitions_response::unscheduled_count},
        ::ores::utility::codec::field{"failed_ids",
                                      &unschedule_report_definitions_response::failed_ids},
    };
}

/**
 * @brief The members of publish_report_definitions_from_dq_request, named as the wire names them
 * and in the order the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto
wire_fields(std::type_identity<publish_report_definitions_from_dq_request>) {
    return ::ores::utility::codec::field_list{};
}

/**
 * @brief The members of publish_risk_report_configs_from_dq_request, named as the wire names them
 * and in the order the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto
wire_fields(std::type_identity<publish_risk_report_configs_from_dq_request>) {
    return ::ores::utility::codec::field_list{};
}

/**
 * @brief The members of publish_engine_settings_from_dq_request, named as the wire names them and
 * in the order the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto
wire_fields(std::type_identity<publish_engine_settings_from_dq_request>) {
    return ::ores::utility::codec::field_list{};
}

/**
 * @brief The members of resolve_market_readiness_request, named as the wire names them and in the
 * order the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<resolve_market_readiness_request>) {
    return ::ores::utility::codec::field_list{
        ::ores::utility::codec::field{"report_instance_id",
                                      &resolve_market_readiness_request::report_instance_id},
        ::ores::utility::codec::field{"definition_id",
                                      &resolve_market_readiness_request::definition_id},
        ::ores::utility::codec::field{"tenant_id", &resolve_market_readiness_request::tenant_id},
        ::ores::utility::codec::field{"correlation_id",
                                      &resolve_market_readiness_request::correlation_id},
    };
}

/**
 * @brief The members of resolve_market_readiness_result, named as the wire names them and in the
 * order the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<resolve_market_readiness_result>) {
    return ::ores::utility::codec::field_list{
        ::ores::utility::codec::field{"success", &resolve_market_readiness_result::success},
        ::ores::utility::codec::field{"message", &resolve_market_readiness_result::message},
        ::ores::utility::codec::field{"book_ids", &resolve_market_readiness_result::book_ids},
        ::ores::utility::codec::field{"trade_ids", &resolve_market_readiness_result::trade_ids},
        ::ores::utility::codec::field{"booked_count",
                                      &resolve_market_readiness_result::booked_count},
        ::ores::utility::codec::field{"complete_count",
                                      &resolve_market_readiness_result::complete_count},
        ::ores::utility::codec::field{"excluded_count",
                                      &resolve_market_readiness_result::excluded_count},
    };
}

/**
 * @brief The members of gather_trades_request, named as the wire names them and in the order
 * the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<gather_trades_request>) {
    return ::ores::utility::codec::field_list{
        ::ores::utility::codec::field{"report_instance_id",
                                      &gather_trades_request::report_instance_id},
        ::ores::utility::codec::field{"definition_id", &gather_trades_request::definition_id},
        ::ores::utility::codec::field{"tenant_id", &gather_trades_request::tenant_id},
        ::ores::utility::codec::field{"correlation_id", &gather_trades_request::correlation_id},
        ::ores::utility::codec::field{"book_ids", &gather_trades_request::book_ids},
        ::ores::utility::codec::field{"trade_ids", &gather_trades_request::trade_ids},
    };
}

/**
 * @brief The members of gather_trades_result, named as the wire names them and in the order
 * the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<gather_trades_result>) {
    return ::ores::utility::codec::field_list{
        ::ores::utility::codec::field{"success", &gather_trades_result::success},
        ::ores::utility::codec::field{"message", &gather_trades_result::message},
        ::ores::utility::codec::field{"trade_count", &gather_trades_result::trade_count},
        ::ores::utility::codec::field{"storage_key", &gather_trades_result::storage_key},
        ::ores::utility::codec::field{"trade_versions", &gather_trades_result::trade_versions},
    };
}

/**
 * @brief The members of gather_market_data_request, named as the wire names them and in the order
 * the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<gather_market_data_request>) {
    return ::ores::utility::codec::field_list{
        ::ores::utility::codec::field{"report_instance_id",
                                      &gather_market_data_request::report_instance_id},
        ::ores::utility::codec::field{"definition_id", &gather_market_data_request::definition_id},
        ::ores::utility::codec::field{"tenant_id", &gather_market_data_request::tenant_id},
        ::ores::utility::codec::field{"correlation_id",
                                      &gather_market_data_request::correlation_id},
        ::ores::utility::codec::field{"trade_ids", &gather_market_data_request::trade_ids},
    };
}

/**
 * @brief The members of gather_market_data_result, named as the wire names them and in the order
 * the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<gather_market_data_result>) {
    return ::ores::utility::codec::field_list{
        ::ores::utility::codec::field{"success", &gather_market_data_result::success},
        ::ores::utility::codec::field{"message", &gather_market_data_result::message},
        ::ores::utility::codec::field{"series_count", &gather_market_data_result::series_count},
        ::ores::utility::codec::field{"series_ids", &gather_market_data_result::series_ids},
        ::ores::utility::codec::field{"storage_key", &gather_market_data_result::storage_key},
        ::ores::utility::codec::field{"fixings_storage_key",
                                      &gather_market_data_result::fixings_storage_key},
    };
}

/**
 * @brief The members of assemble_bundle_request, named as the wire names them and in the order
 * the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<assemble_bundle_request>) {
    return ::ores::utility::codec::field_list{
        ::ores::utility::codec::field{"report_instance_id",
                                      &assemble_bundle_request::report_instance_id},
        ::ores::utility::codec::field{"definition_id", &assemble_bundle_request::definition_id},
        ::ores::utility::codec::field{"tenant_id", &assemble_bundle_request::tenant_id},
        ::ores::utility::codec::field{"correlation_id", &assemble_bundle_request::correlation_id},
        ::ores::utility::codec::field{"trades_storage_key",
                                      &assemble_bundle_request::trades_storage_key},
        ::ores::utility::codec::field{"market_data_storage_key",
                                      &assemble_bundle_request::market_data_storage_key},
        ::ores::utility::codec::field{"fixings_storage_key",
                                      &assemble_bundle_request::fixings_storage_key},
        ::ores::utility::codec::field{"trade_count", &assemble_bundle_request::trade_count},
        ::ores::utility::codec::field{"trade_versions", &assemble_bundle_request::trade_versions},
        ::ores::utility::codec::field{"series_count", &assemble_bundle_request::series_count},
        ::ores::utility::codec::field{"series_ids", &assemble_bundle_request::series_ids},
    };
}

/**
 * @brief The members of assemble_bundle_result, named as the wire names them and in the order
 * the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<assemble_bundle_result>) {
    return ::ores::utility::codec::field_list{
        ::ores::utility::codec::field{"success", &assemble_bundle_result::success},
        ::ores::utility::codec::field{"message", &assemble_bundle_result::message},
        ::ores::utility::codec::field{"bundle_id", &assemble_bundle_result::bundle_id},
    };
}

/**
 * @brief The members of prepare_ore_package_request, named as the wire names them and in the order
 * the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<prepare_ore_package_request>) {
    return ::ores::utility::codec::field_list{
        ::ores::utility::codec::field{"report_instance_id",
                                      &prepare_ore_package_request::report_instance_id},
        ::ores::utility::codec::field{"definition_id", &prepare_ore_package_request::definition_id},
        ::ores::utility::codec::field{"bundle_id", &prepare_ore_package_request::bundle_id},
        ::ores::utility::codec::field{"tenant_id", &prepare_ore_package_request::tenant_id},
        ::ores::utility::codec::field{"party_id", &prepare_ore_package_request::party_id},
        ::ores::utility::codec::field{"run_grant_id", &prepare_ore_package_request::run_grant_id},
        ::ores::utility::codec::field{"correlation_id",
                                      &prepare_ore_package_request::correlation_id},
        ::ores::utility::codec::field{"trades_storage_key",
                                      &prepare_ore_package_request::trades_storage_key},
        ::ores::utility::codec::field{"market_data_storage_key",
                                      &prepare_ore_package_request::market_data_storage_key},
        ::ores::utility::codec::field{"fixings_storage_key",
                                      &prepare_ore_package_request::fixings_storage_key},
        ::ores::utility::codec::field{"device", &prepare_ore_package_request::device},
    };
}

/**
 * @brief The members of prepare_ore_package_result, named as the wire names them and in the order
 * the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<prepare_ore_package_result>) {
    return ::ores::utility::codec::field_list{
        ::ores::utility::codec::field{"success", &prepare_ore_package_result::success},
        ::ores::utility::codec::field{"message", &prepare_ore_package_result::message},
        ::ores::utility::codec::field{"tarball_uris", &prepare_ore_package_result::tarball_uris},
    };
}

/**
 * @brief The members of submit_compute_request, named as the wire names them and in the order
 * the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<submit_compute_request>) {
    return ::ores::utility::codec::field_list{
        ::ores::utility::codec::field{"report_instance_id",
                                      &submit_compute_request::report_instance_id},
        ::ores::utility::codec::field{"tenant_id", &submit_compute_request::tenant_id},
        ::ores::utility::codec::field{"party_id", &submit_compute_request::party_id},
        ::ores::utility::codec::field{"run_grant_id", &submit_compute_request::run_grant_id},
        ::ores::utility::codec::field{"correlation_id", &submit_compute_request::correlation_id},
        ::ores::utility::codec::field{"tarball_uris", &submit_compute_request::tarball_uris},
        ::ores::utility::codec::field{"app_version_id", &submit_compute_request::app_version_id},
        ::ores::utility::codec::field{"device", &submit_compute_request::device},
    };
}

/**
 * @brief The members of submit_compute_result, named as the wire names them and in the order
 * the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<submit_compute_result>) {
    return ::ores::utility::codec::field_list{
        ::ores::utility::codec::field{"success", &submit_compute_result::success},
        ::ores::utility::codec::field{"message", &submit_compute_result::message},
        ::ores::utility::codec::field{"batch_id", &submit_compute_result::batch_id},
    };
}

/**
 * @brief The members of collect_compute_results_request, named as the wire names them and in the
 * order the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<collect_compute_results_request>) {
    return ::ores::utility::codec::field_list{
        ::ores::utility::codec::field{"report_instance_id",
                                      &collect_compute_results_request::report_instance_id},
        ::ores::utility::codec::field{"tenant_id", &collect_compute_results_request::tenant_id},
        ::ores::utility::codec::field{"correlation_id",
                                      &collect_compute_results_request::correlation_id},
        ::ores::utility::codec::field{"batch_id", &collect_compute_results_request::batch_id},
    };
}

/**
 * @brief The members of collect_compute_results_result, named as the wire names them and in the
 * order the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<collect_compute_results_result>) {
    return ::ores::utility::codec::field_list{
        ::ores::utility::codec::field{"success", &collect_compute_results_result::success},
        ::ores::utility::codec::field{"message", &collect_compute_results_result::message},
    };
}

/**
 * @brief The members of post_process_results_request, named as the wire names them and in the order
 * the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<post_process_results_request>) {
    return ::ores::utility::codec::field_list{
        ::ores::utility::codec::field{"report_instance_id",
                                      &post_process_results_request::report_instance_id},
        ::ores::utility::codec::field{"tenant_id", &post_process_results_request::tenant_id},
        ::ores::utility::codec::field{"correlation_id",
                                      &post_process_results_request::correlation_id},
        ::ores::utility::codec::field{"batch_id", &post_process_results_request::batch_id},
        ::ores::utility::codec::field{"skipped_families",
                                      &post_process_results_request::skipped_families},
    };
}

/**
 * @brief The members of post_process_results_result, named as the wire names them and in the order
 * the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<post_process_results_result>) {
    return ::ores::utility::codec::field_list{
        ::ores::utility::codec::field{"success", &post_process_results_result::success},
        ::ores::utility::codec::field{"message", &post_process_results_result::message},
        ::ores::utility::codec::field{"rows_loaded", &post_process_results_result::rows_loaded},
    };
}

/**
 * @brief The members of finalise_report_request, named as the wire names them and in the order
 * the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<finalise_report_request>) {
    return ::ores::utility::codec::field_list{
        ::ores::utility::codec::field{"report_instance_id",
                                      &finalise_report_request::report_instance_id},
        ::ores::utility::codec::field{"tenant_id", &finalise_report_request::tenant_id},
        ::ores::utility::codec::field{"correlation_id", &finalise_report_request::correlation_id},
    };
}

/**
 * @brief The members of finalise_report_result, named as the wire names them and in the order
 * the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<finalise_report_result>) {
    return ::ores::utility::codec::field_list{
        ::ores::utility::codec::field{"success", &finalise_report_result::success},
        ::ores::utility::codec::field{"message", &finalise_report_result::message},
    };
}

/**
 * @brief The members of fail_report_request, named as the wire names them and in the order
 * the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<fail_report_request>) {
    return ::ores::utility::codec::field_list{
        ::ores::utility::codec::field{"phase_code", &fail_report_request::phase_code},
        ::ores::utility::codec::field{"report_instance_id",
                                      &fail_report_request::report_instance_id},
        ::ores::utility::codec::field{"tenant_id", &fail_report_request::tenant_id},
        ::ores::utility::codec::field{"correlation_id", &fail_report_request::correlation_id},
        ::ores::utility::codec::field{"error_message", &fail_report_request::error_message},
    };
}

/**
 * @brief The members of fail_report_result, named as the wire names them and in the order
 * the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<fail_report_result>) {
    return ::ores::utility::codec::field_list{
        ::ores::utility::codec::field{"success", &fail_report_result::success},
        ::ores::utility::codec::field{"message", &fail_report_result::message},
    };
}

/**
 * @brief The members of report_execution_request, named as the wire names them and in the order
 * the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<report_execution_request>) {
    return ::ores::utility::codec::field_list{
        ::ores::utility::codec::field{"report_instance_id",
                                      &report_execution_request::report_instance_id},
        ::ores::utility::codec::field{"definition_id", &report_execution_request::definition_id},
        ::ores::utility::codec::field{"tenant_id", &report_execution_request::tenant_id},
        ::ores::utility::codec::field{"party_id", &report_execution_request::party_id},
        ::ores::utility::codec::field{"run_grant_id", &report_execution_request::run_grant_id},
        ::ores::utility::codec::field{"correlation_id", &report_execution_request::correlation_id},
        ::ores::utility::codec::field{"pre_processing", &report_execution_request::pre_processing},
        ::ores::utility::codec::field{"prepared_input_key",
                                      &report_execution_request::prepared_input_key},
        ::ores::utility::codec::field{"post_processing",
                                      &report_execution_request::post_processing},
        ::ores::utility::codec::field{"skipped_families",
                                      &report_execution_request::skipped_families},
        ::ores::utility::codec::field{"kind", &report_execution_request::kind},
        ::ores::utility::codec::field{"app_version_id", &report_execution_request::app_version_id},
        ::ores::utility::codec::field{"device", &report_execution_request::device},
        ::ores::utility::codec::field{"await_budget_seconds",
                                      &report_execution_request::await_budget_seconds},
    };
}

/**
 * @brief The members of resolve_prepared_input_request, named as the wire names them and in the
 * order the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<resolve_prepared_input_request>) {
    return ::ores::utility::codec::field_list{
        ::ores::utility::codec::field{"report_instance_id",
                                      &resolve_prepared_input_request::report_instance_id},
        ::ores::utility::codec::field{"tenant_id", &resolve_prepared_input_request::tenant_id},
        ::ores::utility::codec::field{"correlation_id",
                                      &resolve_prepared_input_request::correlation_id},
        ::ores::utility::codec::field{"prepared_input_key",
                                      &resolve_prepared_input_request::prepared_input_key},
    };
}

/**
 * @brief The members of ignore_compute_results_request, named as the wire names them and in the
 * order the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<ignore_compute_results_request>) {
    return ::ores::utility::codec::field_list{
        ::ores::utility::codec::field{"report_instance_id",
                                      &ignore_compute_results_request::report_instance_id},
        ::ores::utility::codec::field{"tenant_id", &ignore_compute_results_request::tenant_id},
        ::ores::utility::codec::field{"correlation_id",
                                      &ignore_compute_results_request::correlation_id},
        ::ores::utility::codec::field{"batch_id", &ignore_compute_results_request::batch_id},
    };
}

/**
 * @brief The members of definition_next_fire, named as the wire names them and in the order
 * the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<definition_next_fire>) {
    return ::ores::utility::codec::field_list{
        ::ores::utility::codec::field{"definition_id", &definition_next_fire::definition_id},
        ::ores::utility::codec::field{"next_fire_at", &definition_next_fire::next_fire_at},
    };
}

/**
 * @brief The members of get_next_fire_request, named as the wire names them and in the order
 * the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<get_next_fire_request>) {
    return ::ores::utility::codec::field_list{
        ::ores::utility::codec::field{"definition_ids", &get_next_fire_request::definition_ids},
    };
}

/**
 * @brief The members of get_next_fire_response, named as the wire names them and in the order
 * the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<get_next_fire_response>) {
    return ::ores::utility::codec::field_list{
        ::ores::utility::codec::field{"result", &get_next_fire_response::result},
        ::ores::utility::codec::field{"schedules", &get_next_fire_response::schedules},
    };
}

/**
 * @brief The members of resolve_cut_request, named as the wire names them and in the order
 * the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<resolve_cut_request>) {
    return ::ores::utility::codec::field_list{
        ::ores::utility::codec::field{"report_definition_id",
                                      &resolve_cut_request::report_definition_id},
        ::ores::utility::codec::field{"covered_date", &resolve_cut_request::covered_date},
        ::ores::utility::codec::field{"scope_code", &resolve_cut_request::scope_code},
        ::ores::utility::codec::field{"business_centre_code",
                                      &resolve_cut_request::business_centre_code},
        ::ores::utility::codec::field{"preview", &resolve_cut_request::preview},
        ::ores::utility::codec::field{"market_data_snapshot_id",
                                      &resolve_cut_request::market_data_snapshot_id},
        ::ores::utility::codec::field{"deal_population_id",
                                      &resolve_cut_request::deal_population_id},
        ::ores::utility::codec::field{"reference_data_version",
                                      &resolve_cut_request::reference_data_version},
        ::ores::utility::codec::field{"engine_version", &resolve_cut_request::engine_version},
        ::ores::utility::codec::field{"code_version", &resolve_cut_request::code_version},
    };
}

/**
 * @brief The members of resolve_cut_response, named as the wire names them and in the order
 * the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<resolve_cut_response>) {
    return ::ores::utility::codec::field_list{
        ::ores::utility::codec::field{"result", &resolve_cut_response::result},
        ::ores::utility::codec::field{"cut_id", &resolve_cut_response::cut_id},
        ::ores::utility::codec::field{"cut_label", &resolve_cut_response::cut_label},
        ::ores::utility::codec::field{"cut_kind_code", &resolve_cut_response::cut_kind_code},
        ::ores::utility::codec::field{"cut_timepoint", &resolve_cut_response::cut_timepoint},
        ::ores::utility::codec::field{"cut_state", &resolve_cut_response::cut_state},
        ::ores::utility::codec::field{"output_is_indicative",
                                      &resolve_cut_response::output_is_indicative},
        ::ores::utility::codec::field{"refusal", &resolve_cut_response::refusal},
    };
}

/**
 * @brief The members of list_cut_rows_request, named as the wire names them and in the order
 * the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<list_cut_rows_request>) {
    return ::ores::utility::codec::field_list{
        ::ores::utility::codec::field{"kind_code", &list_cut_rows_request::kind_code},
        ::ores::utility::codec::field{"month", &list_cut_rows_request::month},
        ::ores::utility::codec::field{"search", &list_cut_rows_request::search},
        ::ores::utility::codec::field{"state", &list_cut_rows_request::state},
        ::ores::utility::codec::field{"offset", &list_cut_rows_request::offset},
        ::ores::utility::codec::field{"limit", &list_cut_rows_request::limit},
    };
}

/**
 * @brief The members of cut_row, named as the wire names them and in the order
 * the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<cut_row>) {
    return ::ores::utility::codec::field_list{
        ::ores::utility::codec::field{"cut_id", &cut_row::cut_id},
        ::ores::utility::codec::field{"label", &cut_row::label},
        ::ores::utility::codec::field{"state", &cut_row::state},
        ::ores::utility::codec::field{"kind_code", &cut_row::kind_code},
        ::ores::utility::codec::field{"kind_name", &cut_row::kind_name},
        ::ores::utility::codec::field{"timepoint", &cut_row::timepoint},
        ::ores::utility::codec::field{"timepoint_timezone", &cut_row::timepoint_timezone},
        ::ores::utility::codec::field{"scope_code", &cut_row::scope_code},
        ::ores::utility::codec::field{"business_centre_code", &cut_row::business_centre_code},
        ::ores::utility::codec::field{"taken_by", &cut_row::taken_by},
        ::ores::utility::codec::field{"taken_at", &cut_row::taken_at},
        ::ores::utility::codec::field{"approved_by", &cut_row::approved_by},
        ::ores::utility::codec::field{"approved_at", &cut_row::approved_at},
        ::ores::utility::codec::field{"refused_at", &cut_row::refused_at},
        ::ores::utility::codec::field{"requires_authorisation", &cut_row::requires_authorisation},
        ::ores::utility::codec::field{"output_is_indicative", &cut_row::output_is_indicative},
        ::ores::utility::codec::field{"take_ordinal", &cut_row::take_ordinal},
        ::ores::utility::codec::field{"run_count", &cut_row::run_count},
        ::ores::utility::codec::field{"superseded_by_id", &cut_row::superseded_by_id},
    };
}

/**
 * @brief The members of list_cut_rows_response, named as the wire names them and in the order
 * the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<list_cut_rows_response>) {
    return ::ores::utility::codec::field_list{
        ::ores::utility::codec::field{"result", &list_cut_rows_response::result},
        ::ores::utility::codec::field{"rows", &list_cut_rows_response::rows},
        ::ores::utility::codec::field{"total", &list_cut_rows_response::total},
    };
}

/**
 * @brief The members of get_cut_record_request, named as the wire names them and in the order
 * the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<get_cut_record_request>) {
    return ::ores::utility::codec::field_list{
        ::ores::utility::codec::field{"cut_id", &get_cut_record_request::cut_id},
    };
}

/**
 * @brief The members of get_cut_record_response, named as the wire names them and in the order
 * the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<get_cut_record_response>) {
    return ::ores::utility::codec::field_list{
        ::ores::utility::codec::field{"result", &get_cut_record_response::result},
        ::ores::utility::codec::field{"cut", &get_cut_record_response::cut},
        ::ores::utility::codec::field{"kind", &get_cut_record_response::kind},
        ::ores::utility::codec::field{"label", &get_cut_record_response::label},
        ::ores::utility::codec::field{"state", &get_cut_record_response::state},
        ::ores::utility::codec::field{"superseded_by_id",
                                      &get_cut_record_response::superseded_by_id},
        ::ores::utility::codec::field{"gaps", &get_cut_record_response::gaps},
        ::ores::utility::codec::field{"run_count", &get_cut_record_response::run_count},
        ::ores::utility::codec::field{"detail", &get_cut_record_response::detail},
    };
}

/**
 * @brief The members of take_cut_request, named as the wire names them and in the order
 * the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<take_cut_request>) {
    return ::ores::utility::codec::field_list{
        ::ores::utility::codec::field{"kind_code", &take_cut_request::kind_code},
        ::ores::utility::codec::field{"scope_code", &take_cut_request::scope_code},
        ::ores::utility::codec::field{"business_centre_code",
                                      &take_cut_request::business_centre_code},
        ::ores::utility::codec::field{"timepoint", &take_cut_request::timepoint},
        ::ores::utility::codec::field{"timepoint_timezone", &take_cut_request::timepoint_timezone},
        ::ores::utility::codec::field{"cut_time_code", &take_cut_request::cut_time_code},
        ::ores::utility::codec::field{"reason", &take_cut_request::reason},
        ::ores::utility::codec::field{"preview", &take_cut_request::preview},
    };
}

/**
 * @brief The members of cut_body_part, named as the wire names them and in the order
 * the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<cut_body_part>) {
    return ::ores::utility::codec::field_list{
        ::ores::utility::codec::field{"part_code", &cut_body_part::part_code},
        ::ores::utility::codec::field{"state", &cut_body_part::state},
        ::ores::utility::codec::field{"summary", &cut_body_part::summary},
        ::ores::utility::codec::field{"reference", &cut_body_part::reference},
        ::ores::utility::codec::field{"item", &cut_body_part::item},
        ::ores::utility::codec::field{"reason", &cut_body_part::reason},
        ::ores::utility::codec::field{"remedy", &cut_body_part::remedy},
        ::ores::utility::codec::field{"snapshot_note", &cut_body_part::snapshot_note},
    };
}

/**
 * @brief The members of cut_authorisation_subject, named as the wire names them and in the order
 * the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<cut_authorisation_subject>) {
    return ::ores::utility::codec::field_list{
        ::ores::utility::codec::field{"request_id", &cut_authorisation_subject::request_id},
        ::ores::utility::codec::field{"cut_id", &cut_authorisation_subject::cut_id},
        ::ores::utility::codec::field{"label", &cut_authorisation_subject::label},
        ::ores::utility::codec::field{"kind_code", &cut_authorisation_subject::kind_code},
        ::ores::utility::codec::field{"kind_name", &cut_authorisation_subject::kind_name},
        ::ores::utility::codec::field{"timepoint", &cut_authorisation_subject::timepoint},
        ::ores::utility::codec::field{"timepoint_timezone",
                                      &cut_authorisation_subject::timepoint_timezone},
        ::ores::utility::codec::field{"scope_code", &cut_authorisation_subject::scope_code},
        ::ores::utility::codec::field{"business_centre_code",
                                      &cut_authorisation_subject::business_centre_code},
        ::ores::utility::codec::field{"state", &cut_authorisation_subject::state},
        ::ores::utility::codec::field{"deal_count", &cut_authorisation_subject::deal_count},
        ::ores::utility::codec::field{"market_data_set_count",
                                      &cut_authorisation_subject::market_data_set_count},
        ::ores::utility::codec::field{"gap_count", &cut_authorisation_subject::gap_count},
        ::ores::utility::codec::field{"applied_by", &cut_authorisation_subject::applied_by},
        ::ores::utility::codec::field{"applied_at", &cut_authorisation_subject::applied_at},
    };
}

/**
 * @brief The members of list_cut_authorisation_subjects_request, named as the wire names them and
 * in the order the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto
wire_fields(std::type_identity<list_cut_authorisation_subjects_request>) {
    return ::ores::utility::codec::field_list{
        ::ores::utility::codec::field{"request_ids",
                                      &list_cut_authorisation_subjects_request::request_ids},
    };
}

/**
 * @brief The members of list_cut_authorisation_subjects_response, named as the wire names them and
 * in the order the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto
wire_fields(std::type_identity<list_cut_authorisation_subjects_response>) {
    return ::ores::utility::codec::field_list{
        ::ores::utility::codec::field{"result", &list_cut_authorisation_subjects_response::result},
        ::ores::utility::codec::field{"subjects",
                                      &list_cut_authorisation_subjects_response::subjects},
    };
}

/**
 * @brief The members of take_cut_response, named as the wire names them and in the order
 * the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<take_cut_response>) {
    return ::ores::utility::codec::field_list{
        ::ores::utility::codec::field{"result", &take_cut_response::result},
        ::ores::utility::codec::field{"cut_id", &take_cut_response::cut_id},
        ::ores::utility::codec::field{"cut_label", &take_cut_response::cut_label},
        ::ores::utility::codec::field{"cut_state", &take_cut_response::cut_state},
        ::ores::utility::codec::field{"requires_authorisation",
                                      &take_cut_response::requires_authorisation},
        ::ores::utility::codec::field{"output_is_indicative",
                                      &take_cut_response::output_is_indicative},
        ::ores::utility::codec::field{"retention_months", &take_cut_response::retention_months},
        ::ores::utility::codec::field{"retention_destination_code",
                                      &take_cut_response::retention_destination_code},
        ::ores::utility::codec::field{"approval_request_id",
                                      &take_cut_response::approval_request_id},
        ::ores::utility::codec::field{"approval_kind_code", &take_cut_response::approval_kind_code},
        ::ores::utility::codec::field{"approval_kind_name", &take_cut_response::approval_kind_name},
        ::ores::utility::codec::field{"decide_permission_code",
                                      &take_cut_response::decide_permission_code},
        ::ores::utility::codec::field{"parts", &take_cut_response::parts},
        ::ores::utility::codec::field{"gaps", &take_cut_response::gaps},
        ::ores::utility::codec::field{"deal_count", &take_cut_response::deal_count},
        ::ores::utility::codec::field{"market_data_set_count",
                                      &take_cut_response::market_data_set_count},
        ::ores::utility::codec::field{"reference_data_version",
                                      &take_cut_response::reference_data_version},
        ::ores::utility::codec::field{"engine_version", &take_cut_response::engine_version},
        ::ores::utility::codec::field{"code_version", &take_cut_response::code_version},
    };
}

/**
 * @brief The members of market_readiness_gap, named as the wire names them and in the order
 * the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<market_readiness_gap>) {
    return ::ores::utility::codec::field_list{
        ::ores::utility::codec::field{"oresmd_uri", &market_readiness_gap::oresmd_uri},
        ::ores::utility::codec::field{"gap_cause", &market_readiness_gap::gap_cause},
        ::ores::utility::codec::field{"remedy_code", &market_readiness_gap::remedy_code},
    };
}

/**
 * @brief The members of market_readiness_trade, named as the wire names them and in the order
 * the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<market_readiness_trade>) {
    return ::ores::utility::codec::field_list{
        ::ores::utility::codec::field{"book_id", &market_readiness_trade::book_id},
        ::ores::utility::codec::field{"trade_id", &market_readiness_trade::trade_id},
        ::ores::utility::codec::field{"complete", &market_readiness_trade::complete},
        ::ores::utility::codec::field{"gaps", &market_readiness_trade::gaps},
    };
}

/**
 * @brief The members of market_readiness_book, named as the wire names them and in the order
 * the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<market_readiness_book>) {
    return ::ores::utility::codec::field_list{
        ::ores::utility::codec::field{"book_id", &market_readiness_book::book_id},
        ::ores::utility::codec::field{"booked", &market_readiness_book::booked},
        ::ores::utility::codec::field{"complete", &market_readiness_book::complete},
        ::ores::utility::codec::field{"excluded", &market_readiness_book::excluded},
    };
}

/**
 * @brief The members of market_readiness_break, named as the wire names them and in the order
 * the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<market_readiness_break>) {
    return ::ores::utility::codec::field_list{
        ::ores::utility::codec::field{"gap_cause", &market_readiness_break::gap_cause},
        ::ores::utility::codec::field{"remedy_code", &market_readiness_break::remedy_code},
        ::ores::utility::codec::field{"addresses", &market_readiness_break::addresses},
        ::ores::utility::codec::field{"trades", &market_readiness_break::trades},
        ::ores::utility::codec::field{"books", &market_readiness_break::books},
        ::ores::utility::codec::field{"trades_freed", &market_readiness_break::trades_freed},
    };
}

/**
 * @brief The members of get_market_readiness_request, named as the wire names them and in the order
 * the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<get_market_readiness_request>) {
    return ::ores::utility::codec::field_list{
        ::ores::utility::codec::field{"book_ids", &get_market_readiness_request::book_ids},
        ::ores::utility::codec::field{"as_of", &get_market_readiness_request::as_of},
    };
}

/**
 * @brief The members of get_market_readiness_response, named as the wire names them and in the
 * order the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<get_market_readiness_response>) {
    return ::ores::utility::codec::field_list{
        ::ores::utility::codec::field{"result", &get_market_readiness_response::result},
        ::ores::utility::codec::field{"booked", &get_market_readiness_response::booked},
        ::ores::utility::codec::field{"complete", &get_market_readiness_response::complete},
        ::ores::utility::codec::field{"excluded", &get_market_readiness_response::excluded},
        ::ores::utility::codec::field{"breaks", &get_market_readiness_response::breaks},
        ::ores::utility::codec::field{"books", &get_market_readiness_response::books},
        ::ores::utility::codec::field{"trades", &get_market_readiness_response::trades},
    };
}

}
namespace ores::utility::codec {

template <>
struct ORES_REPORTING_API_EXPORT
    wire_traits<ores::reporting::messaging::trigger_report_instance_request> {
    static constexpr bool is_generated = true;

    static std::string
    write_json(const ores::reporting::messaging::trigger_report_instance_request& v);
    static ores::reporting::messaging::trigger_report_instance_request
    read_json(std::string_view text);
    static std::string
    write_msgpack(const ores::reporting::messaging::trigger_report_instance_request& v);
    static ores::reporting::messaging::trigger_report_instance_request
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_REPORTING_API_EXPORT
    wire_traits<ores::reporting::messaging::trigger_report_instance_response> {
    static constexpr bool is_generated = true;

    static std::string
    write_json(const ores::reporting::messaging::trigger_report_instance_response& v);
    static ores::reporting::messaging::trigger_report_instance_response
    read_json(std::string_view text);
    static std::string
    write_msgpack(const ores::reporting::messaging::trigger_report_instance_response& v);
    static ores::reporting::messaging::trigger_report_instance_response
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_REPORTING_API_EXPORT wire_traits<ores::reporting::messaging::get_run_health_request> {
    static constexpr bool is_generated = true;

    static std::string write_json(const ores::reporting::messaging::get_run_health_request& v);
    static ores::reporting::messaging::get_run_health_request read_json(std::string_view text);
    static std::string write_msgpack(const ores::reporting::messaging::get_run_health_request& v);
    static ores::reporting::messaging::get_run_health_request
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_REPORTING_API_EXPORT wire_traits<ores::reporting::messaging::get_run_health_response> {
    static constexpr bool is_generated = true;

    static std::string write_json(const ores::reporting::messaging::get_run_health_response& v);
    static ores::reporting::messaging::get_run_health_response read_json(std::string_view text);
    static std::string write_msgpack(const ores::reporting::messaging::get_run_health_response& v);
    static ores::reporting::messaging::get_run_health_response
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_REPORTING_API_EXPORT
    wire_traits<ores::reporting::messaging::record_run_pricing_request> {
    static constexpr bool is_generated = true;

    static std::string write_json(const ores::reporting::messaging::record_run_pricing_request& v);
    static ores::reporting::messaging::record_run_pricing_request read_json(std::string_view text);
    static std::string
    write_msgpack(const ores::reporting::messaging::record_run_pricing_request& v);
    static ores::reporting::messaging::record_run_pricing_request
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_REPORTING_API_EXPORT
    wire_traits<ores::reporting::messaging::record_run_pricing_response> {
    static constexpr bool is_generated = true;

    static std::string write_json(const ores::reporting::messaging::record_run_pricing_response& v);
    static ores::reporting::messaging::record_run_pricing_response read_json(std::string_view text);
    static std::string
    write_msgpack(const ores::reporting::messaging::record_run_pricing_response& v);
    static ores::reporting::messaging::record_run_pricing_response
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_REPORTING_API_EXPORT
    wire_traits<ores::reporting::messaging::schedule_report_definitions_request> {
    static constexpr bool is_generated = true;

    static std::string
    write_json(const ores::reporting::messaging::schedule_report_definitions_request& v);
    static ores::reporting::messaging::schedule_report_definitions_request
    read_json(std::string_view text);
    static std::string
    write_msgpack(const ores::reporting::messaging::schedule_report_definitions_request& v);
    static ores::reporting::messaging::schedule_report_definitions_request
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_REPORTING_API_EXPORT
    wire_traits<ores::reporting::messaging::schedule_report_definitions_response> {
    static constexpr bool is_generated = true;

    static std::string
    write_json(const ores::reporting::messaging::schedule_report_definitions_response& v);
    static ores::reporting::messaging::schedule_report_definitions_response
    read_json(std::string_view text);
    static std::string
    write_msgpack(const ores::reporting::messaging::schedule_report_definitions_response& v);
    static ores::reporting::messaging::schedule_report_definitions_response
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_REPORTING_API_EXPORT
    wire_traits<ores::reporting::messaging::unschedule_report_definitions_request> {
    static constexpr bool is_generated = true;

    static std::string
    write_json(const ores::reporting::messaging::unschedule_report_definitions_request& v);
    static ores::reporting::messaging::unschedule_report_definitions_request
    read_json(std::string_view text);
    static std::string
    write_msgpack(const ores::reporting::messaging::unschedule_report_definitions_request& v);
    static ores::reporting::messaging::unschedule_report_definitions_request
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_REPORTING_API_EXPORT
    wire_traits<ores::reporting::messaging::unschedule_report_definitions_response> {
    static constexpr bool is_generated = true;

    static std::string
    write_json(const ores::reporting::messaging::unschedule_report_definitions_response& v);
    static ores::reporting::messaging::unschedule_report_definitions_response
    read_json(std::string_view text);
    static std::string
    write_msgpack(const ores::reporting::messaging::unschedule_report_definitions_response& v);
    static ores::reporting::messaging::unschedule_report_definitions_response
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_REPORTING_API_EXPORT
    wire_traits<ores::reporting::messaging::publish_report_definitions_from_dq_request> {
    static constexpr bool is_generated = true;

    static std::string
    write_json(const ores::reporting::messaging::publish_report_definitions_from_dq_request& v);
    static ores::reporting::messaging::publish_report_definitions_from_dq_request
    read_json(std::string_view text);
    static std::string
    write_msgpack(const ores::reporting::messaging::publish_report_definitions_from_dq_request& v);
    static ores::reporting::messaging::publish_report_definitions_from_dq_request
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_REPORTING_API_EXPORT
    wire_traits<ores::reporting::messaging::publish_risk_report_configs_from_dq_request> {
    static constexpr bool is_generated = true;

    static std::string
    write_json(const ores::reporting::messaging::publish_risk_report_configs_from_dq_request& v);
    static ores::reporting::messaging::publish_risk_report_configs_from_dq_request
    read_json(std::string_view text);
    static std::string
    write_msgpack(const ores::reporting::messaging::publish_risk_report_configs_from_dq_request& v);
    static ores::reporting::messaging::publish_risk_report_configs_from_dq_request
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_REPORTING_API_EXPORT
    wire_traits<ores::reporting::messaging::publish_engine_settings_from_dq_request> {
    static constexpr bool is_generated = true;

    static std::string
    write_json(const ores::reporting::messaging::publish_engine_settings_from_dq_request& v);
    static ores::reporting::messaging::publish_engine_settings_from_dq_request
    read_json(std::string_view text);
    static std::string
    write_msgpack(const ores::reporting::messaging::publish_engine_settings_from_dq_request& v);
    static ores::reporting::messaging::publish_engine_settings_from_dq_request
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_REPORTING_API_EXPORT
    wire_traits<ores::reporting::messaging::resolve_market_readiness_request> {
    static constexpr bool is_generated = true;

    static std::string
    write_json(const ores::reporting::messaging::resolve_market_readiness_request& v);
    static ores::reporting::messaging::resolve_market_readiness_request
    read_json(std::string_view text);
    static std::string
    write_msgpack(const ores::reporting::messaging::resolve_market_readiness_request& v);
    static ores::reporting::messaging::resolve_market_readiness_request
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_REPORTING_API_EXPORT
    wire_traits<ores::reporting::messaging::resolve_market_readiness_result> {
    static constexpr bool is_generated = true;

    static std::string
    write_json(const ores::reporting::messaging::resolve_market_readiness_result& v);
    static ores::reporting::messaging::resolve_market_readiness_result
    read_json(std::string_view text);
    static std::string
    write_msgpack(const ores::reporting::messaging::resolve_market_readiness_result& v);
    static ores::reporting::messaging::resolve_market_readiness_result
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_REPORTING_API_EXPORT wire_traits<ores::reporting::messaging::gather_trades_request> {
    static constexpr bool is_generated = true;

    static std::string write_json(const ores::reporting::messaging::gather_trades_request& v);
    static ores::reporting::messaging::gather_trades_request read_json(std::string_view text);
    static std::string write_msgpack(const ores::reporting::messaging::gather_trades_request& v);
    static ores::reporting::messaging::gather_trades_request
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_REPORTING_API_EXPORT wire_traits<ores::reporting::messaging::gather_trades_result> {
    static constexpr bool is_generated = true;

    static std::string write_json(const ores::reporting::messaging::gather_trades_result& v);
    static ores::reporting::messaging::gather_trades_result read_json(std::string_view text);
    static std::string write_msgpack(const ores::reporting::messaging::gather_trades_result& v);
    static ores::reporting::messaging::gather_trades_result
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_REPORTING_API_EXPORT
    wire_traits<ores::reporting::messaging::gather_market_data_request> {
    static constexpr bool is_generated = true;

    static std::string write_json(const ores::reporting::messaging::gather_market_data_request& v);
    static ores::reporting::messaging::gather_market_data_request read_json(std::string_view text);
    static std::string
    write_msgpack(const ores::reporting::messaging::gather_market_data_request& v);
    static ores::reporting::messaging::gather_market_data_request
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_REPORTING_API_EXPORT
    wire_traits<ores::reporting::messaging::gather_market_data_result> {
    static constexpr bool is_generated = true;

    static std::string write_json(const ores::reporting::messaging::gather_market_data_result& v);
    static ores::reporting::messaging::gather_market_data_result read_json(std::string_view text);
    static std::string
    write_msgpack(const ores::reporting::messaging::gather_market_data_result& v);
    static ores::reporting::messaging::gather_market_data_result
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_REPORTING_API_EXPORT wire_traits<ores::reporting::messaging::assemble_bundle_request> {
    static constexpr bool is_generated = true;

    static std::string write_json(const ores::reporting::messaging::assemble_bundle_request& v);
    static ores::reporting::messaging::assemble_bundle_request read_json(std::string_view text);
    static std::string write_msgpack(const ores::reporting::messaging::assemble_bundle_request& v);
    static ores::reporting::messaging::assemble_bundle_request
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_REPORTING_API_EXPORT wire_traits<ores::reporting::messaging::assemble_bundle_result> {
    static constexpr bool is_generated = true;

    static std::string write_json(const ores::reporting::messaging::assemble_bundle_result& v);
    static ores::reporting::messaging::assemble_bundle_result read_json(std::string_view text);
    static std::string write_msgpack(const ores::reporting::messaging::assemble_bundle_result& v);
    static ores::reporting::messaging::assemble_bundle_result
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_REPORTING_API_EXPORT
    wire_traits<ores::reporting::messaging::prepare_ore_package_request> {
    static constexpr bool is_generated = true;

    static std::string write_json(const ores::reporting::messaging::prepare_ore_package_request& v);
    static ores::reporting::messaging::prepare_ore_package_request read_json(std::string_view text);
    static std::string
    write_msgpack(const ores::reporting::messaging::prepare_ore_package_request& v);
    static ores::reporting::messaging::prepare_ore_package_request
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_REPORTING_API_EXPORT
    wire_traits<ores::reporting::messaging::prepare_ore_package_result> {
    static constexpr bool is_generated = true;

    static std::string write_json(const ores::reporting::messaging::prepare_ore_package_result& v);
    static ores::reporting::messaging::prepare_ore_package_result read_json(std::string_view text);
    static std::string
    write_msgpack(const ores::reporting::messaging::prepare_ore_package_result& v);
    static ores::reporting::messaging::prepare_ore_package_result
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_REPORTING_API_EXPORT wire_traits<ores::reporting::messaging::submit_compute_request> {
    static constexpr bool is_generated = true;

    static std::string write_json(const ores::reporting::messaging::submit_compute_request& v);
    static ores::reporting::messaging::submit_compute_request read_json(std::string_view text);
    static std::string write_msgpack(const ores::reporting::messaging::submit_compute_request& v);
    static ores::reporting::messaging::submit_compute_request
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_REPORTING_API_EXPORT wire_traits<ores::reporting::messaging::submit_compute_result> {
    static constexpr bool is_generated = true;

    static std::string write_json(const ores::reporting::messaging::submit_compute_result& v);
    static ores::reporting::messaging::submit_compute_result read_json(std::string_view text);
    static std::string write_msgpack(const ores::reporting::messaging::submit_compute_result& v);
    static ores::reporting::messaging::submit_compute_result
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_REPORTING_API_EXPORT
    wire_traits<ores::reporting::messaging::collect_compute_results_request> {
    static constexpr bool is_generated = true;

    static std::string
    write_json(const ores::reporting::messaging::collect_compute_results_request& v);
    static ores::reporting::messaging::collect_compute_results_request
    read_json(std::string_view text);
    static std::string
    write_msgpack(const ores::reporting::messaging::collect_compute_results_request& v);
    static ores::reporting::messaging::collect_compute_results_request
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_REPORTING_API_EXPORT
    wire_traits<ores::reporting::messaging::collect_compute_results_result> {
    static constexpr bool is_generated = true;

    static std::string
    write_json(const ores::reporting::messaging::collect_compute_results_result& v);
    static ores::reporting::messaging::collect_compute_results_result
    read_json(std::string_view text);
    static std::string
    write_msgpack(const ores::reporting::messaging::collect_compute_results_result& v);
    static ores::reporting::messaging::collect_compute_results_result
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_REPORTING_API_EXPORT
    wire_traits<ores::reporting::messaging::post_process_results_request> {
    static constexpr bool is_generated = true;

    static std::string
    write_json(const ores::reporting::messaging::post_process_results_request& v);
    static ores::reporting::messaging::post_process_results_request
    read_json(std::string_view text);
    static std::string
    write_msgpack(const ores::reporting::messaging::post_process_results_request& v);
    static ores::reporting::messaging::post_process_results_request
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_REPORTING_API_EXPORT
    wire_traits<ores::reporting::messaging::post_process_results_result> {
    static constexpr bool is_generated = true;

    static std::string write_json(const ores::reporting::messaging::post_process_results_result& v);
    static ores::reporting::messaging::post_process_results_result read_json(std::string_view text);
    static std::string
    write_msgpack(const ores::reporting::messaging::post_process_results_result& v);
    static ores::reporting::messaging::post_process_results_result
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_REPORTING_API_EXPORT wire_traits<ores::reporting::messaging::finalise_report_request> {
    static constexpr bool is_generated = true;

    static std::string write_json(const ores::reporting::messaging::finalise_report_request& v);
    static ores::reporting::messaging::finalise_report_request read_json(std::string_view text);
    static std::string write_msgpack(const ores::reporting::messaging::finalise_report_request& v);
    static ores::reporting::messaging::finalise_report_request
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_REPORTING_API_EXPORT wire_traits<ores::reporting::messaging::finalise_report_result> {
    static constexpr bool is_generated = true;

    static std::string write_json(const ores::reporting::messaging::finalise_report_result& v);
    static ores::reporting::messaging::finalise_report_result read_json(std::string_view text);
    static std::string write_msgpack(const ores::reporting::messaging::finalise_report_result& v);
    static ores::reporting::messaging::finalise_report_result
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_REPORTING_API_EXPORT wire_traits<ores::reporting::messaging::fail_report_request> {
    static constexpr bool is_generated = true;

    static std::string write_json(const ores::reporting::messaging::fail_report_request& v);
    static ores::reporting::messaging::fail_report_request read_json(std::string_view text);
    static std::string write_msgpack(const ores::reporting::messaging::fail_report_request& v);
    static ores::reporting::messaging::fail_report_request
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_REPORTING_API_EXPORT wire_traits<ores::reporting::messaging::fail_report_result> {
    static constexpr bool is_generated = true;

    static std::string write_json(const ores::reporting::messaging::fail_report_result& v);
    static ores::reporting::messaging::fail_report_result read_json(std::string_view text);
    static std::string write_msgpack(const ores::reporting::messaging::fail_report_result& v);
    static ores::reporting::messaging::fail_report_result
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_REPORTING_API_EXPORT wire_traits<ores::reporting::messaging::report_execution_request> {
    static constexpr bool is_generated = true;

    static std::string write_json(const ores::reporting::messaging::report_execution_request& v);
    static ores::reporting::messaging::report_execution_request read_json(std::string_view text);
    static std::string write_msgpack(const ores::reporting::messaging::report_execution_request& v);
    static ores::reporting::messaging::report_execution_request
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_REPORTING_API_EXPORT
    wire_traits<ores::reporting::messaging::resolve_prepared_input_request> {
    static constexpr bool is_generated = true;

    static std::string
    write_json(const ores::reporting::messaging::resolve_prepared_input_request& v);
    static ores::reporting::messaging::resolve_prepared_input_request
    read_json(std::string_view text);
    static std::string
    write_msgpack(const ores::reporting::messaging::resolve_prepared_input_request& v);
    static ores::reporting::messaging::resolve_prepared_input_request
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_REPORTING_API_EXPORT
    wire_traits<ores::reporting::messaging::ignore_compute_results_request> {
    static constexpr bool is_generated = true;

    static std::string
    write_json(const ores::reporting::messaging::ignore_compute_results_request& v);
    static ores::reporting::messaging::ignore_compute_results_request
    read_json(std::string_view text);
    static std::string
    write_msgpack(const ores::reporting::messaging::ignore_compute_results_request& v);
    static ores::reporting::messaging::ignore_compute_results_request
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_REPORTING_API_EXPORT wire_traits<ores::reporting::messaging::definition_next_fire> {
    static constexpr bool is_generated = true;

    static std::string write_json(const ores::reporting::messaging::definition_next_fire& v);
    static ores::reporting::messaging::definition_next_fire read_json(std::string_view text);
    static std::string write_msgpack(const ores::reporting::messaging::definition_next_fire& v);
    static ores::reporting::messaging::definition_next_fire
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_REPORTING_API_EXPORT wire_traits<ores::reporting::messaging::get_next_fire_request> {
    static constexpr bool is_generated = true;

    static std::string write_json(const ores::reporting::messaging::get_next_fire_request& v);
    static ores::reporting::messaging::get_next_fire_request read_json(std::string_view text);
    static std::string write_msgpack(const ores::reporting::messaging::get_next_fire_request& v);
    static ores::reporting::messaging::get_next_fire_request
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_REPORTING_API_EXPORT wire_traits<ores::reporting::messaging::get_next_fire_response> {
    static constexpr bool is_generated = true;

    static std::string write_json(const ores::reporting::messaging::get_next_fire_response& v);
    static ores::reporting::messaging::get_next_fire_response read_json(std::string_view text);
    static std::string write_msgpack(const ores::reporting::messaging::get_next_fire_response& v);
    static ores::reporting::messaging::get_next_fire_response
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_REPORTING_API_EXPORT wire_traits<ores::reporting::messaging::resolve_cut_request> {
    static constexpr bool is_generated = true;

    static std::string write_json(const ores::reporting::messaging::resolve_cut_request& v);
    static ores::reporting::messaging::resolve_cut_request read_json(std::string_view text);
    static std::string write_msgpack(const ores::reporting::messaging::resolve_cut_request& v);
    static ores::reporting::messaging::resolve_cut_request
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_REPORTING_API_EXPORT wire_traits<ores::reporting::messaging::resolve_cut_response> {
    static constexpr bool is_generated = true;

    static std::string write_json(const ores::reporting::messaging::resolve_cut_response& v);
    static ores::reporting::messaging::resolve_cut_response read_json(std::string_view text);
    static std::string write_msgpack(const ores::reporting::messaging::resolve_cut_response& v);
    static ores::reporting::messaging::resolve_cut_response
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_REPORTING_API_EXPORT wire_traits<ores::reporting::messaging::list_cut_rows_request> {
    static constexpr bool is_generated = true;

    static std::string write_json(const ores::reporting::messaging::list_cut_rows_request& v);
    static ores::reporting::messaging::list_cut_rows_request read_json(std::string_view text);
    static std::string write_msgpack(const ores::reporting::messaging::list_cut_rows_request& v);
    static ores::reporting::messaging::list_cut_rows_request
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_REPORTING_API_EXPORT wire_traits<ores::reporting::messaging::cut_row> {
    static constexpr bool is_generated = true;

    static std::string write_json(const ores::reporting::messaging::cut_row& v);
    static ores::reporting::messaging::cut_row read_json(std::string_view text);
    static std::string write_msgpack(const ores::reporting::messaging::cut_row& v);
    static ores::reporting::messaging::cut_row read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_REPORTING_API_EXPORT wire_traits<ores::reporting::messaging::list_cut_rows_response> {
    static constexpr bool is_generated = true;

    static std::string write_json(const ores::reporting::messaging::list_cut_rows_response& v);
    static ores::reporting::messaging::list_cut_rows_response read_json(std::string_view text);
    static std::string write_msgpack(const ores::reporting::messaging::list_cut_rows_response& v);
    static ores::reporting::messaging::list_cut_rows_response
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_REPORTING_API_EXPORT wire_traits<ores::reporting::messaging::get_cut_record_request> {
    static constexpr bool is_generated = true;

    static std::string write_json(const ores::reporting::messaging::get_cut_record_request& v);
    static ores::reporting::messaging::get_cut_record_request read_json(std::string_view text);
    static std::string write_msgpack(const ores::reporting::messaging::get_cut_record_request& v);
    static ores::reporting::messaging::get_cut_record_request
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_REPORTING_API_EXPORT wire_traits<ores::reporting::messaging::get_cut_record_response> {
    static constexpr bool is_generated = true;

    static std::string write_json(const ores::reporting::messaging::get_cut_record_response& v);
    static ores::reporting::messaging::get_cut_record_response read_json(std::string_view text);
    static std::string write_msgpack(const ores::reporting::messaging::get_cut_record_response& v);
    static ores::reporting::messaging::get_cut_record_response
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_REPORTING_API_EXPORT wire_traits<ores::reporting::messaging::take_cut_request> {
    static constexpr bool is_generated = true;

    static std::string write_json(const ores::reporting::messaging::take_cut_request& v);
    static ores::reporting::messaging::take_cut_request read_json(std::string_view text);
    static std::string write_msgpack(const ores::reporting::messaging::take_cut_request& v);
    static ores::reporting::messaging::take_cut_request
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_REPORTING_API_EXPORT wire_traits<ores::reporting::messaging::cut_body_part> {
    static constexpr bool is_generated = true;

    static std::string write_json(const ores::reporting::messaging::cut_body_part& v);
    static ores::reporting::messaging::cut_body_part read_json(std::string_view text);
    static std::string write_msgpack(const ores::reporting::messaging::cut_body_part& v);
    static ores::reporting::messaging::cut_body_part read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_REPORTING_API_EXPORT
    wire_traits<ores::reporting::messaging::cut_authorisation_subject> {
    static constexpr bool is_generated = true;

    static std::string write_json(const ores::reporting::messaging::cut_authorisation_subject& v);
    static ores::reporting::messaging::cut_authorisation_subject read_json(std::string_view text);
    static std::string
    write_msgpack(const ores::reporting::messaging::cut_authorisation_subject& v);
    static ores::reporting::messaging::cut_authorisation_subject
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_REPORTING_API_EXPORT
    wire_traits<ores::reporting::messaging::list_cut_authorisation_subjects_request> {
    static constexpr bool is_generated = true;

    static std::string
    write_json(const ores::reporting::messaging::list_cut_authorisation_subjects_request& v);
    static ores::reporting::messaging::list_cut_authorisation_subjects_request
    read_json(std::string_view text);
    static std::string
    write_msgpack(const ores::reporting::messaging::list_cut_authorisation_subjects_request& v);
    static ores::reporting::messaging::list_cut_authorisation_subjects_request
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_REPORTING_API_EXPORT
    wire_traits<ores::reporting::messaging::list_cut_authorisation_subjects_response> {
    static constexpr bool is_generated = true;

    static std::string
    write_json(const ores::reporting::messaging::list_cut_authorisation_subjects_response& v);
    static ores::reporting::messaging::list_cut_authorisation_subjects_response
    read_json(std::string_view text);
    static std::string
    write_msgpack(const ores::reporting::messaging::list_cut_authorisation_subjects_response& v);
    static ores::reporting::messaging::list_cut_authorisation_subjects_response
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_REPORTING_API_EXPORT wire_traits<ores::reporting::messaging::take_cut_response> {
    static constexpr bool is_generated = true;

    static std::string write_json(const ores::reporting::messaging::take_cut_response& v);
    static ores::reporting::messaging::take_cut_response read_json(std::string_view text);
    static std::string write_msgpack(const ores::reporting::messaging::take_cut_response& v);
    static ores::reporting::messaging::take_cut_response
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_REPORTING_API_EXPORT wire_traits<ores::reporting::messaging::market_readiness_gap> {
    static constexpr bool is_generated = true;

    static std::string write_json(const ores::reporting::messaging::market_readiness_gap& v);
    static ores::reporting::messaging::market_readiness_gap read_json(std::string_view text);
    static std::string write_msgpack(const ores::reporting::messaging::market_readiness_gap& v);
    static ores::reporting::messaging::market_readiness_gap
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_REPORTING_API_EXPORT wire_traits<ores::reporting::messaging::market_readiness_trade> {
    static constexpr bool is_generated = true;

    static std::string write_json(const ores::reporting::messaging::market_readiness_trade& v);
    static ores::reporting::messaging::market_readiness_trade read_json(std::string_view text);
    static std::string write_msgpack(const ores::reporting::messaging::market_readiness_trade& v);
    static ores::reporting::messaging::market_readiness_trade
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_REPORTING_API_EXPORT wire_traits<ores::reporting::messaging::market_readiness_book> {
    static constexpr bool is_generated = true;

    static std::string write_json(const ores::reporting::messaging::market_readiness_book& v);
    static ores::reporting::messaging::market_readiness_book read_json(std::string_view text);
    static std::string write_msgpack(const ores::reporting::messaging::market_readiness_book& v);
    static ores::reporting::messaging::market_readiness_book
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_REPORTING_API_EXPORT wire_traits<ores::reporting::messaging::market_readiness_break> {
    static constexpr bool is_generated = true;

    static std::string write_json(const ores::reporting::messaging::market_readiness_break& v);
    static ores::reporting::messaging::market_readiness_break read_json(std::string_view text);
    static std::string write_msgpack(const ores::reporting::messaging::market_readiness_break& v);
    static ores::reporting::messaging::market_readiness_break
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_REPORTING_API_EXPORT
    wire_traits<ores::reporting::messaging::get_market_readiness_request> {
    static constexpr bool is_generated = true;

    static std::string
    write_json(const ores::reporting::messaging::get_market_readiness_request& v);
    static ores::reporting::messaging::get_market_readiness_request
    read_json(std::string_view text);
    static std::string
    write_msgpack(const ores::reporting::messaging::get_market_readiness_request& v);
    static ores::reporting::messaging::get_market_readiness_request
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_REPORTING_API_EXPORT
    wire_traits<ores::reporting::messaging::get_market_readiness_response> {
    static constexpr bool is_generated = true;

    static std::string
    write_json(const ores::reporting::messaging::get_market_readiness_response& v);
    static ores::reporting::messaging::get_market_readiness_response
    read_json(std::string_view text);
    static std::string
    write_msgpack(const ores::reporting::messaging::get_market_readiness_response& v);
    static ores::reporting::messaging::get_market_readiness_response
    read_msgpack(std::span<const std::byte> data);
};
}


#endif
