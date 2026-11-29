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
#ifndef ORES_WORKFLOW_API_MESSAGING_WORKFLOW_PROTOCOL_HPP
#define ORES_WORKFLOW_API_MESSAGING_WORKFLOW_PROTOCOL_HPP

#include "ores.utility/codec/wire_fields.hpp"
#include "ores.utility/codec/wire_traits_fwd.hpp"
#include "ores.workflow.api/export.hpp"
#include "ores.workflow.api/messaging/workflow_vocabulary.hpp"
#include <cstddef>
#include <optional>
#include <span>
#include <string>
#include <string_view>
#include <tuple>
#include <vector>

namespace ores::workflow::messaging {

/**
 * @brief A single structured log entry emitted by a step handler.
 *
 * Entries are stored as a JSON array in workflow_step.step_log_json and
 * surfaced in the workflow instance detail dialog.  The context field
 * carries item-level identifiers (trade ID, filename, etc.) so the user
 * can locate the source of each message.
 */
struct step_log_entry {
    ores::workflow::messaging::step_log_level level =
        ores::workflow::messaging::step_log_level::info;
    std::string message;
    std::string context;

    friend bool operator==(const step_log_entry&, const step_log_entry&) = default;
};

/**
 * @brief Fire-and-forget event published by domain services on step completion.
 *
 * Published to workflow.v1.ops.step_completed by any domain service that
 * participates in a workflow. The workflow engine subscribes to this subject
 * (queue-group) and advances or compensates the workflow accordingly.
 *
 * The step_id must echo the X-Workflow-Step-Id header from the command that
 * triggered this step. It is used as the idempotency key: the engine checks
 * that the referenced workflow_step is still in_progress before acting.
 */
struct step_completed_event {
    static constexpr std::string_view nats_subject = "workflow.v1.ops.step_completed";
    /**
     * @brief Whether the caller must have established a session first.
     *
     * An operation that produces the session cannot present one, so a client
     * reads this rather than assuming every call carries a token.
     */
    static constexpr bool requires_session = true;
    /**
     * @brief UUID of the parent workflow instance.
     */
    std::string workflow_instance_id;
    /**
     * @brief UUID of the workflow step being completed.
     *
     * Echoed from the X-Workflow-Step-Id header of the originating command.
     */
    std::string step_id;
    /**
     * @brief Terminal outcome of this step.
     */
    ores::workflow::messaging::step_outcome outcome =
        ores::workflow::messaging::step_outcome::completed;
    /**
     * @brief Serialised JSON result payload from the domain service.
     *
     * Stored in workflow_step.response_json and passed as input to
     * subsequent step command builders.
     */
    std::string result_json;
    /**
     * @brief Human-readable error message on fatal failure.
     *
     * Stored in workflow_step.error and workflow_instance.error.
     * Non-empty only when outcome == failed.
     */
    std::string error_message;
    /**
     * @brief Ordered list of log entries emitted by this step.
     *
     * Serialised to step_log_json in the workflow step record.  Empty for
     * steps that produce no user-visible diagnostic output.
     */
    std::vector<step_log_entry> log;

    friend bool operator==(const step_completed_event&, const step_completed_event&) = default;
};

/**
 * @brief Fire-and-forget message to start a new workflow instance.
 *
 * Published by client services (e.g. ores.reporting.service) to request
 * that the workflow engine create and drive a new workflow_instance.
 */
struct start_workflow_message {
    static constexpr std::string_view nats_subject = "workflow.v1.ops.start_workflow";
    /**
     * @brief Whether the caller must have established a session first.
     *
     * An operation that produces the session cannot present one, so a client
     * reads this rather than assuming every call carries a token.
     */
    static constexpr bool requires_session = true;
    /**
     * @brief Workflow type name to look up in the registry.
     */
    std::string type;
    /**
     * @brief Tenant the workflow runs on behalf of.
     */
    std::string tenant_id;
    /**
     * @brief What the run acts on, named by the caller, or empty.
     *
     * The engine stores it on the instance and never interprets it, so a caller
     * states its own kind without the engine learning the caller's vocabulary.
     */
    std::string target_kind;
    /**
     * @brief Identity of the entity the run acts on, or empty.
     *
     * A start that names a target the engine cannot read is refused rather than
     * run without one, because a run that cannot be found by what it acts on is
     * a run the caller cannot follow.
     */
    std::string target_id;
    /**
     * @brief Serialised JSON payload for the initial step's command builder.
     */
    std::string request_json;
    /**
     * @brief Optional distributed tracing correlation ID.
     */
    std::string correlation_id;
    /**
     * @brief Optional pre-generated workflow instance UUID.
     *
     * When non-empty the engine uses this UUID for the new workflow_instance
     * record instead of generating one. Callers that need to return the
     * instance ID before the engine has processed the message (e.g. the
     * ore_import handler) pre-generate a UUID here so they can include it
     * in the synchronous response to the client.
     *
     * Empty string (default) means the engine generates a fresh UUID.
     */
    std::string instance_id;

    friend bool operator==(const start_workflow_message&, const start_workflow_message&) = default;
};

/**
 * @brief Queries the workflow engine for a previously-completed step result.
 *
 * Domain service handlers send this before executing a workflow step command.
 * If the step already completed (e.g. the command was re-dispatched after a
 * restart), the handler can replay the cached result without re-executing.
 *
 * No authentication required: the step ID is an opaque idempotency key and the
 * reply is confined to the tenant the request names. The engine hands the
 * caller that tenant in the X-Tenant-Id header of the command it dispatched,
 * and the caller echoes it back, so the query stays inside the tenant the step
 * belongs to. A request that names no tenant is answered with found = false,
 * because there is no tenant whose data it could be entitled to.
 */
struct get_step_result_request {
    using response_type = struct get_step_result_response;
    static constexpr std::string_view nats_subject = "workflow.v1.ops.get_step_result";
    /**
     * @brief Whether the caller must have established a session first.
     *
     * An operation that produces the session cannot present one, so a client
     * reads this rather than assuming every call carries a token.
     */
    static constexpr bool requires_session = true;
    /**
     * @brief UUID of the workflow step to look up, echoed from X-Workflow-Step-Id.
     */
    std::string step_id;
    /**
     * @brief The tenant the step belongs to, echoed from X-Tenant-Id.
     *
     * The lookup is scoped to it, so a step in another tenant reads as not
     * found rather than being returned.
     */
    std::string tenant_id;

    friend bool operator==(const get_step_result_request&,
                           const get_step_result_request&) = default;
};

struct get_step_result_response {
    /**
     * @brief true if the step exists and has reached a terminal state.
     *
     * false if the step is not found, is pending, or is still in_progress.
     * Callers should proceed with normal execution when found == false.
     */
    bool found = false;
    /**
     * @brief Terminal outcome of the step.
     *
     * Valid only when found == true.
     */
    ores::workflow::messaging::step_outcome outcome =
        ores::workflow::messaging::step_outcome::completed;
    /**
     * @brief Serialised JSON result from the original execution.
     *
     * Non-empty when found == true && outcome != failed.
     */
    std::string result_json;
    /**
     * @brief Human-readable error from the original execution.
     *
     * Non-empty when found == true && outcome == failed.
     */
    std::string error_message;
    /**
     * @brief Log entries emitted during the original execution.
     *
     * Non-empty when the step produced user-visible diagnostics.
     */
    std::vector<step_log_entry> log;
    bool success = false;
    std::string message;

    friend bool operator==(const get_step_result_response&,
                           const get_step_result_response&) = default;
};

/**
 * @brief Summary of a single workflow instance returned by list_instances.
 *
 * The timestamps are the project's wire shape, defined once in
 * doc/knowledge/architecture/time_architecture.org; they are not ISO 8601's
 * 'T' spelling.
 * status is a human-readable state name: in_progress, completed, failed,
 * compensating, or compensated.
 */
struct workflow_instance_summary {
    std::string id;
    std::string type;
    std::string status;
    int step_count = 0;
    std::string correlation_id;
    std::string created_by;
    std::string created_at;
    std::optional<std::string> completed_at;
    /**
     * @brief When the run last did anything, whether or not it has finished.
     *
     * Every transition moves it, and so does the work between two of them, so a
     * run still open whose timestamp is old is a run nothing is driving. That is
     * the answer completed_at cannot give, because a run that never finished has
     * none.
     */
    std::optional<std::string> last_event_at;
    std::string error;
    /**
     * @brief What the run acts on, and its identity, as the start message named
     * them. Both are empty when the run acts on no entity.
     */
    std::string target_kind;
    std::string target_id;

    friend bool operator==(const workflow_instance_summary&,
                           const workflow_instance_summary&) = default;
};

/**
 * @brief Request to list workflow instances for the authenticated tenant.
 *
 * Results are ordered by created_at descending (most recent first).
 * Requires a valid Bearer JWT in the Authorization NATS header.
 */
struct list_workflow_instance_summaries_request {
    using response_type = struct list_workflow_instance_summaries_response;
    static constexpr std::string_view nats_subject = "workflow.v1.instances.list";
    /**
     * @brief Whether the caller must have established a session first.
     *
     * An operation that produces the session cannot present one, so a client
     * reads this rather than assuming every call carries a token.
     */
    static constexpr bool requires_session = true;
    /**
     * @brief Maximum number of instances to return (default 200, max 1000).
     */
    int limit = 200;
    /**
     * @brief Status filter. Empty means every status.
     *
     * Valid values: "in_progress", "completed", "failed",
     *               "compensating", "compensated"
     */
    std::string status_filter = {};
    /**
     * @brief Type filter. Empty means every type.
     */
    std::string type_filter = {};
    /**
     * @brief Kind of the entity the run acts on. Empty means any kind.
     *
     * Matched exactly and on its own, so a caller that names the kind alone gets
     * every run that acts on that kind of entity. A run with no target matches no
     * kind.
     */
    std::string target_kind_filter = {};
    /**
     * @brief Identity of the entity the run acts on. Empty means any entity.
     *
     * A run with no target matches no identity.
     */
    std::string target_id_filter = {};
    /**
     * @brief Identities of the entities the run may act on. Empty means any.
     *
     * A screen names the entities on its page, so one read answers each of them
     * whatever else the engine holds. A run with no target matches none. It holds
     * at most 1000 identities.
     */
    std::vector<std::string> target_ids_filter = {};

    friend bool operator==(const list_workflow_instance_summaries_request&,
                           const list_workflow_instance_summaries_request&) = default;
};

struct list_workflow_instance_summaries_response {
    bool success = false;
    std::string message;
    std::vector<workflow_instance_summary> instances;

    friend bool operator==(const list_workflow_instance_summaries_response&,
                           const list_workflow_instance_summaries_response&) = default;
};

/**
 * @brief Summary of a single step within a workflow instance.
 */
struct workflow_step_summary {
    std::string id;
    std::string name;
    /**
     * @brief The step's name and description in a person's words, as its definition
     * declared them, and empty when it declared none.
     */
    std::string label;
    std::string description;
    std::string status;
    int step_index = 0;
    std::string created_at;
    std::optional<std::string> started_at;
    std::optional<std::string> completed_at;
    std::string error;
    /**
     * @brief The answer the step's own service gave, as the engine stored it.
     *
     * What a domain service wrote into step_completed_event.result_json, held as
     * that service serialised it. The summary carries it and does not read it: the
     * answer's shape belongs to the step's kind, and a reader that understands a
     * kind draws it. Empty when the step stated no answer.
     */
    std::string result_json;
    std::vector<step_log_entry> log;
    /**
     * @brief The progress a running step last reported: what it is doing, and how
     * far through it is out of how much when it counts. Empty when the step is not
     * running or reported none.
     */
    std::string progress;
    std::optional<std::int64_t> progress_done;
    std::optional<std::int64_t> progress_total;

    friend bool operator==(const workflow_step_summary&, const workflow_step_summary&) = default;
};

/**
 * @brief Request to retrieve all steps for a specific workflow instance.
 *
 * The instance must belong to the authenticated tenant; the handler returns
 * an error if the instance is owned by a different tenant.
 * Requires a valid Bearer JWT in the Authorization NATS header.
 */
struct get_workflow_steps_request {
    using response_type = struct get_workflow_steps_response;
    static constexpr std::string_view nats_subject = "workflow.v1.ops.get_workflow_steps";
    /**
     * @brief Whether the caller must have established a session first.
     *
     * An operation that produces the session cannot present one, so a client
     * reads this rather than assuming every call carries a token.
     */
    static constexpr bool requires_session = true;
    std::string workflow_instance_id;

    friend bool operator==(const get_workflow_steps_request&,
                           const get_workflow_steps_request&) = default;
};

struct get_workflow_steps_response {
    bool success = false;
    std::string message;
    /**
     * @brief Instance-level status: in_progress, completed, failed,
     * compensating, or compensated.
     *
     * A failed instance may have zero steps (e.g. a start that died before
     * persisting its first step), so callers must consult status/error rather
     * than inferring failure from the step list alone.
     */
    std::string status;
    /**
     * @brief Instance-level error message, populated when status is failed
     * (or during compensation).
     */
    std::string error;
    /**
     * @brief Total step count of the instance (may exceed steps.size() when
     * not all steps have been created yet).
     */
    int step_count = 0;
    std::vector<workflow_step_summary> steps;

    friend bool operator==(const get_workflow_steps_response&,
                           const get_workflow_steps_response&) = default;
};

/**
 * @brief Summary of a single step within a workflow definition.
 */
struct workflow_step_definition_summary {
    int step_index = 0;
    std::string name;
    std::string description;
    std::string command_subject;
    bool has_compensation = false;

    friend bool operator==(const workflow_step_definition_summary&,
                           const workflow_step_definition_summary&) = default;
};

/**
 * @brief Summary of a workflow definition registered in the engine.
 */
struct workflow_definition_summary {
    std::string type_name;
    std::string description;
    int step_count = 0;
    std::vector<workflow_step_definition_summary> steps;

    friend bool operator==(const workflow_definition_summary&,
                           const workflow_definition_summary&) = default;
};

/**
 * @brief Request to list all registered workflow definitions.
 *
 * Returns the type name, description, and step metadata for every
 * workflow type known to the engine. No authentication required — the
 * definitions are public metadata.
 */
struct list_workflow_definitions_request {
    using response_type = struct list_workflow_definitions_response;
    static constexpr std::string_view nats_subject = "workflow.v1.definitions.list";
    /**
     * @brief Whether the caller must have established a session first.
     *
     * An operation that produces the session cannot present one, so a client
     * reads this rather than assuming every call carries a token.
     */
    static constexpr bool requires_session = true;

    friend bool operator==(const list_workflow_definitions_request&,
                           const list_workflow_definitions_request&) = default;
};

struct list_workflow_definitions_response {
    bool success = false;
    std::string message;
    std::vector<workflow_definition_summary> definitions;

    friend bool operator==(const list_workflow_definitions_response&,
                           const list_workflow_definitions_response&) = default;
};

/**
 * @brief Asks the engine to resume a stopped run from the step that failed,
 * or to run again a step of a completed run that ended with warnings.
 *
 * A retry is the second half of the failure policy the workflow definition
 * declares: a failure stops the run and keeps every completed step, and a
 * retry re-dispatches the step that failed so the run can finish. A step that
 * is not essential ends with warnings instead, and the run completes without
 * its work; naming that step runs it again, so the run can still finish it.
 */
struct retry_workflow_instance_request {
    using response_type = struct retry_workflow_instance_response;
    static constexpr std::string_view nats_subject = "workflow.v1.ops.retry_workflow_instance";
    /**
     * @brief Whether the caller must have established a session first.
     *
     * An operation that produces the session cannot present one, so a client
     * reads this rather than assuming every call carries a token.
     */
    static constexpr bool requires_session = true;
    /**
     * @brief The run to resume.
     */
    std::string workflow_instance_id;
    /**
     * @brief The step to resume from, by the name the definition gave it.
     *
     * Empty means the step that failed, which is what a page that has just
     * rendered a stopped run asks for: it holds the whole step list from the
     * progress read and names one only when a person chooses to resume from
     * somewhere other than where the run stopped.
     */
    std::string step_name = {};

    friend bool operator==(const retry_workflow_instance_request&,
                           const retry_workflow_instance_request&) = default;
};

struct retry_workflow_instance_response {
    bool success = false;
    /**
     * @brief Why the run was not resumed, or empty when it was.
     *
     * A refusal names what it refused: a run that is not stopped, a step the
     * run does not hold, or a step whose predecessors have not all completed.
     */
    std::string message;
    /**
     * @brief The run the answer is about, echoed from the request.
     */
    std::string workflow_instance_id;
    /**
     * @brief The index of the step the engine re-dispatched, or -1 on refusal.
     */
    int step_index = -1;
    /**
     * @brief The name of the step the engine re-dispatched, or empty on refusal.
     */
    std::string step_name;

    friend bool operator==(const retry_workflow_instance_response&,
                           const retry_workflow_instance_response&) = default;
};

/**
 * @brief The members of step_log_entry, named as the wire names them and in the order
 * the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<step_log_entry>) {
    return ::ores::utility::codec::field_list{
        ::ores::utility::codec::field{"level", &step_log_entry::level},
        ::ores::utility::codec::field{"message", &step_log_entry::message},
        ::ores::utility::codec::field{"context", &step_log_entry::context},
    };
}

/**
 * @brief The members of step_completed_event, named as the wire names them and in the order
 * the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<step_completed_event>) {
    return ::ores::utility::codec::field_list{
        ::ores::utility::codec::field{"workflow_instance_id",
                                      &step_completed_event::workflow_instance_id},
        ::ores::utility::codec::field{"step_id", &step_completed_event::step_id},
        ::ores::utility::codec::field{"outcome", &step_completed_event::outcome},
        ::ores::utility::codec::field{"result_json", &step_completed_event::result_json},
        ::ores::utility::codec::field{"error_message", &step_completed_event::error_message},
        ::ores::utility::codec::field{"log", &step_completed_event::log},
    };
}

/**
 * @brief The members of start_workflow_message, named as the wire names them and in the order
 * the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<start_workflow_message>) {
    return ::ores::utility::codec::field_list{
        ::ores::utility::codec::field{"type", &start_workflow_message::type},
        ::ores::utility::codec::field{"tenant_id", &start_workflow_message::tenant_id},
        ::ores::utility::codec::field{"target_kind", &start_workflow_message::target_kind},
        ::ores::utility::codec::field{"target_id", &start_workflow_message::target_id},
        ::ores::utility::codec::field{"request_json", &start_workflow_message::request_json},
        ::ores::utility::codec::field{"correlation_id", &start_workflow_message::correlation_id},
        ::ores::utility::codec::field{"instance_id", &start_workflow_message::instance_id},
    };
}

/**
 * @brief The members of get_step_result_request, named as the wire names them and in the order
 * the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<get_step_result_request>) {
    return ::ores::utility::codec::field_list{
        ::ores::utility::codec::field{"step_id", &get_step_result_request::step_id},
        ::ores::utility::codec::field{"tenant_id", &get_step_result_request::tenant_id},
    };
}

/**
 * @brief The members of get_step_result_response, named as the wire names them and in the order
 * the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<get_step_result_response>) {
    return ::ores::utility::codec::field_list{
        ::ores::utility::codec::field{"found", &get_step_result_response::found},
        ::ores::utility::codec::field{"outcome", &get_step_result_response::outcome},
        ::ores::utility::codec::field{"result_json", &get_step_result_response::result_json},
        ::ores::utility::codec::field{"error_message", &get_step_result_response::error_message},
        ::ores::utility::codec::field{"log", &get_step_result_response::log},
        ::ores::utility::codec::field{"success", &get_step_result_response::success},
        ::ores::utility::codec::field{"message", &get_step_result_response::message},
    };
}

/**
 * @brief The members of workflow_instance_summary, named as the wire names them and in the order
 * the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<workflow_instance_summary>) {
    return ::ores::utility::codec::field_list{
        ::ores::utility::codec::field{"id", &workflow_instance_summary::id},
        ::ores::utility::codec::field{"type", &workflow_instance_summary::type},
        ::ores::utility::codec::field{"status", &workflow_instance_summary::status},
        ::ores::utility::codec::field{"step_count", &workflow_instance_summary::step_count},
        ::ores::utility::codec::field{"correlation_id", &workflow_instance_summary::correlation_id},
        ::ores::utility::codec::field{"created_by", &workflow_instance_summary::created_by},
        ::ores::utility::codec::field{"created_at", &workflow_instance_summary::created_at},
        ::ores::utility::codec::field{"completed_at", &workflow_instance_summary::completed_at},
        ::ores::utility::codec::field{"last_event_at", &workflow_instance_summary::last_event_at},
        ::ores::utility::codec::field{"error", &workflow_instance_summary::error},
        ::ores::utility::codec::field{"target_kind", &workflow_instance_summary::target_kind},
        ::ores::utility::codec::field{"target_id", &workflow_instance_summary::target_id},
    };
}

/**
 * @brief The members of list_workflow_instance_summaries_request, named as the wire names them and
 * in the order the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto
wire_fields(std::type_identity<list_workflow_instance_summaries_request>) {
    return ::ores::utility::codec::field_list{
        ::ores::utility::codec::field{"limit", &list_workflow_instance_summaries_request::limit},
        ::ores::utility::codec::field{"status_filter",
                                      &list_workflow_instance_summaries_request::status_filter},
        ::ores::utility::codec::field{"type_filter",
                                      &list_workflow_instance_summaries_request::type_filter},
        ::ores::utility::codec::field{
            "target_kind_filter", &list_workflow_instance_summaries_request::target_kind_filter},
        ::ores::utility::codec::field{"target_id_filter",
                                      &list_workflow_instance_summaries_request::target_id_filter},
        ::ores::utility::codec::field{"target_ids_filter",
                                      &list_workflow_instance_summaries_request::target_ids_filter},
    };
}

/**
 * @brief The members of list_workflow_instance_summaries_response, named as the wire names them and
 * in the order the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto
wire_fields(std::type_identity<list_workflow_instance_summaries_response>) {
    return ::ores::utility::codec::field_list{
        ::ores::utility::codec::field{"success",
                                      &list_workflow_instance_summaries_response::success},
        ::ores::utility::codec::field{"message",
                                      &list_workflow_instance_summaries_response::message},
        ::ores::utility::codec::field{"instances",
                                      &list_workflow_instance_summaries_response::instances},
    };
}

/**
 * @brief The members of workflow_step_summary, named as the wire names them and in the order
 * the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<workflow_step_summary>) {
    return ::ores::utility::codec::field_list{
        ::ores::utility::codec::field{"id", &workflow_step_summary::id},
        ::ores::utility::codec::field{"name", &workflow_step_summary::name},
        ::ores::utility::codec::field{"label", &workflow_step_summary::label},
        ::ores::utility::codec::field{"description", &workflow_step_summary::description},
        ::ores::utility::codec::field{"status", &workflow_step_summary::status},
        ::ores::utility::codec::field{"step_index", &workflow_step_summary::step_index},
        ::ores::utility::codec::field{"created_at", &workflow_step_summary::created_at},
        ::ores::utility::codec::field{"started_at", &workflow_step_summary::started_at},
        ::ores::utility::codec::field{"completed_at", &workflow_step_summary::completed_at},
        ::ores::utility::codec::field{"error", &workflow_step_summary::error},
        ::ores::utility::codec::field{"result_json", &workflow_step_summary::result_json},
        ::ores::utility::codec::field{"log", &workflow_step_summary::log},
        ::ores::utility::codec::field{"progress", &workflow_step_summary::progress},
        ::ores::utility::codec::field{"progress_done", &workflow_step_summary::progress_done},
        ::ores::utility::codec::field{"progress_total", &workflow_step_summary::progress_total},
    };
}

/**
 * @brief The members of get_workflow_steps_request, named as the wire names them and in the order
 * the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<get_workflow_steps_request>) {
    return ::ores::utility::codec::field_list{
        ::ores::utility::codec::field{"workflow_instance_id",
                                      &get_workflow_steps_request::workflow_instance_id},
    };
}

/**
 * @brief The members of get_workflow_steps_response, named as the wire names them and in the order
 * the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<get_workflow_steps_response>) {
    return ::ores::utility::codec::field_list{
        ::ores::utility::codec::field{"success", &get_workflow_steps_response::success},
        ::ores::utility::codec::field{"message", &get_workflow_steps_response::message},
        ::ores::utility::codec::field{"status", &get_workflow_steps_response::status},
        ::ores::utility::codec::field{"error", &get_workflow_steps_response::error},
        ::ores::utility::codec::field{"step_count", &get_workflow_steps_response::step_count},
        ::ores::utility::codec::field{"steps", &get_workflow_steps_response::steps},
    };
}

/**
 * @brief The members of workflow_step_definition_summary, named as the wire names them and in the
 * order the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<workflow_step_definition_summary>) {
    return ::ores::utility::codec::field_list{
        ::ores::utility::codec::field{"step_index", &workflow_step_definition_summary::step_index},
        ::ores::utility::codec::field{"name", &workflow_step_definition_summary::name},
        ::ores::utility::codec::field{"description",
                                      &workflow_step_definition_summary::description},
        ::ores::utility::codec::field{"command_subject",
                                      &workflow_step_definition_summary::command_subject},
        ::ores::utility::codec::field{"has_compensation",
                                      &workflow_step_definition_summary::has_compensation},
    };
}

/**
 * @brief The members of workflow_definition_summary, named as the wire names them and in the order
 * the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<workflow_definition_summary>) {
    return ::ores::utility::codec::field_list{
        ::ores::utility::codec::field{"type_name", &workflow_definition_summary::type_name},
        ::ores::utility::codec::field{"description", &workflow_definition_summary::description},
        ::ores::utility::codec::field{"step_count", &workflow_definition_summary::step_count},
        ::ores::utility::codec::field{"steps", &workflow_definition_summary::steps},
    };
}

/**
 * @brief The members of list_workflow_definitions_request, named as the wire names them and in the
 * order the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<list_workflow_definitions_request>) {
    return ::ores::utility::codec::field_list{};
}

/**
 * @brief The members of list_workflow_definitions_response, named as the wire names them and in the
 * order the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<list_workflow_definitions_response>) {
    return ::ores::utility::codec::field_list{
        ::ores::utility::codec::field{"success", &list_workflow_definitions_response::success},
        ::ores::utility::codec::field{"message", &list_workflow_definitions_response::message},
        ::ores::utility::codec::field{"definitions",
                                      &list_workflow_definitions_response::definitions},
    };
}

/**
 * @brief The members of retry_workflow_instance_request, named as the wire names them and in the
 * order the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<retry_workflow_instance_request>) {
    return ::ores::utility::codec::field_list{
        ::ores::utility::codec::field{"workflow_instance_id",
                                      &retry_workflow_instance_request::workflow_instance_id},
        ::ores::utility::codec::field{"step_name", &retry_workflow_instance_request::step_name},
    };
}

/**
 * @brief The members of retry_workflow_instance_response, named as the wire names them and in the
 * order the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<retry_workflow_instance_response>) {
    return ::ores::utility::codec::field_list{
        ::ores::utility::codec::field{"success", &retry_workflow_instance_response::success},
        ::ores::utility::codec::field{"message", &retry_workflow_instance_response::message},
        ::ores::utility::codec::field{"workflow_instance_id",
                                      &retry_workflow_instance_response::workflow_instance_id},
        ::ores::utility::codec::field{"step_index", &retry_workflow_instance_response::step_index},
        ::ores::utility::codec::field{"step_name", &retry_workflow_instance_response::step_name},
    };
}

}
namespace ores::utility::codec {

template <>
struct ORES_WORKFLOW_API_EXPORT wire_traits<ores::workflow::messaging::step_log_entry> {
    static constexpr bool is_generated = true;

    static std::string write_json(const ores::workflow::messaging::step_log_entry& v);
    static ores::workflow::messaging::step_log_entry read_json(std::string_view text);
    static std::string write_msgpack(const ores::workflow::messaging::step_log_entry& v);
    static ores::workflow::messaging::step_log_entry read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_WORKFLOW_API_EXPORT wire_traits<ores::workflow::messaging::step_completed_event> {
    static constexpr bool is_generated = true;

    static std::string write_json(const ores::workflow::messaging::step_completed_event& v);
    static ores::workflow::messaging::step_completed_event read_json(std::string_view text);
    static std::string write_msgpack(const ores::workflow::messaging::step_completed_event& v);
    static ores::workflow::messaging::step_completed_event
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_WORKFLOW_API_EXPORT wire_traits<ores::workflow::messaging::start_workflow_message> {
    static constexpr bool is_generated = true;

    static std::string write_json(const ores::workflow::messaging::start_workflow_message& v);
    static ores::workflow::messaging::start_workflow_message read_json(std::string_view text);
    static std::string write_msgpack(const ores::workflow::messaging::start_workflow_message& v);
    static ores::workflow::messaging::start_workflow_message
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_WORKFLOW_API_EXPORT wire_traits<ores::workflow::messaging::get_step_result_request> {
    static constexpr bool is_generated = true;

    static std::string write_json(const ores::workflow::messaging::get_step_result_request& v);
    static ores::workflow::messaging::get_step_result_request read_json(std::string_view text);
    static std::string write_msgpack(const ores::workflow::messaging::get_step_result_request& v);
    static ores::workflow::messaging::get_step_result_request
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_WORKFLOW_API_EXPORT wire_traits<ores::workflow::messaging::get_step_result_response> {
    static constexpr bool is_generated = true;

    static std::string write_json(const ores::workflow::messaging::get_step_result_response& v);
    static ores::workflow::messaging::get_step_result_response read_json(std::string_view text);
    static std::string write_msgpack(const ores::workflow::messaging::get_step_result_response& v);
    static ores::workflow::messaging::get_step_result_response
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_WORKFLOW_API_EXPORT wire_traits<ores::workflow::messaging::workflow_instance_summary> {
    static constexpr bool is_generated = true;

    static std::string write_json(const ores::workflow::messaging::workflow_instance_summary& v);
    static ores::workflow::messaging::workflow_instance_summary read_json(std::string_view text);
    static std::string write_msgpack(const ores::workflow::messaging::workflow_instance_summary& v);
    static ores::workflow::messaging::workflow_instance_summary
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_WORKFLOW_API_EXPORT
    wire_traits<ores::workflow::messaging::list_workflow_instance_summaries_request> {
    static constexpr bool is_generated = true;

    static std::string
    write_json(const ores::workflow::messaging::list_workflow_instance_summaries_request& v);
    static ores::workflow::messaging::list_workflow_instance_summaries_request
    read_json(std::string_view text);
    static std::string
    write_msgpack(const ores::workflow::messaging::list_workflow_instance_summaries_request& v);
    static ores::workflow::messaging::list_workflow_instance_summaries_request
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_WORKFLOW_API_EXPORT
    wire_traits<ores::workflow::messaging::list_workflow_instance_summaries_response> {
    static constexpr bool is_generated = true;

    static std::string
    write_json(const ores::workflow::messaging::list_workflow_instance_summaries_response& v);
    static ores::workflow::messaging::list_workflow_instance_summaries_response
    read_json(std::string_view text);
    static std::string
    write_msgpack(const ores::workflow::messaging::list_workflow_instance_summaries_response& v);
    static ores::workflow::messaging::list_workflow_instance_summaries_response
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_WORKFLOW_API_EXPORT wire_traits<ores::workflow::messaging::workflow_step_summary> {
    static constexpr bool is_generated = true;

    static std::string write_json(const ores::workflow::messaging::workflow_step_summary& v);
    static ores::workflow::messaging::workflow_step_summary read_json(std::string_view text);
    static std::string write_msgpack(const ores::workflow::messaging::workflow_step_summary& v);
    static ores::workflow::messaging::workflow_step_summary
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_WORKFLOW_API_EXPORT wire_traits<ores::workflow::messaging::get_workflow_steps_request> {
    static constexpr bool is_generated = true;

    static std::string write_json(const ores::workflow::messaging::get_workflow_steps_request& v);
    static ores::workflow::messaging::get_workflow_steps_request read_json(std::string_view text);
    static std::string
    write_msgpack(const ores::workflow::messaging::get_workflow_steps_request& v);
    static ores::workflow::messaging::get_workflow_steps_request
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_WORKFLOW_API_EXPORT
    wire_traits<ores::workflow::messaging::get_workflow_steps_response> {
    static constexpr bool is_generated = true;

    static std::string write_json(const ores::workflow::messaging::get_workflow_steps_response& v);
    static ores::workflow::messaging::get_workflow_steps_response read_json(std::string_view text);
    static std::string
    write_msgpack(const ores::workflow::messaging::get_workflow_steps_response& v);
    static ores::workflow::messaging::get_workflow_steps_response
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_WORKFLOW_API_EXPORT
    wire_traits<ores::workflow::messaging::workflow_step_definition_summary> {
    static constexpr bool is_generated = true;

    static std::string
    write_json(const ores::workflow::messaging::workflow_step_definition_summary& v);
    static ores::workflow::messaging::workflow_step_definition_summary
    read_json(std::string_view text);
    static std::string
    write_msgpack(const ores::workflow::messaging::workflow_step_definition_summary& v);
    static ores::workflow::messaging::workflow_step_definition_summary
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_WORKFLOW_API_EXPORT
    wire_traits<ores::workflow::messaging::workflow_definition_summary> {
    static constexpr bool is_generated = true;

    static std::string write_json(const ores::workflow::messaging::workflow_definition_summary& v);
    static ores::workflow::messaging::workflow_definition_summary read_json(std::string_view text);
    static std::string
    write_msgpack(const ores::workflow::messaging::workflow_definition_summary& v);
    static ores::workflow::messaging::workflow_definition_summary
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_WORKFLOW_API_EXPORT
    wire_traits<ores::workflow::messaging::list_workflow_definitions_request> {
    static constexpr bool is_generated = true;

    static std::string
    write_json(const ores::workflow::messaging::list_workflow_definitions_request& v);
    static ores::workflow::messaging::list_workflow_definitions_request
    read_json(std::string_view text);
    static std::string
    write_msgpack(const ores::workflow::messaging::list_workflow_definitions_request& v);
    static ores::workflow::messaging::list_workflow_definitions_request
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_WORKFLOW_API_EXPORT
    wire_traits<ores::workflow::messaging::list_workflow_definitions_response> {
    static constexpr bool is_generated = true;

    static std::string
    write_json(const ores::workflow::messaging::list_workflow_definitions_response& v);
    static ores::workflow::messaging::list_workflow_definitions_response
    read_json(std::string_view text);
    static std::string
    write_msgpack(const ores::workflow::messaging::list_workflow_definitions_response& v);
    static ores::workflow::messaging::list_workflow_definitions_response
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_WORKFLOW_API_EXPORT
    wire_traits<ores::workflow::messaging::retry_workflow_instance_request> {
    static constexpr bool is_generated = true;

    static std::string
    write_json(const ores::workflow::messaging::retry_workflow_instance_request& v);
    static ores::workflow::messaging::retry_workflow_instance_request
    read_json(std::string_view text);
    static std::string
    write_msgpack(const ores::workflow::messaging::retry_workflow_instance_request& v);
    static ores::workflow::messaging::retry_workflow_instance_request
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_WORKFLOW_API_EXPORT
    wire_traits<ores::workflow::messaging::retry_workflow_instance_response> {
    static constexpr bool is_generated = true;

    static std::string
    write_json(const ores::workflow::messaging::retry_workflow_instance_response& v);
    static ores::workflow::messaging::retry_workflow_instance_response
    read_json(std::string_view text);
    static std::string
    write_msgpack(const ores::workflow::messaging::retry_workflow_instance_response& v);
    static ores::workflow::messaging::retry_workflow_instance_response
    read_msgpack(std::span<const std::byte> data);
};
}


#endif
