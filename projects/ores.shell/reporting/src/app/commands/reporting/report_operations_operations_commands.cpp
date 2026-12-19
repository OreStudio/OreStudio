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
 * Template: cpp_shell_operation_implementation.cpp.mustache
 * To modify, update the template and regenerate.
 */
#include "ores.shell/app/commands/reporting/report_operations_operations_commands.hpp"
#include "ores.reporting.api/messaging/report_operations_protocol.hpp"
#include "ores.shell/app/command_args.hpp"
#include "ores.shell/app/command_feedback.hpp"
#include "ores.shell/app/command_token.hpp"
#include "ores.shell/app/request_helpers.hpp"
#include "ores.shell/app/shell_root_menu.hpp"
#include "ores.utility/codec/wire_traits_fwd.hpp"
#include <cli/cli.h>
#include <cstddef>
#include <functional>
#include <optional>
#include <ostream>
#include <stdexcept>
#include <string>
#include <type_traits>
#include <vector>

namespace ores::shell::app::commands {

using namespace logging;
using ores::nats::service::nats_client;

namespace {

/**
 * @brief Split a comma-separated token into the elements of a list field.
 *
 * The token __none__ states the empty list, because the command line cannot
 * carry an empty argument: the tokenizer drops one, and a command whose list
 * field should be empty has no other way to say so.
 */
std::vector<std::string> report_operations_split_list_token(const std::string& value) {
    if (value == "__none__")
        return {};
    std::vector<std::string> parts;
    std::string current;
    for (const char c : value) {
        if (c == ',') {
            parts.push_back(current);
            current.clear();
        } else {
            current.push_back(c);
        }
    }
    parts.push_back(current);
    return parts;
}

/**
 * @brief Read a boolean token, which the shell spells out as a word.
 */
bool parse_report_operations_flag(const std::string& value, bool& out) {
    if (value.empty() || value == "false") {
        out = false;
        return true;
    }
    if (value == "true") {
        out = true;
        return true;
    }
    return false;
}

}

void report_operations_operations_commands::register_commands(cli::Menu& root_menu,
                                                              nats_client& session) {
    auto menu = std::make_unique<cli::Menu>("report_operations");

    menu->Insert(
        "trigger-report-instance",
        [&session](std::ostream& out, std::vector<std::string> args) {
            process_trigger_report_instance(std::ref(out), std::ref(session), std::move(args));
        },
        "trigger-report-instance <report_definition_id> <tenant_id> [--job_instance_id <v>] "
        "[--kind <v>] [--covered_date <v>] [--scope_code <v>] [--business_centre_code <v>] "
        "[--app_version_id <v>] [--parent_instance_id <v>] [--member_role <v>] [--cut_id <v>] "
        "[--device <v>]");

    menu->Insert(
        "get-run-health",
        [&session](std::ostream& out, std::vector<std::string> args) {
            process_get_run_health(std::ref(out), std::ref(session), std::move(args));
        },
        "get-run-health <report_instance_id>");

    menu->Insert(
        "record-run-pricing",
        [&session](std::ostream& out, std::vector<std::string> args) {
            process_record_run_pricing(std::ref(out), std::ref(session), std::move(args));
        },
        "record-run-pricing <report_instance_id> <priced_at> <price_note>");

    menu->Insert(
        "schedule-report-definitions",
        [&session](std::ostream& out, std::vector<std::string> args) {
            process_schedule_report_definitions(std::ref(out), std::ref(session), std::move(args));
        },
        "schedule-report-definitions <ids> <schedule_expression>");

    menu->Insert(
        "unschedule-report-definitions",
        [&session](std::ostream& out, std::vector<std::string> args) {
            process_unschedule_report_definitions(
                std::ref(out), std::ref(session), std::move(args));
        },
        "unschedule-report-definitions <ids>");

    menu->Insert(
        "resolve-market-readiness",
        [&session](std::ostream& out, std::vector<std::string> args) {
            process_resolve_market_readiness(std::ref(out), std::ref(session), std::move(args));
        },
        "resolve-market-readiness <report_instance_id> <definition_id> <tenant_id> "
        "<correlation_id>");

    menu->Insert(
        "gather-trades",
        [&session](std::ostream& out, std::vector<std::string> args) {
            process_gather_trades(std::ref(out), std::ref(session), std::move(args));
        },
        "gather-trades <report_instance_id> <definition_id> <tenant_id> <correlation_id> "
        "<book_ids> <trade_ids>");

    menu->Insert(
        "gather-market-data",
        [&session](std::ostream& out, std::vector<std::string> args) {
            process_gather_market_data(std::ref(out), std::ref(session), std::move(args));
        },
        "gather-market-data <report_instance_id> <definition_id> <tenant_id> <correlation_id> "
        "<trade_ids>");

    menu->Insert(
        "assemble-bundle",
        [&session](std::ostream& out, std::vector<std::string> args) {
            process_assemble_bundle(std::ref(out), std::ref(session), std::move(args));
        },
        "assemble-bundle <report_instance_id> <definition_id> <tenant_id> <correlation_id> "
        "<trades_storage_key> <market_data_storage_key> <fixings_storage_key> [--trade_count <v>] "
        "[--trade_versions <v>] [--series_count <v>] [--series_ids <v>]");

    menu->Insert(
        "prepare-ore-package",
        [&session](std::ostream& out, std::vector<std::string> args) {
            process_prepare_ore_package(std::ref(out), std::ref(session), std::move(args));
        },
        "prepare-ore-package <report_instance_id> <definition_id> <bundle_id> <tenant_id> "
        "<party_id> <run_grant_id> <correlation_id> <trades_storage_key> <market_data_storage_key> "
        "<fixings_storage_key> [--device <v>]");

    menu->Insert(
        "submit-compute",
        [&session](std::ostream& out, std::vector<std::string> args) {
            process_submit_compute(std::ref(out), std::ref(session), std::move(args));
        },
        "submit-compute <report_instance_id> <tenant_id> <party_id> <run_grant_id> "
        "<correlation_id> <tarball_uris> [--app_version_id <v>] [--device <v>]");

    menu->Insert(
        "collect-compute-results",
        [&session](std::ostream& out, std::vector<std::string> args) {
            process_collect_compute_results(std::ref(out), std::ref(session), std::move(args));
        },
        "collect-compute-results <report_instance_id> <tenant_id> <correlation_id> <batch_id>");

    menu->Insert(
        "post-process-results",
        [&session](std::ostream& out, std::vector<std::string> args) {
            process_post_process_results(std::ref(out), std::ref(session), std::move(args));
        },
        "post-process-results <report_instance_id> <tenant_id> <correlation_id> <batch_id> "
        "<skipped_families>");

    menu->Insert(
        "finalise-report",
        [&session](std::ostream& out, std::vector<std::string> args) {
            process_finalise_report(std::ref(out), std::ref(session), std::move(args));
        },
        "finalise-report <report_instance_id> <tenant_id> <correlation_id>");

    menu->Insert(
        "fail-report",
        [&session](std::ostream& out, std::vector<std::string> args) {
            process_fail_report(std::ref(out), std::ref(session), std::move(args));
        },
        "fail-report <phase_code> <report_instance_id> <tenant_id> <correlation_id> "
        "<error_message>");

    menu->Insert(
        "resolve-prepared-input",
        [&session](std::ostream& out, std::vector<std::string> args) {
            process_resolve_prepared_input(std::ref(out), std::ref(session), std::move(args));
        },
        "resolve-prepared-input <report_instance_id> <tenant_id> <correlation_id> "
        "<prepared_input_key>");

    menu->Insert(
        "ignore-compute-results",
        [&session](std::ostream& out, std::vector<std::string> args) {
            process_ignore_compute_results(std::ref(out), std::ref(session), std::move(args));
        },
        "ignore-compute-results <report_instance_id> <tenant_id> <correlation_id> <batch_id>");

    menu->Insert(
        "get-next-fire",
        [&session](std::ostream& out, std::vector<std::string> args) {
            process_get_next_fire(std::ref(out), std::ref(session), std::move(args));
        },
        "get-next-fire <definition_ids>");

    menu->Insert(
        "resolve-cut",
        [&session](std::ostream& out, std::vector<std::string> args) {
            process_resolve_cut(std::ref(out), std::ref(session), std::move(args));
        },
        "resolve-cut <report_definition_id> <covered_date> <scope_code> <business_centre_code> "
        "[--preview <v>] [--market_data_snapshot_id <v>] [--deal_population_id <v>] "
        "[--reference_data_version <v>] [--engine_version <v>] [--code_version <v>]");

    menu->Insert(
        "list-cut-rows",
        [&session](std::ostream& out, std::vector<std::string> args) {
            process_list_cut_rows(std::ref(out), std::ref(session), std::move(args));
        },
        "list-cut-rows [--kind_code <v>] [--month <v>] [--search <v>] [--state <v>] [--offset <v>] "
        "[--limit <v>]");

    menu->Insert(
        "get-cut-record",
        [&session](std::ostream& out, std::vector<std::string> args) {
            process_get_cut_record(std::ref(out), std::ref(session), std::move(args));
        },
        "get-cut-record <cut_id>");

    menu->Insert(
        "take-cut",
        [&session](std::ostream& out, std::vector<std::string> args) {
            process_take_cut(std::ref(out), std::ref(session), std::move(args));
        },
        "take-cut <kind_code> <scope_code> <business_centre_code> <timepoint> <timepoint_timezone> "
        "<reason> [--cut_time_code <v>] [--preview <v>]");

    menu->Insert(
        "list-cut-authorisation-subjects",
        [&session](std::ostream& out, std::vector<std::string> args) {
            process_list_cut_authorisation_subjects(
                std::ref(out), std::ref(session), std::move(args));
        },
        "list-cut-authorisation-subjects <request_ids>");

    menu->Insert(
        "get-market-readiness",
        [&session](std::ostream& out, std::vector<std::string> args) {
            process_get_market_readiness(std::ref(out), std::ref(session), std::move(args));
        },
        "get-market-readiness <book_ids> <as_of>");

    ores::shell::app::insert_menu(root_menu, std::move(menu));
}

void report_operations_operations_commands::process_trigger_report_instance(
    std::ostream& out, nats_client& session, const std::vector<std::string>& args) {
    ORES_LOG_SEV(lg(), debug) << "Initiating trigger-report-instance request.";

    using request_type = ores::reporting::messaging::trigger_report_instance_request;

    // Whether the command presents a token is the protocol's own statement, so
    // a message that establishes the session is never asked for one.
    if constexpr (request_type::requires_session) {
        if (!session.is_logged_in()) {
            fail(out) << "You must be logged in to run trigger-report-instance." << std::endl;
            return;
        }
    }

    const std::vector<flag_spec> specs{
        {.name = "job_instance_id", .requires_value = true, .default_value = ""},
        {.name = "kind", .requires_value = true, .default_value = ""},
        {.name = "covered_date", .requires_value = true, .default_value = ""},
        {.name = "scope_code", .requires_value = true, .default_value = ""},
        {.name = "business_centre_code", .requires_value = true, .default_value = ""},
        {.name = "app_version_id", .requires_value = true, .default_value = ""},
        {.name = "parent_instance_id", .requires_value = true, .default_value = ""},
        {.name = "member_role", .requires_value = true, .default_value = ""},
        {.name = "cut_id", .requires_value = true, .default_value = ""},
        {.name = "device", .requires_value = true, .default_value = ""},
    };
    const auto parsed = parse_args(args, specs);
    if (!parsed) {
        fail(out) << parsed.error() << std::endl;
        return;
    }

    constexpr std::size_t positional_count = 2;
    if (parsed->positionals.size() != positional_count) {
        fail(out) << "Expected " << positional_count << " arguments, got "
                  << parsed->positionals.size() << "." << std::endl;
        return;
    }

    request_type req;
    std::size_t next = 0;
    try {
        req.report_definition_id = ores::shell::app::from_token<boost::uuids::uuid>(
            parsed->positionals[next++], "report_definition_id");
        req.tenant_id = ores::shell::app::from_token<boost::uuids::uuid>(
            parsed->positionals[next++], "tenant_id");
        if (const auto& raw_job_instance_id = parsed->flag("job_instance_id");
            !raw_job_instance_id.empty()) {
            req.job_instance_id =
                ores::shell::app::from_token<std::int64_t>(raw_job_instance_id, "job_instance_id");
        }
        if (const auto& raw_kind = parsed->flag("kind"); !raw_kind.empty()) {
            req.kind = raw_kind;
        }
        if (const auto& raw_covered_date = parsed->flag("covered_date");
            !raw_covered_date.empty()) {
            req.covered_date = raw_covered_date;
        }
        if (const auto& raw_scope_code = parsed->flag("scope_code"); !raw_scope_code.empty()) {
            req.scope_code = raw_scope_code;
        }
        if (const auto& raw_business_centre_code = parsed->flag("business_centre_code");
            !raw_business_centre_code.empty()) {
            req.business_centre_code = raw_business_centre_code;
        }
        if (const auto& raw_app_version_id = parsed->flag("app_version_id");
            !raw_app_version_id.empty()) {
            req.app_version_id = raw_app_version_id;
        }
        if (const auto& raw_parent_instance_id = parsed->flag("parent_instance_id");
            !raw_parent_instance_id.empty()) {
            req.parent_instance_id = raw_parent_instance_id;
        }
        if (const auto& raw_member_role = parsed->flag("member_role"); !raw_member_role.empty()) {
            req.member_role = raw_member_role;
        }
        if (const auto& raw_cut_id = parsed->flag("cut_id"); !raw_cut_id.empty()) {
            req.cut_id = raw_cut_id;
        }
        if (const auto& raw_device = parsed->flag("device"); !raw_device.empty()) {
            req.device = raw_device;
        }
    } catch (const std::exception& e) {
        fail(out) << e.what() << std::endl;
        return;
    }

    std::optional<ores::reporting::messaging::trigger_report_instance_response> result;
    if constexpr (request_type::requires_session) {
        result = do_auth_request<ores::reporting::messaging::trigger_report_instance_response>(
            out, session, std::string(req.nats_subject), req);
    } else {
        result = do_request<ores::reporting::messaging::trigger_report_instance_response>(
            out, session, std::string(req.nats_subject), req);
    }
    if (!result)
        return;

    out << ores::utility::codec::wire_traits<std::remove_cvref_t<decltype(*result)>>::write_json(
               *result)
        << std::endl;
}

void report_operations_operations_commands::process_get_run_health(
    std::ostream& out, nats_client& session, const std::vector<std::string>& args) {
    ORES_LOG_SEV(lg(), debug) << "Initiating get-run-health request.";

    using request_type = ores::reporting::messaging::get_run_health_request;

    // Whether the command presents a token is the protocol's own statement, so
    // a message that establishes the session is never asked for one.
    if constexpr (request_type::requires_session) {
        if (!session.is_logged_in()) {
            fail(out) << "You must be logged in to run get-run-health." << std::endl;
            return;
        }
    }

    const std::vector<flag_spec> specs{};
    const auto parsed = parse_args(args, specs);
    if (!parsed) {
        fail(out) << parsed.error() << std::endl;
        return;
    }

    constexpr std::size_t positional_count = 1;
    if (parsed->positionals.size() != positional_count) {
        fail(out) << "Expected " << positional_count << " arguments, got "
                  << parsed->positionals.size() << "." << std::endl;
        return;
    }

    request_type req;
    std::size_t next = 0;
    try {
        req.report_instance_id = ores::shell::app::from_token<boost::uuids::uuid>(
            parsed->positionals[next++], "report_instance_id");
    } catch (const std::exception& e) {
        fail(out) << e.what() << std::endl;
        return;
    }

    std::optional<ores::reporting::messaging::get_run_health_response> result;
    if constexpr (request_type::requires_session) {
        result = do_auth_request<ores::reporting::messaging::get_run_health_response>(
            out, session, std::string(req.nats_subject), req);
    } else {
        result = do_request<ores::reporting::messaging::get_run_health_response>(
            out, session, std::string(req.nats_subject), req);
    }
    if (!result)
        return;

    out << ores::utility::codec::wire_traits<std::remove_cvref_t<decltype(*result)>>::write_json(
               *result)
        << std::endl;
}

void report_operations_operations_commands::process_record_run_pricing(
    std::ostream& out, nats_client& session, const std::vector<std::string>& args) {
    ORES_LOG_SEV(lg(), debug) << "Initiating record-run-pricing request.";

    using request_type = ores::reporting::messaging::record_run_pricing_request;

    // Whether the command presents a token is the protocol's own statement, so
    // a message that establishes the session is never asked for one.
    if constexpr (request_type::requires_session) {
        if (!session.is_logged_in()) {
            fail(out) << "You must be logged in to run record-run-pricing." << std::endl;
            return;
        }
    }

    const std::vector<flag_spec> specs{};
    const auto parsed = parse_args(args, specs);
    if (!parsed) {
        fail(out) << parsed.error() << std::endl;
        return;
    }

    constexpr std::size_t positional_count = 3;
    if (parsed->positionals.size() != positional_count) {
        fail(out) << "Expected " << positional_count << " arguments, got "
                  << parsed->positionals.size() << "." << std::endl;
        return;
    }

    request_type req;
    std::size_t next = 0;
    try {
        req.report_instance_id = ores::shell::app::from_token<boost::uuids::uuid>(
            parsed->positionals[next++], "report_instance_id");
        req.priced_at = parsed->positionals[next++];
        req.price_note = parsed->positionals[next++];
    } catch (const std::exception& e) {
        fail(out) << e.what() << std::endl;
        return;
    }

    std::optional<ores::reporting::messaging::record_run_pricing_response> result;
    if constexpr (request_type::requires_session) {
        result = do_auth_request<ores::reporting::messaging::record_run_pricing_response>(
            out, session, std::string(req.nats_subject), req);
    } else {
        result = do_request<ores::reporting::messaging::record_run_pricing_response>(
            out, session, std::string(req.nats_subject), req);
    }
    if (!result)
        return;

    out << ores::utility::codec::wire_traits<std::remove_cvref_t<decltype(*result)>>::write_json(
               *result)
        << std::endl;
}

void report_operations_operations_commands::process_schedule_report_definitions(
    std::ostream& out, nats_client& session, const std::vector<std::string>& args) {
    ORES_LOG_SEV(lg(), debug) << "Initiating schedule-report-definitions request.";

    using request_type = ores::reporting::messaging::schedule_report_definitions_request;

    // Whether the command presents a token is the protocol's own statement, so
    // a message that establishes the session is never asked for one.
    if constexpr (request_type::requires_session) {
        if (!session.is_logged_in()) {
            fail(out) << "You must be logged in to run schedule-report-definitions." << std::endl;
            return;
        }
    }

    const std::vector<flag_spec> specs{};
    const auto parsed = parse_args(args, specs);
    if (!parsed) {
        fail(out) << parsed.error() << std::endl;
        return;
    }

    constexpr std::size_t positional_count = 2;
    if (parsed->positionals.size() != positional_count) {
        fail(out) << "Expected " << positional_count << " arguments, got "
                  << parsed->positionals.size() << "." << std::endl;
        return;
    }

    request_type req;
    std::size_t next = 0;
    try {
        req.ids = report_operations_split_list_token(parsed->positionals[next++]);
        req.schedule_expression = parsed->positionals[next++];
    } catch (const std::exception& e) {
        fail(out) << e.what() << std::endl;
        return;
    }

    std::optional<ores::reporting::messaging::schedule_report_definitions_response> result;
    if constexpr (request_type::requires_session) {
        result = do_auth_request<ores::reporting::messaging::schedule_report_definitions_response>(
            out, session, std::string(req.nats_subject), req);
    } else {
        result = do_request<ores::reporting::messaging::schedule_report_definitions_response>(
            out, session, std::string(req.nats_subject), req);
    }
    if (!result)
        return;

    out << ores::utility::codec::wire_traits<std::remove_cvref_t<decltype(*result)>>::write_json(
               *result)
        << std::endl;
}

void report_operations_operations_commands::process_unschedule_report_definitions(
    std::ostream& out, nats_client& session, const std::vector<std::string>& args) {
    ORES_LOG_SEV(lg(), debug) << "Initiating unschedule-report-definitions request.";

    using request_type = ores::reporting::messaging::unschedule_report_definitions_request;

    // Whether the command presents a token is the protocol's own statement, so
    // a message that establishes the session is never asked for one.
    if constexpr (request_type::requires_session) {
        if (!session.is_logged_in()) {
            fail(out) << "You must be logged in to run unschedule-report-definitions." << std::endl;
            return;
        }
    }

    const std::vector<flag_spec> specs{};
    const auto parsed = parse_args(args, specs);
    if (!parsed) {
        fail(out) << parsed.error() << std::endl;
        return;
    }

    constexpr std::size_t positional_count = 1;
    if (parsed->positionals.size() != positional_count) {
        fail(out) << "Expected " << positional_count << " arguments, got "
                  << parsed->positionals.size() << "." << std::endl;
        return;
    }

    request_type req;
    std::size_t next = 0;
    try {
        req.ids = report_operations_split_list_token(parsed->positionals[next++]);
    } catch (const std::exception& e) {
        fail(out) << e.what() << std::endl;
        return;
    }

    std::optional<ores::reporting::messaging::unschedule_report_definitions_response> result;
    if constexpr (request_type::requires_session) {
        result =
            do_auth_request<ores::reporting::messaging::unschedule_report_definitions_response>(
                out, session, std::string(req.nats_subject), req);
    } else {
        result = do_request<ores::reporting::messaging::unschedule_report_definitions_response>(
            out, session, std::string(req.nats_subject), req);
    }
    if (!result)
        return;

    out << ores::utility::codec::wire_traits<std::remove_cvref_t<decltype(*result)>>::write_json(
               *result)
        << std::endl;
}

void report_operations_operations_commands::process_resolve_market_readiness(
    std::ostream& out, nats_client& session, const std::vector<std::string>& args) {
    ORES_LOG_SEV(lg(), debug) << "Initiating resolve-market-readiness request.";

    using request_type = ores::reporting::messaging::resolve_market_readiness_request;

    // Whether the command presents a token is the protocol's own statement, so
    // a message that establishes the session is never asked for one.
    if constexpr (request_type::requires_session) {
        if (!session.is_logged_in()) {
            fail(out) << "You must be logged in to run resolve-market-readiness." << std::endl;
            return;
        }
    }

    const std::vector<flag_spec> specs{};
    const auto parsed = parse_args(args, specs);
    if (!parsed) {
        fail(out) << parsed.error() << std::endl;
        return;
    }

    constexpr std::size_t positional_count = 4;
    if (parsed->positionals.size() != positional_count) {
        fail(out) << "Expected " << positional_count << " arguments, got "
                  << parsed->positionals.size() << "." << std::endl;
        return;
    }

    request_type req;
    std::size_t next = 0;
    try {
        req.report_instance_id = parsed->positionals[next++];
        req.definition_id = parsed->positionals[next++];
        req.tenant_id = parsed->positionals[next++];
        req.correlation_id = parsed->positionals[next++];
    } catch (const std::exception& e) {
        fail(out) << e.what() << std::endl;
        return;
    }

    std::optional<ores::reporting::messaging::resolve_market_readiness_result> result;
    if constexpr (request_type::requires_session) {
        result = do_auth_request<ores::reporting::messaging::resolve_market_readiness_result>(
            out, session, std::string(req.nats_subject), req);
    } else {
        result = do_request<ores::reporting::messaging::resolve_market_readiness_result>(
            out, session, std::string(req.nats_subject), req);
    }
    if (!result)
        return;

    out << ores::utility::codec::wire_traits<std::remove_cvref_t<decltype(*result)>>::write_json(
               *result)
        << std::endl;
}

void report_operations_operations_commands::process_gather_trades(
    std::ostream& out, nats_client& session, const std::vector<std::string>& args) {
    ORES_LOG_SEV(lg(), debug) << "Initiating gather-trades request.";

    using request_type = ores::reporting::messaging::gather_trades_request;

    // Whether the command presents a token is the protocol's own statement, so
    // a message that establishes the session is never asked for one.
    if constexpr (request_type::requires_session) {
        if (!session.is_logged_in()) {
            fail(out) << "You must be logged in to run gather-trades." << std::endl;
            return;
        }
    }

    const std::vector<flag_spec> specs{};
    const auto parsed = parse_args(args, specs);
    if (!parsed) {
        fail(out) << parsed.error() << std::endl;
        return;
    }

    constexpr std::size_t positional_count = 6;
    if (parsed->positionals.size() != positional_count) {
        fail(out) << "Expected " << positional_count << " arguments, got "
                  << parsed->positionals.size() << "." << std::endl;
        return;
    }

    request_type req;
    std::size_t next = 0;
    try {
        req.report_instance_id = parsed->positionals[next++];
        req.definition_id = parsed->positionals[next++];
        req.tenant_id = parsed->positionals[next++];
        req.correlation_id = parsed->positionals[next++];
        req.book_ids = report_operations_split_list_token(parsed->positionals[next++]);
        req.trade_ids = report_operations_split_list_token(parsed->positionals[next++]);
    } catch (const std::exception& e) {
        fail(out) << e.what() << std::endl;
        return;
    }

    std::optional<ores::reporting::messaging::gather_trades_result> result;
    if constexpr (request_type::requires_session) {
        result = do_auth_request<ores::reporting::messaging::gather_trades_result>(
            out, session, std::string(req.nats_subject), req);
    } else {
        result = do_request<ores::reporting::messaging::gather_trades_result>(
            out, session, std::string(req.nats_subject), req);
    }
    if (!result)
        return;

    out << ores::utility::codec::wire_traits<std::remove_cvref_t<decltype(*result)>>::write_json(
               *result)
        << std::endl;
}

void report_operations_operations_commands::process_gather_market_data(
    std::ostream& out, nats_client& session, const std::vector<std::string>& args) {
    ORES_LOG_SEV(lg(), debug) << "Initiating gather-market-data request.";

    using request_type = ores::reporting::messaging::gather_market_data_request;

    // Whether the command presents a token is the protocol's own statement, so
    // a message that establishes the session is never asked for one.
    if constexpr (request_type::requires_session) {
        if (!session.is_logged_in()) {
            fail(out) << "You must be logged in to run gather-market-data." << std::endl;
            return;
        }
    }

    const std::vector<flag_spec> specs{};
    const auto parsed = parse_args(args, specs);
    if (!parsed) {
        fail(out) << parsed.error() << std::endl;
        return;
    }

    constexpr std::size_t positional_count = 5;
    if (parsed->positionals.size() != positional_count) {
        fail(out) << "Expected " << positional_count << " arguments, got "
                  << parsed->positionals.size() << "." << std::endl;
        return;
    }

    request_type req;
    std::size_t next = 0;
    try {
        req.report_instance_id = parsed->positionals[next++];
        req.definition_id = parsed->positionals[next++];
        req.tenant_id = parsed->positionals[next++];
        req.correlation_id = parsed->positionals[next++];
        req.trade_ids = report_operations_split_list_token(parsed->positionals[next++]);
    } catch (const std::exception& e) {
        fail(out) << e.what() << std::endl;
        return;
    }

    std::optional<ores::reporting::messaging::gather_market_data_result> result;
    if constexpr (request_type::requires_session) {
        result = do_auth_request<ores::reporting::messaging::gather_market_data_result>(
            out, session, std::string(req.nats_subject), req);
    } else {
        result = do_request<ores::reporting::messaging::gather_market_data_result>(
            out, session, std::string(req.nats_subject), req);
    }
    if (!result)
        return;

    out << ores::utility::codec::wire_traits<std::remove_cvref_t<decltype(*result)>>::write_json(
               *result)
        << std::endl;
}

void report_operations_operations_commands::process_assemble_bundle(
    std::ostream& out, nats_client& session, const std::vector<std::string>& args) {
    ORES_LOG_SEV(lg(), debug) << "Initiating assemble-bundle request.";

    using request_type = ores::reporting::messaging::assemble_bundle_request;

    // Whether the command presents a token is the protocol's own statement, so
    // a message that establishes the session is never asked for one.
    if constexpr (request_type::requires_session) {
        if (!session.is_logged_in()) {
            fail(out) << "You must be logged in to run assemble-bundle." << std::endl;
            return;
        }
    }

    const std::vector<flag_spec> specs{
        {.name = "trade_count", .requires_value = true, .default_value = ""},
        {.name = "trade_versions", .requires_value = true, .default_value = ""},
        {.name = "series_count", .requires_value = true, .default_value = ""},
        {.name = "series_ids", .requires_value = true, .default_value = ""},
    };
    const auto parsed = parse_args(args, specs);
    if (!parsed) {
        fail(out) << parsed.error() << std::endl;
        return;
    }

    constexpr std::size_t positional_count = 7;
    if (parsed->positionals.size() != positional_count) {
        fail(out) << "Expected " << positional_count << " arguments, got "
                  << parsed->positionals.size() << "." << std::endl;
        return;
    }

    request_type req;
    std::size_t next = 0;
    try {
        req.report_instance_id = parsed->positionals[next++];
        req.definition_id = parsed->positionals[next++];
        req.tenant_id = parsed->positionals[next++];
        req.correlation_id = parsed->positionals[next++];
        req.trades_storage_key = parsed->positionals[next++];
        req.market_data_storage_key = parsed->positionals[next++];
        req.fixings_storage_key = parsed->positionals[next++];
        if (const auto& raw_trade_count = parsed->flag("trade_count"); !raw_trade_count.empty()) {
            req.trade_count = ores::shell::app::from_token<int>(raw_trade_count, "trade_count");
        }
        if (const auto& raw_trade_versions = parsed->flag("trade_versions");
            !raw_trade_versions.empty()) {
            req.trade_versions = raw_trade_versions;
        }
        if (const auto& raw_series_count = parsed->flag("series_count");
            !raw_series_count.empty()) {
            req.series_count = ores::shell::app::from_token<int>(raw_series_count, "series_count");
        }
        if (const auto& raw_series_ids = parsed->flag("series_ids"); !raw_series_ids.empty()) {
            req.series_ids = raw_series_ids;
        }
    } catch (const std::exception& e) {
        fail(out) << e.what() << std::endl;
        return;
    }

    std::optional<ores::reporting::messaging::assemble_bundle_result> result;
    if constexpr (request_type::requires_session) {
        result = do_auth_request<ores::reporting::messaging::assemble_bundle_result>(
            out, session, std::string(req.nats_subject), req);
    } else {
        result = do_request<ores::reporting::messaging::assemble_bundle_result>(
            out, session, std::string(req.nats_subject), req);
    }
    if (!result)
        return;

    out << ores::utility::codec::wire_traits<std::remove_cvref_t<decltype(*result)>>::write_json(
               *result)
        << std::endl;
}

void report_operations_operations_commands::process_prepare_ore_package(
    std::ostream& out, nats_client& session, const std::vector<std::string>& args) {
    ORES_LOG_SEV(lg(), debug) << "Initiating prepare-ore-package request.";

    using request_type = ores::reporting::messaging::prepare_ore_package_request;

    // Whether the command presents a token is the protocol's own statement, so
    // a message that establishes the session is never asked for one.
    if constexpr (request_type::requires_session) {
        if (!session.is_logged_in()) {
            fail(out) << "You must be logged in to run prepare-ore-package." << std::endl;
            return;
        }
    }

    const std::vector<flag_spec> specs{
        {.name = "device", .requires_value = true, .default_value = ""},
    };
    const auto parsed = parse_args(args, specs);
    if (!parsed) {
        fail(out) << parsed.error() << std::endl;
        return;
    }

    constexpr std::size_t positional_count = 10;
    if (parsed->positionals.size() != positional_count) {
        fail(out) << "Expected " << positional_count << " arguments, got "
                  << parsed->positionals.size() << "." << std::endl;
        return;
    }

    request_type req;
    std::size_t next = 0;
    try {
        req.report_instance_id = parsed->positionals[next++];
        req.definition_id = parsed->positionals[next++];
        req.bundle_id = parsed->positionals[next++];
        req.tenant_id = parsed->positionals[next++];
        req.party_id = parsed->positionals[next++];
        req.run_grant_id = parsed->positionals[next++];
        req.correlation_id = parsed->positionals[next++];
        req.trades_storage_key = parsed->positionals[next++];
        req.market_data_storage_key = parsed->positionals[next++];
        req.fixings_storage_key = parsed->positionals[next++];
        if (const auto& raw_device = parsed->flag("device"); !raw_device.empty()) {
            req.device = raw_device;
        }
    } catch (const std::exception& e) {
        fail(out) << e.what() << std::endl;
        return;
    }

    std::optional<ores::reporting::messaging::prepare_ore_package_result> result;
    if constexpr (request_type::requires_session) {
        result = do_auth_request<ores::reporting::messaging::prepare_ore_package_result>(
            out, session, std::string(req.nats_subject), req);
    } else {
        result = do_request<ores::reporting::messaging::prepare_ore_package_result>(
            out, session, std::string(req.nats_subject), req);
    }
    if (!result)
        return;

    out << ores::utility::codec::wire_traits<std::remove_cvref_t<decltype(*result)>>::write_json(
               *result)
        << std::endl;
}

void report_operations_operations_commands::process_submit_compute(
    std::ostream& out, nats_client& session, const std::vector<std::string>& args) {
    ORES_LOG_SEV(lg(), debug) << "Initiating submit-compute request.";

    using request_type = ores::reporting::messaging::submit_compute_request;

    // Whether the command presents a token is the protocol's own statement, so
    // a message that establishes the session is never asked for one.
    if constexpr (request_type::requires_session) {
        if (!session.is_logged_in()) {
            fail(out) << "You must be logged in to run submit-compute." << std::endl;
            return;
        }
    }

    const std::vector<flag_spec> specs{
        {.name = "app_version_id", .requires_value = true, .default_value = ""},
        {.name = "device", .requires_value = true, .default_value = ""},
    };
    const auto parsed = parse_args(args, specs);
    if (!parsed) {
        fail(out) << parsed.error() << std::endl;
        return;
    }

    constexpr std::size_t positional_count = 6;
    if (parsed->positionals.size() != positional_count) {
        fail(out) << "Expected " << positional_count << " arguments, got "
                  << parsed->positionals.size() << "." << std::endl;
        return;
    }

    request_type req;
    std::size_t next = 0;
    try {
        req.report_instance_id = parsed->positionals[next++];
        req.tenant_id = parsed->positionals[next++];
        req.party_id = parsed->positionals[next++];
        req.run_grant_id = parsed->positionals[next++];
        req.correlation_id = parsed->positionals[next++];
        req.tarball_uris = report_operations_split_list_token(parsed->positionals[next++]);
        if (const auto& raw_app_version_id = parsed->flag("app_version_id");
            !raw_app_version_id.empty()) {
            req.app_version_id = raw_app_version_id;
        }
        if (const auto& raw_device = parsed->flag("device"); !raw_device.empty()) {
            req.device = raw_device;
        }
    } catch (const std::exception& e) {
        fail(out) << e.what() << std::endl;
        return;
    }

    std::optional<ores::reporting::messaging::submit_compute_result> result;
    if constexpr (request_type::requires_session) {
        result = do_auth_request<ores::reporting::messaging::submit_compute_result>(
            out, session, std::string(req.nats_subject), req);
    } else {
        result = do_request<ores::reporting::messaging::submit_compute_result>(
            out, session, std::string(req.nats_subject), req);
    }
    if (!result)
        return;

    out << ores::utility::codec::wire_traits<std::remove_cvref_t<decltype(*result)>>::write_json(
               *result)
        << std::endl;
}

void report_operations_operations_commands::process_collect_compute_results(
    std::ostream& out, nats_client& session, const std::vector<std::string>& args) {
    ORES_LOG_SEV(lg(), debug) << "Initiating collect-compute-results request.";

    using request_type = ores::reporting::messaging::collect_compute_results_request;

    // Whether the command presents a token is the protocol's own statement, so
    // a message that establishes the session is never asked for one.
    if constexpr (request_type::requires_session) {
        if (!session.is_logged_in()) {
            fail(out) << "You must be logged in to run collect-compute-results." << std::endl;
            return;
        }
    }

    const std::vector<flag_spec> specs{};
    const auto parsed = parse_args(args, specs);
    if (!parsed) {
        fail(out) << parsed.error() << std::endl;
        return;
    }

    constexpr std::size_t positional_count = 4;
    if (parsed->positionals.size() != positional_count) {
        fail(out) << "Expected " << positional_count << " arguments, got "
                  << parsed->positionals.size() << "." << std::endl;
        return;
    }

    request_type req;
    std::size_t next = 0;
    try {
        req.report_instance_id = parsed->positionals[next++];
        req.tenant_id = parsed->positionals[next++];
        req.correlation_id = parsed->positionals[next++];
        req.batch_id = parsed->positionals[next++];
    } catch (const std::exception& e) {
        fail(out) << e.what() << std::endl;
        return;
    }

    std::optional<ores::reporting::messaging::collect_compute_results_result> result;
    if constexpr (request_type::requires_session) {
        result = do_auth_request<ores::reporting::messaging::collect_compute_results_result>(
            out, session, std::string(req.nats_subject), req);
    } else {
        result = do_request<ores::reporting::messaging::collect_compute_results_result>(
            out, session, std::string(req.nats_subject), req);
    }
    if (!result)
        return;

    out << ores::utility::codec::wire_traits<std::remove_cvref_t<decltype(*result)>>::write_json(
               *result)
        << std::endl;
}

void report_operations_operations_commands::process_post_process_results(
    std::ostream& out, nats_client& session, const std::vector<std::string>& args) {
    ORES_LOG_SEV(lg(), debug) << "Initiating post-process-results request.";

    using request_type = ores::reporting::messaging::post_process_results_request;

    // Whether the command presents a token is the protocol's own statement, so
    // a message that establishes the session is never asked for one.
    if constexpr (request_type::requires_session) {
        if (!session.is_logged_in()) {
            fail(out) << "You must be logged in to run post-process-results." << std::endl;
            return;
        }
    }

    const std::vector<flag_spec> specs{};
    const auto parsed = parse_args(args, specs);
    if (!parsed) {
        fail(out) << parsed.error() << std::endl;
        return;
    }

    constexpr std::size_t positional_count = 5;
    if (parsed->positionals.size() != positional_count) {
        fail(out) << "Expected " << positional_count << " arguments, got "
                  << parsed->positionals.size() << "." << std::endl;
        return;
    }

    request_type req;
    std::size_t next = 0;
    try {
        req.report_instance_id = parsed->positionals[next++];
        req.tenant_id = parsed->positionals[next++];
        req.correlation_id = parsed->positionals[next++];
        req.batch_id = parsed->positionals[next++];
        req.skipped_families = parsed->positionals[next++];
    } catch (const std::exception& e) {
        fail(out) << e.what() << std::endl;
        return;
    }

    std::optional<ores::reporting::messaging::post_process_results_result> result;
    if constexpr (request_type::requires_session) {
        result = do_auth_request<ores::reporting::messaging::post_process_results_result>(
            out, session, std::string(req.nats_subject), req);
    } else {
        result = do_request<ores::reporting::messaging::post_process_results_result>(
            out, session, std::string(req.nats_subject), req);
    }
    if (!result)
        return;

    out << ores::utility::codec::wire_traits<std::remove_cvref_t<decltype(*result)>>::write_json(
               *result)
        << std::endl;
}

void report_operations_operations_commands::process_finalise_report(
    std::ostream& out, nats_client& session, const std::vector<std::string>& args) {
    ORES_LOG_SEV(lg(), debug) << "Initiating finalise-report request.";

    using request_type = ores::reporting::messaging::finalise_report_request;

    // Whether the command presents a token is the protocol's own statement, so
    // a message that establishes the session is never asked for one.
    if constexpr (request_type::requires_session) {
        if (!session.is_logged_in()) {
            fail(out) << "You must be logged in to run finalise-report." << std::endl;
            return;
        }
    }

    const std::vector<flag_spec> specs{};
    const auto parsed = parse_args(args, specs);
    if (!parsed) {
        fail(out) << parsed.error() << std::endl;
        return;
    }

    constexpr std::size_t positional_count = 3;
    if (parsed->positionals.size() != positional_count) {
        fail(out) << "Expected " << positional_count << " arguments, got "
                  << parsed->positionals.size() << "." << std::endl;
        return;
    }

    request_type req;
    std::size_t next = 0;
    try {
        req.report_instance_id = parsed->positionals[next++];
        req.tenant_id = parsed->positionals[next++];
        req.correlation_id = parsed->positionals[next++];
    } catch (const std::exception& e) {
        fail(out) << e.what() << std::endl;
        return;
    }

    std::optional<ores::reporting::messaging::finalise_report_result> result;
    if constexpr (request_type::requires_session) {
        result = do_auth_request<ores::reporting::messaging::finalise_report_result>(
            out, session, std::string(req.nats_subject), req);
    } else {
        result = do_request<ores::reporting::messaging::finalise_report_result>(
            out, session, std::string(req.nats_subject), req);
    }
    if (!result)
        return;

    out << ores::utility::codec::wire_traits<std::remove_cvref_t<decltype(*result)>>::write_json(
               *result)
        << std::endl;
}

void report_operations_operations_commands::process_fail_report(
    std::ostream& out, nats_client& session, const std::vector<std::string>& args) {
    ORES_LOG_SEV(lg(), debug) << "Initiating fail-report request.";

    using request_type = ores::reporting::messaging::fail_report_request;

    // Whether the command presents a token is the protocol's own statement, so
    // a message that establishes the session is never asked for one.
    if constexpr (request_type::requires_session) {
        if (!session.is_logged_in()) {
            fail(out) << "You must be logged in to run fail-report." << std::endl;
            return;
        }
    }

    const std::vector<flag_spec> specs{};
    const auto parsed = parse_args(args, specs);
    if (!parsed) {
        fail(out) << parsed.error() << std::endl;
        return;
    }

    constexpr std::size_t positional_count = 5;
    if (parsed->positionals.size() != positional_count) {
        fail(out) << "Expected " << positional_count << " arguments, got "
                  << parsed->positionals.size() << "." << std::endl;
        return;
    }

    request_type req;
    std::size_t next = 0;
    try {
        req.phase_code = parsed->positionals[next++];
        req.report_instance_id = parsed->positionals[next++];
        req.tenant_id = parsed->positionals[next++];
        req.correlation_id = parsed->positionals[next++];
        req.error_message = parsed->positionals[next++];
    } catch (const std::exception& e) {
        fail(out) << e.what() << std::endl;
        return;
    }

    std::optional<ores::reporting::messaging::fail_report_result> result;
    if constexpr (request_type::requires_session) {
        result = do_auth_request<ores::reporting::messaging::fail_report_result>(
            out, session, std::string(req.nats_subject), req);
    } else {
        result = do_request<ores::reporting::messaging::fail_report_result>(
            out, session, std::string(req.nats_subject), req);
    }
    if (!result)
        return;

    out << ores::utility::codec::wire_traits<std::remove_cvref_t<decltype(*result)>>::write_json(
               *result)
        << std::endl;
}

void report_operations_operations_commands::process_resolve_prepared_input(
    std::ostream& out, nats_client& session, const std::vector<std::string>& args) {
    ORES_LOG_SEV(lg(), debug) << "Initiating resolve-prepared-input request.";

    using request_type = ores::reporting::messaging::resolve_prepared_input_request;

    // Whether the command presents a token is the protocol's own statement, so
    // a message that establishes the session is never asked for one.
    if constexpr (request_type::requires_session) {
        if (!session.is_logged_in()) {
            fail(out) << "You must be logged in to run resolve-prepared-input." << std::endl;
            return;
        }
    }

    const std::vector<flag_spec> specs{};
    const auto parsed = parse_args(args, specs);
    if (!parsed) {
        fail(out) << parsed.error() << std::endl;
        return;
    }

    constexpr std::size_t positional_count = 4;
    if (parsed->positionals.size() != positional_count) {
        fail(out) << "Expected " << positional_count << " arguments, got "
                  << parsed->positionals.size() << "." << std::endl;
        return;
    }

    request_type req;
    std::size_t next = 0;
    try {
        req.report_instance_id = parsed->positionals[next++];
        req.tenant_id = parsed->positionals[next++];
        req.correlation_id = parsed->positionals[next++];
        req.prepared_input_key = parsed->positionals[next++];
    } catch (const std::exception& e) {
        fail(out) << e.what() << std::endl;
        return;
    }

    std::optional<ores::reporting::messaging::prepare_ore_package_result> result;
    if constexpr (request_type::requires_session) {
        result = do_auth_request<ores::reporting::messaging::prepare_ore_package_result>(
            out, session, std::string(req.nats_subject), req);
    } else {
        result = do_request<ores::reporting::messaging::prepare_ore_package_result>(
            out, session, std::string(req.nats_subject), req);
    }
    if (!result)
        return;

    out << ores::utility::codec::wire_traits<std::remove_cvref_t<decltype(*result)>>::write_json(
               *result)
        << std::endl;
}

void report_operations_operations_commands::process_ignore_compute_results(
    std::ostream& out, nats_client& session, const std::vector<std::string>& args) {
    ORES_LOG_SEV(lg(), debug) << "Initiating ignore-compute-results request.";

    using request_type = ores::reporting::messaging::ignore_compute_results_request;

    // Whether the command presents a token is the protocol's own statement, so
    // a message that establishes the session is never asked for one.
    if constexpr (request_type::requires_session) {
        if (!session.is_logged_in()) {
            fail(out) << "You must be logged in to run ignore-compute-results." << std::endl;
            return;
        }
    }

    const std::vector<flag_spec> specs{};
    const auto parsed = parse_args(args, specs);
    if (!parsed) {
        fail(out) << parsed.error() << std::endl;
        return;
    }

    constexpr std::size_t positional_count = 4;
    if (parsed->positionals.size() != positional_count) {
        fail(out) << "Expected " << positional_count << " arguments, got "
                  << parsed->positionals.size() << "." << std::endl;
        return;
    }

    request_type req;
    std::size_t next = 0;
    try {
        req.report_instance_id = parsed->positionals[next++];
        req.tenant_id = parsed->positionals[next++];
        req.correlation_id = parsed->positionals[next++];
        req.batch_id = parsed->positionals[next++];
    } catch (const std::exception& e) {
        fail(out) << e.what() << std::endl;
        return;
    }

    std::optional<ores::reporting::messaging::collect_compute_results_result> result;
    if constexpr (request_type::requires_session) {
        result = do_auth_request<ores::reporting::messaging::collect_compute_results_result>(
            out, session, std::string(req.nats_subject), req);
    } else {
        result = do_request<ores::reporting::messaging::collect_compute_results_result>(
            out, session, std::string(req.nats_subject), req);
    }
    if (!result)
        return;

    out << ores::utility::codec::wire_traits<std::remove_cvref_t<decltype(*result)>>::write_json(
               *result)
        << std::endl;
}

void report_operations_operations_commands::process_get_next_fire(
    std::ostream& out, nats_client& session, const std::vector<std::string>& args) {
    ORES_LOG_SEV(lg(), debug) << "Initiating get-next-fire request.";

    using request_type = ores::reporting::messaging::get_next_fire_request;

    // Whether the command presents a token is the protocol's own statement, so
    // a message that establishes the session is never asked for one.
    if constexpr (request_type::requires_session) {
        if (!session.is_logged_in()) {
            fail(out) << "You must be logged in to run get-next-fire." << std::endl;
            return;
        }
    }

    const std::vector<flag_spec> specs{};
    const auto parsed = parse_args(args, specs);
    if (!parsed) {
        fail(out) << parsed.error() << std::endl;
        return;
    }

    constexpr std::size_t positional_count = 1;
    if (parsed->positionals.size() != positional_count) {
        fail(out) << "Expected " << positional_count << " arguments, got "
                  << parsed->positionals.size() << "." << std::endl;
        return;
    }

    request_type req;
    std::size_t next = 0;
    try {
        req.definition_ids = report_operations_split_list_token(parsed->positionals[next++]);
    } catch (const std::exception& e) {
        fail(out) << e.what() << std::endl;
        return;
    }

    std::optional<ores::reporting::messaging::get_next_fire_response> result;
    if constexpr (request_type::requires_session) {
        result = do_auth_request<ores::reporting::messaging::get_next_fire_response>(
            out, session, std::string(req.nats_subject), req);
    } else {
        result = do_request<ores::reporting::messaging::get_next_fire_response>(
            out, session, std::string(req.nats_subject), req);
    }
    if (!result)
        return;

    out << ores::utility::codec::wire_traits<std::remove_cvref_t<decltype(*result)>>::write_json(
               *result)
        << std::endl;
}

void report_operations_operations_commands::process_resolve_cut(
    std::ostream& out, nats_client& session, const std::vector<std::string>& args) {
    ORES_LOG_SEV(lg(), debug) << "Initiating resolve-cut request.";

    using request_type = ores::reporting::messaging::resolve_cut_request;

    // Whether the command presents a token is the protocol's own statement, so
    // a message that establishes the session is never asked for one.
    if constexpr (request_type::requires_session) {
        if (!session.is_logged_in()) {
            fail(out) << "You must be logged in to run resolve-cut." << std::endl;
            return;
        }
    }

    const std::vector<flag_spec> specs{
        {.name = "preview", .requires_value = true, .default_value = ""},
        {.name = "market_data_snapshot_id", .requires_value = true, .default_value = ""},
        {.name = "deal_population_id", .requires_value = true, .default_value = ""},
        {.name = "reference_data_version", .requires_value = true, .default_value = ""},
        {.name = "engine_version", .requires_value = true, .default_value = ""},
        {.name = "code_version", .requires_value = true, .default_value = ""},
    };
    const auto parsed = parse_args(args, specs);
    if (!parsed) {
        fail(out) << parsed.error() << std::endl;
        return;
    }

    constexpr std::size_t positional_count = 4;
    if (parsed->positionals.size() != positional_count) {
        fail(out) << "Expected " << positional_count << " arguments, got "
                  << parsed->positionals.size() << "." << std::endl;
        return;
    }

    request_type req;
    std::size_t next = 0;
    try {
        req.report_definition_id = ores::shell::app::from_token<boost::uuids::uuid>(
            parsed->positionals[next++], "report_definition_id");
        req.covered_date = parsed->positionals[next++];
        req.scope_code = parsed->positionals[next++];
        req.business_centre_code = parsed->positionals[next++];
        if (const auto& raw_preview = parsed->flag("preview"); !raw_preview.empty()) {
            if (!parse_report_operations_flag(raw_preview, req.preview)) {
                fail(out) << "preview must be 'true' or 'false'." << std::endl;
                return;
            }
        }
        if (const auto& raw_market_data_snapshot_id = parsed->flag("market_data_snapshot_id");
            !raw_market_data_snapshot_id.empty()) {
            req.market_data_snapshot_id = raw_market_data_snapshot_id;
        }
        if (const auto& raw_deal_population_id = parsed->flag("deal_population_id");
            !raw_deal_population_id.empty()) {
            req.deal_population_id = raw_deal_population_id;
        }
        if (const auto& raw_reference_data_version = parsed->flag("reference_data_version");
            !raw_reference_data_version.empty()) {
            req.reference_data_version = raw_reference_data_version;
        }
        if (const auto& raw_engine_version = parsed->flag("engine_version");
            !raw_engine_version.empty()) {
            req.engine_version = raw_engine_version;
        }
        if (const auto& raw_code_version = parsed->flag("code_version");
            !raw_code_version.empty()) {
            req.code_version = raw_code_version;
        }
    } catch (const std::exception& e) {
        fail(out) << e.what() << std::endl;
        return;
    }

    std::optional<ores::reporting::messaging::resolve_cut_response> result;
    if constexpr (request_type::requires_session) {
        result = do_auth_request<ores::reporting::messaging::resolve_cut_response>(
            out, session, std::string(req.nats_subject), req);
    } else {
        result = do_request<ores::reporting::messaging::resolve_cut_response>(
            out, session, std::string(req.nats_subject), req);
    }
    if (!result)
        return;

    out << ores::utility::codec::wire_traits<std::remove_cvref_t<decltype(*result)>>::write_json(
               *result)
        << std::endl;
}

void report_operations_operations_commands::process_list_cut_rows(
    std::ostream& out, nats_client& session, const std::vector<std::string>& args) {
    ORES_LOG_SEV(lg(), debug) << "Initiating list-cut-rows request.";

    using request_type = ores::reporting::messaging::list_cut_rows_request;

    // Whether the command presents a token is the protocol's own statement, so
    // a message that establishes the session is never asked for one.
    if constexpr (request_type::requires_session) {
        if (!session.is_logged_in()) {
            fail(out) << "You must be logged in to run list-cut-rows." << std::endl;
            return;
        }
    }

    const std::vector<flag_spec> specs{
        {.name = "kind_code", .requires_value = true, .default_value = ""},
        {.name = "month", .requires_value = true, .default_value = ""},
        {.name = "search", .requires_value = true, .default_value = ""},
        {.name = "state", .requires_value = true, .default_value = ""},
        {.name = "offset", .requires_value = true, .default_value = ""},
        {.name = "limit", .requires_value = true, .default_value = ""},
    };
    const auto parsed = parse_args(args, specs);
    if (!parsed) {
        fail(out) << parsed.error() << std::endl;
        return;
    }

    constexpr std::size_t positional_count = 0;
    if (parsed->positionals.size() != positional_count) {
        fail(out) << "Expected " << positional_count << " arguments, got "
                  << parsed->positionals.size() << "." << std::endl;
        return;
    }

    request_type req;
    try {
        if (const auto& raw_kind_code = parsed->flag("kind_code"); !raw_kind_code.empty()) {
            req.kind_code = raw_kind_code;
        }
        if (const auto& raw_month = parsed->flag("month"); !raw_month.empty()) {
            req.month = raw_month;
        }
        if (const auto& raw_search = parsed->flag("search"); !raw_search.empty()) {
            req.search = raw_search;
        }
        if (const auto& raw_state = parsed->flag("state"); !raw_state.empty()) {
            req.state = raw_state;
        }
        if (const auto& raw_offset = parsed->flag("offset"); !raw_offset.empty()) {
            req.offset = ores::shell::app::from_token<std::uint32_t>(raw_offset, "offset");
        }
        if (const auto& raw_limit = parsed->flag("limit"); !raw_limit.empty()) {
            req.limit = ores::shell::app::from_token<std::uint32_t>(raw_limit, "limit");
        }
    } catch (const std::exception& e) {
        fail(out) << e.what() << std::endl;
        return;
    }

    std::optional<ores::reporting::messaging::list_cut_rows_response> result;
    if constexpr (request_type::requires_session) {
        result = do_auth_request<ores::reporting::messaging::list_cut_rows_response>(
            out, session, std::string(req.nats_subject), req);
    } else {
        result = do_request<ores::reporting::messaging::list_cut_rows_response>(
            out, session, std::string(req.nats_subject), req);
    }
    if (!result)
        return;

    out << ores::utility::codec::wire_traits<std::remove_cvref_t<decltype(*result)>>::write_json(
               *result)
        << std::endl;
}

void report_operations_operations_commands::process_get_cut_record(
    std::ostream& out, nats_client& session, const std::vector<std::string>& args) {
    ORES_LOG_SEV(lg(), debug) << "Initiating get-cut-record request.";

    using request_type = ores::reporting::messaging::get_cut_record_request;

    // Whether the command presents a token is the protocol's own statement, so
    // a message that establishes the session is never asked for one.
    if constexpr (request_type::requires_session) {
        if (!session.is_logged_in()) {
            fail(out) << "You must be logged in to run get-cut-record." << std::endl;
            return;
        }
    }

    const std::vector<flag_spec> specs{};
    const auto parsed = parse_args(args, specs);
    if (!parsed) {
        fail(out) << parsed.error() << std::endl;
        return;
    }

    constexpr std::size_t positional_count = 1;
    if (parsed->positionals.size() != positional_count) {
        fail(out) << "Expected " << positional_count << " arguments, got "
                  << parsed->positionals.size() << "." << std::endl;
        return;
    }

    request_type req;
    std::size_t next = 0;
    try {
        req.cut_id =
            ores::shell::app::from_token<boost::uuids::uuid>(parsed->positionals[next++], "cut_id");
    } catch (const std::exception& e) {
        fail(out) << e.what() << std::endl;
        return;
    }

    std::optional<ores::reporting::messaging::get_cut_record_response> result;
    if constexpr (request_type::requires_session) {
        result = do_auth_request<ores::reporting::messaging::get_cut_record_response>(
            out, session, std::string(req.nats_subject), req);
    } else {
        result = do_request<ores::reporting::messaging::get_cut_record_response>(
            out, session, std::string(req.nats_subject), req);
    }
    if (!result)
        return;

    out << ores::utility::codec::wire_traits<std::remove_cvref_t<decltype(*result)>>::write_json(
               *result)
        << std::endl;
}

void report_operations_operations_commands::process_take_cut(std::ostream& out,
                                                             nats_client& session,
                                                             const std::vector<std::string>& args) {
    ORES_LOG_SEV(lg(), debug) << "Initiating take-cut request.";

    using request_type = ores::reporting::messaging::take_cut_request;

    // Whether the command presents a token is the protocol's own statement, so
    // a message that establishes the session is never asked for one.
    if constexpr (request_type::requires_session) {
        if (!session.is_logged_in()) {
            fail(out) << "You must be logged in to run take-cut." << std::endl;
            return;
        }
    }

    const std::vector<flag_spec> specs{
        {.name = "cut_time_code", .requires_value = true, .default_value = ""},
        {.name = "preview", .requires_value = true, .default_value = ""},
    };
    const auto parsed = parse_args(args, specs);
    if (!parsed) {
        fail(out) << parsed.error() << std::endl;
        return;
    }

    constexpr std::size_t positional_count = 6;
    if (parsed->positionals.size() != positional_count) {
        fail(out) << "Expected " << positional_count << " arguments, got "
                  << parsed->positionals.size() << "." << std::endl;
        return;
    }

    request_type req;
    std::size_t next = 0;
    try {
        req.kind_code = parsed->positionals[next++];
        req.scope_code = parsed->positionals[next++];
        req.business_centre_code = parsed->positionals[next++];
        req.timepoint = parsed->positionals[next++];
        req.timepoint_timezone = parsed->positionals[next++];
        req.reason = parsed->positionals[next++];
        if (const auto& raw_cut_time_code = parsed->flag("cut_time_code");
            !raw_cut_time_code.empty()) {
            req.cut_time_code = raw_cut_time_code;
        }
        if (const auto& raw_preview = parsed->flag("preview"); !raw_preview.empty()) {
            if (!parse_report_operations_flag(raw_preview, req.preview)) {
                fail(out) << "preview must be 'true' or 'false'." << std::endl;
                return;
            }
        }
    } catch (const std::exception& e) {
        fail(out) << e.what() << std::endl;
        return;
    }

    std::optional<ores::reporting::messaging::take_cut_response> result;
    if constexpr (request_type::requires_session) {
        result = do_auth_request<ores::reporting::messaging::take_cut_response>(
            out, session, std::string(req.nats_subject), req);
    } else {
        result = do_request<ores::reporting::messaging::take_cut_response>(
            out, session, std::string(req.nats_subject), req);
    }
    if (!result)
        return;

    out << ores::utility::codec::wire_traits<std::remove_cvref_t<decltype(*result)>>::write_json(
               *result)
        << std::endl;
}

void report_operations_operations_commands::process_list_cut_authorisation_subjects(
    std::ostream& out, nats_client& session, const std::vector<std::string>& args) {
    ORES_LOG_SEV(lg(), debug) << "Initiating list-cut-authorisation-subjects request.";

    using request_type = ores::reporting::messaging::list_cut_authorisation_subjects_request;

    // Whether the command presents a token is the protocol's own statement, so
    // a message that establishes the session is never asked for one.
    if constexpr (request_type::requires_session) {
        if (!session.is_logged_in()) {
            fail(out) << "You must be logged in to run list-cut-authorisation-subjects."
                      << std::endl;
            return;
        }
    }

    const std::vector<flag_spec> specs{};
    const auto parsed = parse_args(args, specs);
    if (!parsed) {
        fail(out) << parsed.error() << std::endl;
        return;
    }

    constexpr std::size_t positional_count = 1;
    if (parsed->positionals.size() != positional_count) {
        fail(out) << "Expected " << positional_count << " arguments, got "
                  << parsed->positionals.size() << "." << std::endl;
        return;
    }

    request_type req;
    std::size_t next = 0;
    try {
        req.request_ids = report_operations_split_list_token(parsed->positionals[next++]);
    } catch (const std::exception& e) {
        fail(out) << e.what() << std::endl;
        return;
    }

    std::optional<ores::reporting::messaging::list_cut_authorisation_subjects_response> result;
    if constexpr (request_type::requires_session) {
        result =
            do_auth_request<ores::reporting::messaging::list_cut_authorisation_subjects_response>(
                out, session, std::string(req.nats_subject), req);
    } else {
        result = do_request<ores::reporting::messaging::list_cut_authorisation_subjects_response>(
            out, session, std::string(req.nats_subject), req);
    }
    if (!result)
        return;

    out << ores::utility::codec::wire_traits<std::remove_cvref_t<decltype(*result)>>::write_json(
               *result)
        << std::endl;
}

void report_operations_operations_commands::process_get_market_readiness(
    std::ostream& out, nats_client& session, const std::vector<std::string>& args) {
    ORES_LOG_SEV(lg(), debug) << "Initiating get-market-readiness request.";

    using request_type = ores::reporting::messaging::get_market_readiness_request;

    // Whether the command presents a token is the protocol's own statement, so
    // a message that establishes the session is never asked for one.
    if constexpr (request_type::requires_session) {
        if (!session.is_logged_in()) {
            fail(out) << "You must be logged in to run get-market-readiness." << std::endl;
            return;
        }
    }

    const std::vector<flag_spec> specs{};
    const auto parsed = parse_args(args, specs);
    if (!parsed) {
        fail(out) << parsed.error() << std::endl;
        return;
    }

    constexpr std::size_t positional_count = 2;
    if (parsed->positionals.size() != positional_count) {
        fail(out) << "Expected " << positional_count << " arguments, got "
                  << parsed->positionals.size() << "." << std::endl;
        return;
    }

    request_type req;
    std::size_t next = 0;
    try {
        req.book_ids = report_operations_split_list_token(parsed->positionals[next++]);
        req.as_of = ores::shell::app::from_token<std::optional<std::string>>(
            parsed->positionals[next++], "as_of");
    } catch (const std::exception& e) {
        fail(out) << e.what() << std::endl;
        return;
    }

    std::optional<ores::reporting::messaging::get_market_readiness_response> result;
    if constexpr (request_type::requires_session) {
        result = do_auth_request<ores::reporting::messaging::get_market_readiness_response>(
            out, session, std::string(req.nats_subject), req);
    } else {
        result = do_request<ores::reporting::messaging::get_market_readiness_response>(
            out, session, std::string(req.nats_subject), req);
    }
    if (!result)
        return;

    out << ores::utility::codec::wire_traits<std::remove_cvref_t<decltype(*result)>>::write_json(
               *result)
        << std::endl;
}

}
