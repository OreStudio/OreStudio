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
#include "ores.shell/app/commands/reporting/run_comparison_operations_commands.hpp"
#include "ores.reporting.api/messaging/run_comparison_protocol.hpp"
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
 * @brief Read a boolean token, which the shell spells out as a word.
 */
bool parse_run_comparison_flag(const std::string& value, bool& out) {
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

void run_comparison_operations_commands::register_commands(cli::Menu& root_menu,
                                                           nats_client& session) {
    auto menu = std::make_unique<cli::Menu>("run_comparison");

    menu->Insert(
        "compare-runs",
        [&session](std::ostream& out, std::vector<std::string> args) {
            process_compare_runs(std::ref(out), std::ref(session), std::move(args));
        },
        "compare-runs <composite_instance_id> <baseline_id> <candidate_id> [--level <v>] "
        "[--tolerance <v>] [--only_moved <v>] [--check_inputs <v>] [--classify <v>]");

    menu->Insert(
        "raise-comparison-signoff",
        [&session](std::ostream& out, std::vector<std::string> args) {
            process_raise_comparison_signoff(std::ref(out), std::ref(session), std::move(args));
        },
        "raise-comparison-signoff <composite_instance_id> <reason> [--tolerance <v>]");

    ores::shell::app::insert_menu(root_menu, std::move(menu));
}

void run_comparison_operations_commands::process_compare_runs(
    std::ostream& out, nats_client& session, const std::vector<std::string>& args) {
    ORES_LOG_SEV(lg(), debug) << "Initiating compare-runs request.";

    using request_type = ores::reporting::messaging::compare_runs_request;

    // Whether the command presents a token is the protocol's own statement, so
    // a message that establishes the session is never asked for one.
    if constexpr (request_type::requires_session) {
        if (!session.is_logged_in()) {
            fail(out) << "You must be logged in to run compare-runs." << std::endl;
            return;
        }
    }

    const std::vector<flag_spec> specs{
        {.name = "level", .requires_value = true, .default_value = ""},
        {.name = "tolerance", .requires_value = true, .default_value = ""},
        {.name = "only_moved", .requires_value = true, .default_value = ""},
        {.name = "check_inputs", .requires_value = true, .default_value = ""},
        {.name = "classify", .requires_value = true, .default_value = ""},
    };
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
        req.composite_instance_id = parsed->positionals[next++];
        req.baseline_id = parsed->positionals[next++];
        req.candidate_id = parsed->positionals[next++];
        if (const auto& raw_level = parsed->flag("level"); !raw_level.empty()) {
            req.level = raw_level;
        }
        if (const auto& raw_tolerance = parsed->flag("tolerance"); !raw_tolerance.empty()) {
            req.tolerance = ores::shell::app::from_token<double>(raw_tolerance, "tolerance");
        }
        if (const auto& raw_only_moved = parsed->flag("only_moved"); !raw_only_moved.empty()) {
            if (!parse_run_comparison_flag(raw_only_moved, req.only_moved)) {
                fail(out) << "only_moved must be 'true' or 'false'." << std::endl;
                return;
            }
        }
        if (const auto& raw_check_inputs = parsed->flag("check_inputs");
            !raw_check_inputs.empty()) {
            if (!parse_run_comparison_flag(raw_check_inputs, req.check_inputs)) {
                fail(out) << "check_inputs must be 'true' or 'false'." << std::endl;
                return;
            }
        }
        if (const auto& raw_classify = parsed->flag("classify"); !raw_classify.empty()) {
            if (!parse_run_comparison_flag(raw_classify, req.classify)) {
                fail(out) << "classify must be 'true' or 'false'." << std::endl;
                return;
            }
        }
    } catch (const std::exception& e) {
        fail(out) << e.what() << std::endl;
        return;
    }

    std::optional<ores::reporting::messaging::compare_runs_response> result;
    if constexpr (request_type::requires_session) {
        result = do_auth_request<ores::reporting::messaging::compare_runs_response>(
            out, session, std::string(req.nats_subject), req);
    } else {
        result = do_request<ores::reporting::messaging::compare_runs_response>(
            out, session, std::string(req.nats_subject), req);
    }
    if (!result)
        return;

    out << ores::utility::codec::wire_traits<std::remove_cvref_t<decltype(*result)>>::write_json(
               *result)
        << std::endl;
}

void run_comparison_operations_commands::process_raise_comparison_signoff(
    std::ostream& out, nats_client& session, const std::vector<std::string>& args) {
    ORES_LOG_SEV(lg(), debug) << "Initiating raise-comparison-signoff request.";

    using request_type = ores::reporting::messaging::raise_comparison_signoff_request;

    // Whether the command presents a token is the protocol's own statement, so
    // a message that establishes the session is never asked for one.
    if constexpr (request_type::requires_session) {
        if (!session.is_logged_in()) {
            fail(out) << "You must be logged in to run raise-comparison-signoff." << std::endl;
            return;
        }
    }

    const std::vector<flag_spec> specs{
        {.name = "tolerance", .requires_value = true, .default_value = ""},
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
        req.composite_instance_id = parsed->positionals[next++];
        req.reason = parsed->positionals[next++];
        if (const auto& raw_tolerance = parsed->flag("tolerance"); !raw_tolerance.empty()) {
            req.tolerance = ores::shell::app::from_token<double>(raw_tolerance, "tolerance");
        }
    } catch (const std::exception& e) {
        fail(out) << e.what() << std::endl;
        return;
    }

    std::optional<ores::reporting::messaging::raise_comparison_signoff_response> result;
    if constexpr (request_type::requires_session) {
        result = do_auth_request<ores::reporting::messaging::raise_comparison_signoff_response>(
            out, session, std::string(req.nats_subject), req);
    } else {
        result = do_request<ores::reporting::messaging::raise_comparison_signoff_response>(
            out, session, std::string(req.nats_subject), req);
    }
    if (!result)
        return;

    out << ores::utility::codec::wire_traits<std::remove_cvref_t<decltype(*result)>>::write_json(
               *result)
        << std::endl;
}

}
