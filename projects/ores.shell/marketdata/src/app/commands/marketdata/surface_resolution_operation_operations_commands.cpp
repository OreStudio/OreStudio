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
#include "ores.shell/app/commands/marketdata/surface_resolution_operation_operations_commands.hpp"
#include "ores.marketdata.api/messaging/surface_resolution_operation_protocol.hpp"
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

void surface_resolution_operation_operations_commands::register_commands(cli::Menu& root_menu,
                                                                         nats_client& session) {
    auto menu = std::make_unique<cli::Menu>("surface_resolution_operation");

    menu->Insert(
        "record-surface-resolution",
        [&session](std::ostream& out, std::vector<std::string> args) {
            process_record_surface_resolution(std::ref(out), std::ref(session), std::move(args));
        },
        "record-surface-resolution <surface_kind> <blueprint_id> <as_of> <resolution_kind> "
        "<reason_code> <commentary> [--target <v>] [--value <v>]");

    menu->Insert(
        "withdraw-surface-resolution",
        [&session](std::ostream& out, std::vector<std::string> args) {
            process_withdraw_surface_resolution(std::ref(out), std::ref(session), std::move(args));
        },
        "withdraw-surface-resolution <id> <reason_code> <commentary>");

    ores::shell::app::insert_menu(root_menu, std::move(menu));
}

void surface_resolution_operation_operations_commands::process_record_surface_resolution(
    std::ostream& out, nats_client& session, const std::vector<std::string>& args) {
    ORES_LOG_SEV(lg(), debug) << "Initiating record-surface-resolution request.";

    using request_type = ores::marketdata::messaging::record_surface_resolution_request;

    // Whether the command presents a token is the protocol's own statement, so
    // a message that establishes the session is never asked for one.
    if constexpr (request_type::requires_session) {
        if (!session.is_logged_in()) {
            fail(out) << "You must be logged in to run record-surface-resolution." << std::endl;
            return;
        }
    }

    const std::vector<flag_spec> specs{
        {.name = "target", .requires_value = true, .default_value = ""},
        {.name = "value", .requires_value = true, .default_value = ""},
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
        req.surface_kind = parsed->positionals[next++];
        req.blueprint_id = parsed->positionals[next++];
        req.as_of = ores::shell::app::from_token<std::chrono::system_clock::time_point>(
            parsed->positionals[next++], "as_of");
        req.resolution_kind = parsed->positionals[next++];
        req.reason_code = parsed->positionals[next++];
        req.commentary = parsed->positionals[next++];
        if (const auto& raw_target = parsed->flag("target"); !raw_target.empty()) {
            req.target = raw_target;
        }
        if (const auto& raw_value = parsed->flag("value"); !raw_value.empty()) {
            req.value = ores::shell::app::from_token<double>(raw_value, "value");
        }
    } catch (const std::exception& e) {
        fail(out) << e.what() << std::endl;
        return;
    }

    std::optional<ores::marketdata::messaging::record_surface_resolution_response> result;
    if constexpr (request_type::requires_session) {
        result = do_auth_request<ores::marketdata::messaging::record_surface_resolution_response>(
            out, session, std::string(req.nats_subject), req);
    } else {
        result = do_request<ores::marketdata::messaging::record_surface_resolution_response>(
            out, session, std::string(req.nats_subject), req);
    }
    if (!result)
        return;

    out << ores::utility::codec::wire_traits<std::remove_cvref_t<decltype(*result)>>::write_json(
               *result)
        << std::endl;
}

void surface_resolution_operation_operations_commands::process_withdraw_surface_resolution(
    std::ostream& out, nats_client& session, const std::vector<std::string>& args) {
    ORES_LOG_SEV(lg(), debug) << "Initiating withdraw-surface-resolution request.";

    using request_type = ores::marketdata::messaging::withdraw_surface_resolution_request;

    // Whether the command presents a token is the protocol's own statement, so
    // a message that establishes the session is never asked for one.
    if constexpr (request_type::requires_session) {
        if (!session.is_logged_in()) {
            fail(out) << "You must be logged in to run withdraw-surface-resolution." << std::endl;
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
        req.id = parsed->positionals[next++];
        req.reason_code = parsed->positionals[next++];
        req.commentary = parsed->positionals[next++];
    } catch (const std::exception& e) {
        fail(out) << e.what() << std::endl;
        return;
    }

    std::optional<ores::marketdata::messaging::withdraw_surface_resolution_response> result;
    if constexpr (request_type::requires_session) {
        result = do_auth_request<ores::marketdata::messaging::withdraw_surface_resolution_response>(
            out, session, std::string(req.nats_subject), req);
    } else {
        result = do_request<ores::marketdata::messaging::withdraw_surface_resolution_response>(
            out, session, std::string(req.nats_subject), req);
    }
    if (!result)
        return;

    out << ores::utility::codec::wire_traits<std::remove_cvref_t<decltype(*result)>>::write_json(
               *result)
        << std::endl;
}

}
