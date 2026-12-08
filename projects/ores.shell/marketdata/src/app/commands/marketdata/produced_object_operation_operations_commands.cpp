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
#include "ores.shell/app/commands/marketdata/produced_object_operation_operations_commands.hpp"
#include "ores.marketdata.api/messaging/produced_object_operation_protocol.hpp"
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

void produced_object_operation_operations_commands::register_commands(cli::Menu& root_menu,
                                                                      nats_client& session) {
    auto menu = std::make_unique<cli::Menu>("produced_object_operation");

    menu->Insert(
        "list-produced-objects",
        [&session](std::ostream& out, std::vector<std::string> args) {
            process_list_produced_objects(std::ref(out), std::ref(session), std::move(args));
        },
        "list-produced-objects [--party_id <v>] [--asset_class <v>] [--kind <v>] [--health <v>] "
        "[--search <v>] [--offset <v>] [--limit <v>]");

    menu->Insert(
        "list-series-sources",
        [&session](std::ostream& out, std::vector<std::string> args) {
            process_list_series_sources(std::ref(out), std::ref(session), std::move(args));
        },
        "list-series-sources <oresmd_uri>");

    ores::shell::app::insert_menu(root_menu, std::move(menu));
}

void produced_object_operation_operations_commands::process_list_produced_objects(
    std::ostream& out, nats_client& session, const std::vector<std::string>& args) {
    ORES_LOG_SEV(lg(), debug) << "Initiating list-produced-objects request.";

    using request_type = ores::marketdata::messaging::list_produced_objects_request;

    // Whether the command presents a token is the protocol's own statement, so
    // a message that establishes the session is never asked for one.
    if constexpr (request_type::requires_session) {
        if (!session.is_logged_in()) {
            fail(out) << "You must be logged in to run list-produced-objects." << std::endl;
            return;
        }
    }

    const std::vector<flag_spec> specs{
        {.name = "party_id", .requires_value = true, .default_value = ""},
        {.name = "asset_class", .requires_value = true, .default_value = ""},
        {.name = "kind", .requires_value = true, .default_value = ""},
        {.name = "health", .requires_value = true, .default_value = ""},
        {.name = "search", .requires_value = true, .default_value = ""},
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
        if (const auto& raw_party_id = parsed->flag("party_id"); !raw_party_id.empty()) {
            req.party_id = raw_party_id;
        }
        if (const auto& raw_asset_class = parsed->flag("asset_class"); !raw_asset_class.empty()) {
            req.asset_class = raw_asset_class;
        }
        if (const auto& raw_kind = parsed->flag("kind"); !raw_kind.empty()) {
            req.kind = raw_kind;
        }
        if (const auto& raw_health = parsed->flag("health"); !raw_health.empty()) {
            req.health = raw_health;
        }
        if (const auto& raw_search = parsed->flag("search"); !raw_search.empty()) {
            req.search = raw_search;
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

    std::optional<ores::marketdata::messaging::list_produced_objects_response> result;
    if constexpr (request_type::requires_session) {
        result = do_auth_request<ores::marketdata::messaging::list_produced_objects_response>(
            out, session, std::string(req.nats_subject), req);
    } else {
        result = do_request<ores::marketdata::messaging::list_produced_objects_response>(
            out, session, std::string(req.nats_subject), req);
    }
    if (!result)
        return;

    out << ores::utility::codec::wire_traits<std::remove_cvref_t<decltype(*result)>>::write_json(
               *result)
        << std::endl;
}

void produced_object_operation_operations_commands::process_list_series_sources(
    std::ostream& out, nats_client& session, const std::vector<std::string>& args) {
    ORES_LOG_SEV(lg(), debug) << "Initiating list-series-sources request.";

    using request_type = ores::marketdata::messaging::list_series_sources_request;

    // Whether the command presents a token is the protocol's own statement, so
    // a message that establishes the session is never asked for one.
    if constexpr (request_type::requires_session) {
        if (!session.is_logged_in()) {
            fail(out) << "You must be logged in to run list-series-sources." << std::endl;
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
        req.oresmd_uri = parsed->positionals[next++];
    } catch (const std::exception& e) {
        fail(out) << e.what() << std::endl;
        return;
    }

    std::optional<ores::marketdata::messaging::list_series_sources_response> result;
    if constexpr (request_type::requires_session) {
        result = do_auth_request<ores::marketdata::messaging::list_series_sources_response>(
            out, session, std::string(req.nats_subject), req);
    } else {
        result = do_request<ores::marketdata::messaging::list_series_sources_response>(
            out, session, std::string(req.nats_subject), req);
    }
    if (!result)
        return;

    out << ores::utility::codec::wire_traits<std::remove_cvref_t<decltype(*result)>>::write_json(
               *result)
        << std::endl;
}

}
