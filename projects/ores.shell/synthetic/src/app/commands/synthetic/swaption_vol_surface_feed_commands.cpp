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
 * Template: cpp_shell_command_impl.cpp.mustache
 * To modify, update the template and regenerate.
 */
#include "ores.shell/app/commands/synthetic/swaption_vol_surface_feed_commands.hpp"
#include "ores.platform/time/datetime.hpp"
#include "ores.shell/app/command_args.hpp"
#include "ores.shell/app/command_feedback.hpp"
#include "ores.shell/app/command_token.hpp"
#include "ores.shell/app/request_helpers.hpp"
#include "ores.shell/app/shell_root_menu.hpp"
#include "ores.synthetic.api/messaging/swaption_vol_surface_feed_protocol.hpp"
#include "ores.utility/codec/wire_traits_fwd.hpp"
#include <boost/asio/ip/address.hpp>
#include <boost/uuid/random_generator.hpp>
#include <chrono>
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
namespace messaging = ores::synthetic::messaging;

namespace {

/**
 * @brief Fill one request member from one token.
 *
 * A member's own type decides how its token reads, so the caller states the
 * token and the name it answers to and nothing else. The four cases are the
 * four shapes a token has: a word, a flag, a comma-separated list and
 * everything from_token already converts.
 */
template <typename T>
void swaption_vol_surface_feed_read_token(T& target,
                                          const std::string& raw,
                                          const std::string& name) {
    if constexpr (std::is_same_v<T, std::string>) {
        target = raw;
    } else if constexpr (std::is_same_v<T, bool>) {
        if (raw.empty() || raw == "false") {
            target = false;
        } else if (raw == "true") {
            target = true;
        } else {
            throw std::invalid_argument(name + " must be 'true' or 'false'");
        }
    } else if constexpr (std::is_same_v<T, std::chrono::system_clock::time_point>) {
        target = ores::platform::time::datetime::from_iso8601_utc(raw);
    } else if constexpr (std::is_same_v<T, boost::asio::ip::address>) {
        target = boost::asio::ip::make_address(raw);
    } else if constexpr (std::is_same_v<T, std::vector<std::string>>) {
        target.clear();
        std::string current;
        for (const char c : raw) {
            if (c == ',') {
                target.push_back(current);
                current.clear();
            } else {
                current.push_back(c);
            }
        }
        target.push_back(current);
    } else {
        target = ores::shell::app::from_token<T>(raw, name);
    }
}

/// Apply the page and the order a caller stated, leaving the defaults alone.
template <typename Request>
void swaption_vol_surface_feed_apply_page(Request& req, const parsed_args& parsed) {
    if (const auto& raw = parsed.flag("offset"); !raw.empty()) {
        req.offset = ores::shell::app::from_token<std::uint32_t>(raw, "offset");
    }
    if (const auto& raw = parsed.flag("limit"); !raw.empty()) {
        req.limit = ores::shell::app::from_token<std::uint32_t>(raw, "limit");
    }
    if (const auto& raw = parsed.flag("order"); !raw.empty()) {
        req.order.field = raw;
    }
    req.order.descending = parsed.flag_set("desc");
}

}

void swaption_vol_surface_feed_commands::register_commands(cli::Menu& root_menu,
                                                           nats_client& session) {
    auto menu = std::make_unique<cli::Menu>("swaption_vol_surface_feeds");

    menu->Insert(
        "list",
        [&session](std::ostream& out, std::vector<std::string> args) {
            process_list(std::ref(out), std::ref(session), std::move(args));
        },
        "list [--offset <n>] [--limit <n>] [--order <field>] [--desc]");

    menu->Insert(
        "get",
        [&session](std::ostream& out, std::vector<std::string> args) {
            process_get(std::ref(out), std::ref(session), std::move(args));
        },
        "get <id>");

    menu->Insert(
        "get-many",
        [&session](std::ostream& out, std::vector<std::string> args) {
            process_get_many(std::ref(out), std::ref(session), std::move(args));
        },
        "get-many <id>");

    menu->Insert(
        "add",
        [&session](std::ostream& out, std::vector<std::string> args) {
            process_add(std::ref(out), std::ref(session), std::move(args));
        },
        "add <config_id> <currency_code> <source_name> <ticks_per_hour> <enabled> <auto_start> "
        "<folder_id> <asset_class_code> <arrival_mode> <branching_ratio> <decay> <sensitivity> "
        "<skew_reversion> <skew_volatility> <curvature_reversion> <curvature_volatility> "
        "<rate_skew_correlation> <segment_correlation> <variance_reversion> <variance_volatility> "
        "<noise_scale> <expiries> <terms> <curve_name> <reason> <commentary>");

    menu->Insert(
        "set",
        [&session](std::ostream& out, std::vector<std::string> args) {
            process_set(std::ref(out), std::ref(session), std::move(args));
        },
        "set <id> <config_id> <currency_code> <source_name> <ticks_per_hour> <enabled> "
        "<auto_start> <folder_id> <asset_class_code> <arrival_mode> <branching_ratio> <decay> "
        "<sensitivity> <skew_reversion> <skew_volatility> <curvature_reversion> "
        "<curvature_volatility> <rate_skew_correlation> <segment_correlation> <variance_reversion> "
        "<variance_volatility> <noise_scale> <expiries> <terms> <curve_name> <reason> <commentary> "
        "[--version <n>]");

    menu->Insert(
        "put-many",
        [&session](std::ostream& out, std::vector<std::string> args) {
            process_put_many(std::ref(out), std::ref(session), std::move(args));
        },
        "put-many --count <n> <id> <config_id> <currency_code> <source_name> <ticks_per_hour> "
        "<enabled> <auto_start> <folder_id> <asset_class_code> <arrival_mode> <branching_ratio> "
        "<decay> <sensitivity> <skew_reversion> <skew_volatility> <curvature_reversion> "
        "<curvature_volatility> <rate_skew_correlation> <segment_correlation> <variance_reversion> "
        "<variance_volatility> <noise_scale> <expiries> <terms> <curve_name> <reason> "
        "<commentary>");

    menu->Insert(
        "delete",
        [&session](std::ostream& out, std::vector<std::string> args) {
            process_delete(std::ref(out), std::ref(session), std::move(args));
        },
        "delete <id> <reason> <commentary> [--version <n>]");

    menu->Insert(
        "delete-many",
        [&session](std::ostream& out, std::vector<std::string> args) {
            process_delete_many(std::ref(out), std::ref(session), std::move(args));
        },
        "delete-many <id> <reason> <commentary>");

    menu->Insert(
        "versions",
        [&session](std::ostream& out, std::vector<std::string> args) {
            process_versions(std::ref(out), std::ref(session), std::move(args));
        },
        "versions <id> [--offset <n>] [--limit <n>] [--order <field>] [--desc]");

    menu->Insert(
        "version",
        [&session](std::ostream& out, std::vector<std::string> args) {
            process_version(std::ref(out), std::ref(session), std::move(args));
        },
        "version <id> --version <n>");

    ores::shell::app::insert_menu(root_menu, std::move(menu));
}

void swaption_vol_surface_feed_commands::process_list(std::ostream& out,
                                                      nats_client& session,
                                                      const std::vector<std::string>& args) {
    ORES_LOG_SEV(lg(), debug) << "Initiating list request.";

    using request_type = messaging::list_swaption_vol_surface_feeds_request;
    if constexpr (request_type::requires_session) {
        if (!session.is_logged_in()) {
            fail(out) << "You must be logged in to run list." << std::endl;
            return;
        }
    }

    const std::vector<flag_spec> specs{
        {.name = "offset", .requires_value = true, .default_value = ""},
        {.name = "limit", .requires_value = true, .default_value = ""},
        {.name = "order", .requires_value = true, .default_value = ""},
        {.name = "desc", .requires_value = false, .default_value = "false"},
    };
    const auto parsed = parse_args(args, specs);
    if (!parsed) {
        fail(out) << parsed.error() << std::endl;
        return;
    }

    request_type req;
    [[maybe_unused]] std::size_t next = 0;
    try {

        swaption_vol_surface_feed_apply_page(req, *parsed);
        if (!parsed->positionals.empty()) {
            fail(out) << "Expected no arguments, got " << parsed->positionals.size() << "."
                      << std::endl;
            return;
        }
    } catch (const std::exception& e) {
        fail(out) << e.what() << std::endl;
        return;
    }

    auto result = do_auth_request<messaging::list_swaption_vol_surface_feeds_response>(
        out, session, std::string(req.nats_subject), req);
    if (!result)
        return;

    out << ores::utility::codec::wire_traits<std::remove_cvref_t<decltype(*result)>>::write_json(
               *result)
        << std::endl;
}

void swaption_vol_surface_feed_commands::process_get(std::ostream& out,
                                                     nats_client& session,
                                                     const std::vector<std::string>& args) {
    ORES_LOG_SEV(lg(), debug) << "Initiating get request.";

    using request_type = messaging::get_swaption_vol_surface_feed_request;
    if constexpr (request_type::requires_session) {
        if (!session.is_logged_in()) {
            fail(out) << "You must be logged in to run get." << std::endl;
            return;
        }
    }

    const std::vector<flag_spec> specs{};
    const auto parsed = parse_args(args, specs);
    if (!parsed) {
        fail(out) << parsed.error() << std::endl;
        return;
    }

    request_type req;
    [[maybe_unused]] std::size_t next = 0;
    try {

        if (parsed->positionals.size() != 1) {
            fail(out) << "Expected 1 arguments, got " << parsed->positionals.size() << "."
                      << std::endl;
            return;
        }
        swaption_vol_surface_feed_read_token(req.key.id, parsed->positionals[next++], "id");
    } catch (const std::exception& e) {
        fail(out) << e.what() << std::endl;
        return;
    }

    auto result = do_auth_request<messaging::get_swaption_vol_surface_feed_response>(
        out, session, std::string(req.nats_subject), req);
    if (!result)
        return;

    out << ores::utility::codec::wire_traits<std::remove_cvref_t<decltype(*result)>>::write_json(
               *result)
        << std::endl;
}

void swaption_vol_surface_feed_commands::process_get_many(std::ostream& out,
                                                          nats_client& session,
                                                          const std::vector<std::string>& args) {
    ORES_LOG_SEV(lg(), debug) << "Initiating get-many request.";

    using request_type = messaging::get_many_swaption_vol_surface_feeds_request;
    if constexpr (request_type::requires_session) {
        if (!session.is_logged_in()) {
            fail(out) << "You must be logged in to run get-many." << std::endl;
            return;
        }
    }

    const std::vector<flag_spec> specs{};
    const auto parsed = parse_args(args, specs);
    if (!parsed) {
        fail(out) << parsed.error() << std::endl;
        return;
    }

    request_type req;
    [[maybe_unused]] std::size_t next = 0;
    try {

        if (parsed->positionals.empty() || parsed->positionals.size() % 1 != 0) {
            fail(out) << "Expected a multiple of 1 arguments, got " << parsed->positionals.size()
                      << "." << std::endl;
            return;
        }
        for (std::size_t i = 0; i < parsed->positionals.size(); i += 1) {
            messaging::swaption_vol_surface_feed_key key;
            swaption_vol_surface_feed_read_token(key.id, parsed->positionals[i + 0], "id");
            req.keys.push_back(std::move(key));
        }
    } catch (const std::exception& e) {
        fail(out) << e.what() << std::endl;
        return;
    }

    auto result = do_auth_request<messaging::get_many_swaption_vol_surface_feeds_response>(
        out, session, std::string(req.nats_subject), req);
    if (!result)
        return;

    out << ores::utility::codec::wire_traits<std::remove_cvref_t<decltype(*result)>>::write_json(
               *result)
        << std::endl;
}

void swaption_vol_surface_feed_commands::process_add(std::ostream& out,
                                                     nats_client& session,
                                                     const std::vector<std::string>& args) {
    ORES_LOG_SEV(lg(), debug) << "Initiating add request.";

    using request_type = messaging::put_swaption_vol_surface_feed_request;
    if constexpr (request_type::requires_session) {
        if (!session.is_logged_in()) {
            fail(out) << "You must be logged in to run add." << std::endl;
            return;
        }
    }

    const std::vector<flag_spec> specs{};
    const auto parsed = parse_args(args, specs);
    if (!parsed) {
        fail(out) << parsed.error() << std::endl;
        return;
    }

    request_type req;
    [[maybe_unused]] std::size_t next = 0;
    try {

        if (parsed->positionals.size() != 24 + 2) {
            fail(out) << "Expected " << (24 + 2) << " arguments, got " << parsed->positionals.size()
                      << "." << std::endl;
            return;
        }
        req.change.write.id = boost::uuids::random_generator()();
        swaption_vol_surface_feed_read_token(
            req.change.write.config_id, parsed->positionals[next++], "config_id");
        swaption_vol_surface_feed_read_token(
            req.change.write.currency_code, parsed->positionals[next++], "currency_code");
        swaption_vol_surface_feed_read_token(
            req.change.write.source_name, parsed->positionals[next++], "source_name");
        swaption_vol_surface_feed_read_token(
            req.change.write.ticks_per_hour, parsed->positionals[next++], "ticks_per_hour");
        swaption_vol_surface_feed_read_token(
            req.change.write.enabled, parsed->positionals[next++], "enabled");
        swaption_vol_surface_feed_read_token(
            req.change.write.auto_start, parsed->positionals[next++], "auto_start");
        swaption_vol_surface_feed_read_token(
            req.change.write.folder_id, parsed->positionals[next++], "folder_id");
        swaption_vol_surface_feed_read_token(
            req.change.write.asset_class_code, parsed->positionals[next++], "asset_class_code");
        swaption_vol_surface_feed_read_token(
            req.change.write.arrival_mode, parsed->positionals[next++], "arrival_mode");
        swaption_vol_surface_feed_read_token(
            req.change.write.branching_ratio, parsed->positionals[next++], "branching_ratio");
        swaption_vol_surface_feed_read_token(
            req.change.write.decay, parsed->positionals[next++], "decay");
        swaption_vol_surface_feed_read_token(
            req.change.write.sensitivity, parsed->positionals[next++], "sensitivity");
        swaption_vol_surface_feed_read_token(
            req.change.write.skew_reversion, parsed->positionals[next++], "skew_reversion");
        swaption_vol_surface_feed_read_token(
            req.change.write.skew_volatility, parsed->positionals[next++], "skew_volatility");
        swaption_vol_surface_feed_read_token(req.change.write.curvature_reversion,
                                             parsed->positionals[next++],
                                             "curvature_reversion");
        swaption_vol_surface_feed_read_token(req.change.write.curvature_volatility,
                                             parsed->positionals[next++],
                                             "curvature_volatility");
        swaption_vol_surface_feed_read_token(req.change.write.rate_skew_correlation,
                                             parsed->positionals[next++],
                                             "rate_skew_correlation");
        swaption_vol_surface_feed_read_token(req.change.write.segment_correlation,
                                             parsed->positionals[next++],
                                             "segment_correlation");
        swaption_vol_surface_feed_read_token(
            req.change.write.variance_reversion, parsed->positionals[next++], "variance_reversion");
        swaption_vol_surface_feed_read_token(req.change.write.variance_volatility,
                                             parsed->positionals[next++],
                                             "variance_volatility");
        swaption_vol_surface_feed_read_token(
            req.change.write.noise_scale, parsed->positionals[next++], "noise_scale");
        swaption_vol_surface_feed_read_token(
            req.change.write.expiries, parsed->positionals[next++], "expiries");
        swaption_vol_surface_feed_read_token(
            req.change.write.terms, parsed->positionals[next++], "terms");
        swaption_vol_surface_feed_read_token(
            req.change.write.curve_name, parsed->positionals[next++], "curve_name");
        req.intent.reason_code = parsed->positionals[next++];
        req.intent.commentary = parsed->positionals[next++];
        req.change.precondition.kind = ores::utility::domain::precondition_kind::must_not_exist;
    } catch (const std::exception& e) {
        fail(out) << e.what() << std::endl;
        return;
    }

    auto result = do_auth_request<messaging::put_swaption_vol_surface_feed_response>(
        out, session, std::string(req.nats_subject), req);
    if (!result)
        return;

    out << ores::utility::codec::wire_traits<std::remove_cvref_t<decltype(*result)>>::write_json(
               *result)
        << std::endl;
}

void swaption_vol_surface_feed_commands::process_set(std::ostream& out,
                                                     nats_client& session,
                                                     const std::vector<std::string>& args) {
    ORES_LOG_SEV(lg(), debug) << "Initiating set request.";

    using request_type = messaging::put_swaption_vol_surface_feed_request;
    if constexpr (request_type::requires_session) {
        if (!session.is_logged_in()) {
            fail(out) << "You must be logged in to run set." << std::endl;
            return;
        }
    }

    const std::vector<flag_spec> specs{
        {.name = "version", .requires_value = true, .default_value = ""},
    };
    const auto parsed = parse_args(args, specs);
    if (!parsed) {
        fail(out) << parsed.error() << std::endl;
        return;
    }

    request_type req;
    [[maybe_unused]] std::size_t next = 0;
    try {

        if (parsed->positionals.size() != 25 + 2) {
            fail(out) << "Expected " << (25 + 2) << " arguments, got " << parsed->positionals.size()
                      << "." << std::endl;
            return;
        }
        swaption_vol_surface_feed_read_token(
            req.change.write.id, parsed->positionals[next++], "id");
        swaption_vol_surface_feed_read_token(
            req.change.write.config_id, parsed->positionals[next++], "config_id");
        swaption_vol_surface_feed_read_token(
            req.change.write.currency_code, parsed->positionals[next++], "currency_code");
        swaption_vol_surface_feed_read_token(
            req.change.write.source_name, parsed->positionals[next++], "source_name");
        swaption_vol_surface_feed_read_token(
            req.change.write.ticks_per_hour, parsed->positionals[next++], "ticks_per_hour");
        swaption_vol_surface_feed_read_token(
            req.change.write.enabled, parsed->positionals[next++], "enabled");
        swaption_vol_surface_feed_read_token(
            req.change.write.auto_start, parsed->positionals[next++], "auto_start");
        swaption_vol_surface_feed_read_token(
            req.change.write.folder_id, parsed->positionals[next++], "folder_id");
        swaption_vol_surface_feed_read_token(
            req.change.write.asset_class_code, parsed->positionals[next++], "asset_class_code");
        swaption_vol_surface_feed_read_token(
            req.change.write.arrival_mode, parsed->positionals[next++], "arrival_mode");
        swaption_vol_surface_feed_read_token(
            req.change.write.branching_ratio, parsed->positionals[next++], "branching_ratio");
        swaption_vol_surface_feed_read_token(
            req.change.write.decay, parsed->positionals[next++], "decay");
        swaption_vol_surface_feed_read_token(
            req.change.write.sensitivity, parsed->positionals[next++], "sensitivity");
        swaption_vol_surface_feed_read_token(
            req.change.write.skew_reversion, parsed->positionals[next++], "skew_reversion");
        swaption_vol_surface_feed_read_token(
            req.change.write.skew_volatility, parsed->positionals[next++], "skew_volatility");
        swaption_vol_surface_feed_read_token(req.change.write.curvature_reversion,
                                             parsed->positionals[next++],
                                             "curvature_reversion");
        swaption_vol_surface_feed_read_token(req.change.write.curvature_volatility,
                                             parsed->positionals[next++],
                                             "curvature_volatility");
        swaption_vol_surface_feed_read_token(req.change.write.rate_skew_correlation,
                                             parsed->positionals[next++],
                                             "rate_skew_correlation");
        swaption_vol_surface_feed_read_token(req.change.write.segment_correlation,
                                             parsed->positionals[next++],
                                             "segment_correlation");
        swaption_vol_surface_feed_read_token(
            req.change.write.variance_reversion, parsed->positionals[next++], "variance_reversion");
        swaption_vol_surface_feed_read_token(req.change.write.variance_volatility,
                                             parsed->positionals[next++],
                                             "variance_volatility");
        swaption_vol_surface_feed_read_token(
            req.change.write.noise_scale, parsed->positionals[next++], "noise_scale");
        swaption_vol_surface_feed_read_token(
            req.change.write.expiries, parsed->positionals[next++], "expiries");
        swaption_vol_surface_feed_read_token(
            req.change.write.terms, parsed->positionals[next++], "terms");
        swaption_vol_surface_feed_read_token(
            req.change.write.curve_name, parsed->positionals[next++], "curve_name");
        req.intent.reason_code = parsed->positionals[next++];
        req.intent.commentary = parsed->positionals[next++];
        req.change.precondition.kind = ores::utility::domain::precondition_kind::any;
        if (const auto& raw = parsed->flag("version"); !raw.empty()) {
            req.change.precondition.kind =
                ores::utility::domain::precondition_kind::must_match_version;
            req.change.precondition.version =
                ores::shell::app::from_token<std::uint32_t>(raw, "version");
        }
    } catch (const std::exception& e) {
        fail(out) << e.what() << std::endl;
        return;
    }

    auto result = do_auth_request<messaging::put_swaption_vol_surface_feed_response>(
        out, session, std::string(req.nats_subject), req);
    if (!result)
        return;

    out << ores::utility::codec::wire_traits<std::remove_cvref_t<decltype(*result)>>::write_json(
               *result)
        << std::endl;
}

void swaption_vol_surface_feed_commands::process_put_many(std::ostream& out,
                                                          nats_client& session,
                                                          const std::vector<std::string>& args) {
    ORES_LOG_SEV(lg(), debug) << "Initiating put-many request.";

    using request_type = messaging::put_many_swaption_vol_surface_feeds_request;
    if constexpr (request_type::requires_session) {
        if (!session.is_logged_in()) {
            fail(out) << "You must be logged in to run put-many." << std::endl;
            return;
        }
    }

    const std::vector<flag_spec> specs{
        {.name = "count", .requires_value = true, .default_value = ""},
    };
    const auto parsed = parse_args(args, specs);
    if (!parsed) {
        fail(out) << parsed.error() << std::endl;
        return;
    }

    request_type req;
    [[maybe_unused]] std::size_t next = 0;
    try {

        const auto count_raw = parsed->flag("count");
        if (count_raw.empty()) {
            fail(out) << "--count is required." << std::endl;
            return;
        }
        const auto change_count = ores::shell::app::from_token<std::uint32_t>(count_raw, "count");
        if (parsed->positionals.size() != change_count * 25 + 2) {
            fail(out) << "Expected " << (change_count * 25 + 2) << " arguments, got "
                      << parsed->positionals.size() << "." << std::endl;
            return;
        }
        for (std::uint32_t i = 0; i < change_count; ++i) {
            messaging::swaption_vol_surface_feed_change change;
            swaption_vol_surface_feed_read_token(
                change.write.id, parsed->positionals[next++], "id");
            swaption_vol_surface_feed_read_token(
                change.write.config_id, parsed->positionals[next++], "config_id");
            swaption_vol_surface_feed_read_token(
                change.write.currency_code, parsed->positionals[next++], "currency_code");
            swaption_vol_surface_feed_read_token(
                change.write.source_name, parsed->positionals[next++], "source_name");
            swaption_vol_surface_feed_read_token(
                change.write.ticks_per_hour, parsed->positionals[next++], "ticks_per_hour");
            swaption_vol_surface_feed_read_token(
                change.write.enabled, parsed->positionals[next++], "enabled");
            swaption_vol_surface_feed_read_token(
                change.write.auto_start, parsed->positionals[next++], "auto_start");
            swaption_vol_surface_feed_read_token(
                change.write.folder_id, parsed->positionals[next++], "folder_id");
            swaption_vol_surface_feed_read_token(
                change.write.asset_class_code, parsed->positionals[next++], "asset_class_code");
            swaption_vol_surface_feed_read_token(
                change.write.arrival_mode, parsed->positionals[next++], "arrival_mode");
            swaption_vol_surface_feed_read_token(
                change.write.branching_ratio, parsed->positionals[next++], "branching_ratio");
            swaption_vol_surface_feed_read_token(
                change.write.decay, parsed->positionals[next++], "decay");
            swaption_vol_surface_feed_read_token(
                change.write.sensitivity, parsed->positionals[next++], "sensitivity");
            swaption_vol_surface_feed_read_token(
                change.write.skew_reversion, parsed->positionals[next++], "skew_reversion");
            swaption_vol_surface_feed_read_token(
                change.write.skew_volatility, parsed->positionals[next++], "skew_volatility");
            swaption_vol_surface_feed_read_token(change.write.curvature_reversion,
                                                 parsed->positionals[next++],
                                                 "curvature_reversion");
            swaption_vol_surface_feed_read_token(change.write.curvature_volatility,
                                                 parsed->positionals[next++],
                                                 "curvature_volatility");
            swaption_vol_surface_feed_read_token(change.write.rate_skew_correlation,
                                                 parsed->positionals[next++],
                                                 "rate_skew_correlation");
            swaption_vol_surface_feed_read_token(change.write.segment_correlation,
                                                 parsed->positionals[next++],
                                                 "segment_correlation");
            swaption_vol_surface_feed_read_token(
                change.write.variance_reversion, parsed->positionals[next++], "variance_reversion");
            swaption_vol_surface_feed_read_token(change.write.variance_volatility,
                                                 parsed->positionals[next++],
                                                 "variance_volatility");
            swaption_vol_surface_feed_read_token(
                change.write.noise_scale, parsed->positionals[next++], "noise_scale");
            swaption_vol_surface_feed_read_token(
                change.write.expiries, parsed->positionals[next++], "expiries");
            swaption_vol_surface_feed_read_token(
                change.write.terms, parsed->positionals[next++], "terms");
            swaption_vol_surface_feed_read_token(
                change.write.curve_name, parsed->positionals[next++], "curve_name");
            change.precondition.kind = ores::utility::domain::precondition_kind::must_not_exist;
            req.changes.push_back(std::move(change));
        }
        req.intent.reason_code = parsed->positionals[next++];
        req.intent.commentary = parsed->positionals[next++];
    } catch (const std::exception& e) {
        fail(out) << e.what() << std::endl;
        return;
    }

    auto result = do_auth_request<messaging::put_many_swaption_vol_surface_feeds_response>(
        out, session, std::string(req.nats_subject), req);
    if (!result)
        return;

    out << ores::utility::codec::wire_traits<std::remove_cvref_t<decltype(*result)>>::write_json(
               *result)
        << std::endl;
}

void swaption_vol_surface_feed_commands::process_delete(std::ostream& out,
                                                        nats_client& session,
                                                        const std::vector<std::string>& args) {
    ORES_LOG_SEV(lg(), debug) << "Initiating delete request.";

    using request_type = messaging::delete_swaption_vol_surface_feed_request;
    if constexpr (request_type::requires_session) {
        if (!session.is_logged_in()) {
            fail(out) << "You must be logged in to run delete." << std::endl;
            return;
        }
    }

    const std::vector<flag_spec> specs{
        {.name = "version", .requires_value = true, .default_value = ""},
    };
    const auto parsed = parse_args(args, specs);
    if (!parsed) {
        fail(out) << parsed.error() << std::endl;
        return;
    }

    request_type req;
    [[maybe_unused]] std::size_t next = 0;
    try {

        if (parsed->positionals.size() != 1 + 2) {
            fail(out) << "Expected " << (1 + 2) << " arguments, got " << parsed->positionals.size()
                      << "." << std::endl;
            return;
        }
        swaption_vol_surface_feed_read_token(req.removal.key.id, parsed->positionals[next++], "id");
        req.intent.reason_code = parsed->positionals[next++];
        req.intent.commentary = parsed->positionals[next++];
        if (const auto& raw = parsed->flag("version"); !raw.empty()) {
            req.removal.precondition.kind =
                ores::utility::domain::precondition_kind::must_match_version;
            req.removal.precondition.version =
                ores::shell::app::from_token<std::uint32_t>(raw, "version");
        }
    } catch (const std::exception& e) {
        fail(out) << e.what() << std::endl;
        return;
    }

    auto result = do_auth_request<messaging::delete_swaption_vol_surface_feed_response>(
        out, session, std::string(req.nats_subject), req);
    if (!result)
        return;

    out << ores::utility::codec::wire_traits<std::remove_cvref_t<decltype(*result)>>::write_json(
               *result)
        << std::endl;
}

void swaption_vol_surface_feed_commands::process_delete_many(std::ostream& out,
                                                             nats_client& session,
                                                             const std::vector<std::string>& args) {
    ORES_LOG_SEV(lg(), debug) << "Initiating delete-many request.";

    using request_type = messaging::delete_many_swaption_vol_surface_feeds_request;
    if constexpr (request_type::requires_session) {
        if (!session.is_logged_in()) {
            fail(out) << "You must be logged in to run delete-many." << std::endl;
            return;
        }
    }

    const std::vector<flag_spec> specs{};
    const auto parsed = parse_args(args, specs);
    if (!parsed) {
        fail(out) << parsed.error() << std::endl;
        return;
    }

    request_type req;
    [[maybe_unused]] std::size_t next = 0;
    try {

        if (parsed->positionals.size() < 1 + 2 || (parsed->positionals.size() - 2) % 1 != 0) {
            fail(out) << "Expected a whole number of key groups and an intent, got "
                      << parsed->positionals.size() << "." << std::endl;
            return;
        }
        const std::size_t key_groups = (parsed->positionals.size() - 2) / 1;
        for (std::size_t i = 0; i < key_groups; ++i) {
            messaging::swaption_vol_surface_feed_key key;
            swaption_vol_surface_feed_read_token(key.id, parsed->positionals[i * 1 + 0], "id");
            req.removals.push_back(
                messaging::swaption_vol_surface_feed_removal{.key = std::move(key)});
        }
        req.intent.reason_code = parsed->positionals[parsed->positionals.size() - 2];
        req.intent.commentary = parsed->positionals[parsed->positionals.size() - 1];
    } catch (const std::exception& e) {
        fail(out) << e.what() << std::endl;
        return;
    }

    auto result = do_auth_request<messaging::delete_many_swaption_vol_surface_feeds_response>(
        out, session, std::string(req.nats_subject), req);
    if (!result)
        return;

    out << ores::utility::codec::wire_traits<std::remove_cvref_t<decltype(*result)>>::write_json(
               *result)
        << std::endl;
}

void swaption_vol_surface_feed_commands::process_versions(std::ostream& out,
                                                          nats_client& session,
                                                          const std::vector<std::string>& args) {
    ORES_LOG_SEV(lg(), debug) << "Initiating versions request.";

    using request_type = messaging::list_swaption_vol_surface_feed_versions_request;
    if constexpr (request_type::requires_session) {
        if (!session.is_logged_in()) {
            fail(out) << "You must be logged in to run versions." << std::endl;
            return;
        }
    }

    const std::vector<flag_spec> specs{
        {.name = "offset", .requires_value = true, .default_value = ""},
        {.name = "limit", .requires_value = true, .default_value = ""},
        {.name = "order", .requires_value = true, .default_value = ""},
        {.name = "desc", .requires_value = false, .default_value = "false"},
    };
    const auto parsed = parse_args(args, specs);
    if (!parsed) {
        fail(out) << parsed.error() << std::endl;
        return;
    }

    request_type req;
    [[maybe_unused]] std::size_t next = 0;
    try {

        if (parsed->positionals.size() != 1) {
            fail(out) << "Expected 1 arguments, got " << parsed->positionals.size() << "."
                      << std::endl;
            return;
        }
        swaption_vol_surface_feed_read_token(req.key.id, parsed->positionals[next++], "id");
        swaption_vol_surface_feed_apply_page(req, *parsed);
    } catch (const std::exception& e) {
        fail(out) << e.what() << std::endl;
        return;
    }

    auto result = do_auth_request<messaging::list_swaption_vol_surface_feed_versions_response>(
        out, session, std::string(req.nats_subject), req);
    if (!result)
        return;

    out << ores::utility::codec::wire_traits<std::remove_cvref_t<decltype(*result)>>::write_json(
               *result)
        << std::endl;
}

void swaption_vol_surface_feed_commands::process_version(std::ostream& out,
                                                         nats_client& session,
                                                         const std::vector<std::string>& args) {
    ORES_LOG_SEV(lg(), debug) << "Initiating version request.";

    using request_type = messaging::get_swaption_vol_surface_feed_version_request;
    if constexpr (request_type::requires_session) {
        if (!session.is_logged_in()) {
            fail(out) << "You must be logged in to run version." << std::endl;
            return;
        }
    }

    const std::vector<flag_spec> specs{
        {.name = "version", .requires_value = true, .default_value = ""},
    };
    const auto parsed = parse_args(args, specs);
    if (!parsed) {
        fail(out) << parsed.error() << std::endl;
        return;
    }

    request_type req;
    [[maybe_unused]] std::size_t next = 0;
    try {

        if (parsed->positionals.size() != 1) {
            fail(out) << "Expected 1 arguments, got " << parsed->positionals.size() << "."
                      << std::endl;
            return;
        }
        swaption_vol_surface_feed_read_token(
            req.key.swaption_vol_surface_feed.id, parsed->positionals[next++], "id");
        req.key.version =
            ores::shell::app::from_token<std::uint32_t>(parsed->flag("version"), "version");
    } catch (const std::exception& e) {
        fail(out) << e.what() << std::endl;
        return;
    }

    auto result = do_auth_request<messaging::get_swaption_vol_surface_feed_version_response>(
        out, session, std::string(req.nats_subject), req);
    if (!result)
        return;

    out << ores::utility::codec::wire_traits<std::remove_cvref_t<decltype(*result)>>::write_json(
               *result)
        << std::endl;
}

}
