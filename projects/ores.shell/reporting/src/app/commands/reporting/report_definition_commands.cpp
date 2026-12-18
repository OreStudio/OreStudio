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
#include "ores.shell/app/commands/reporting/report_definition_commands.hpp"
#include "ores.platform/time/datetime.hpp"
#include "ores.reporting.api/messaging/report_definition_protocol.hpp"
#include "ores.shell/app/command_args.hpp"
#include "ores.shell/app/command_feedback.hpp"
#include "ores.shell/app/command_token.hpp"
#include "ores.shell/app/request_helpers.hpp"
#include "ores.shell/app/shell_root_menu.hpp"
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
namespace messaging = ores::reporting::messaging;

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
void report_definition_read_token(T& target, const std::string& raw, const std::string& name) {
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
void report_definition_apply_page(Request& req, const parsed_args& parsed) {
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

void report_definition_commands::register_commands(cli::Menu& root_menu, nats_client& session) {
    auto menu = std::make_unique<cli::Menu>("report_definitions");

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
        "get <name>");

    menu->Insert(
        "get-many",
        [&session](std::ostream& out, std::vector<std::string> args) {
            process_get_many(std::ref(out), std::ref(session), std::move(args));
        },
        "get-many <name>");

    menu->Insert(
        "add",
        [&session](std::ostream& out, std::vector<std::string> args) {
            process_add(std::ref(out), std::ref(session), std::move(args));
        },
        "add <name> <party_id> <description> <report_type> <fsm_state_id> <schedule_expression> "
        "<concurrency_policy> <scheduler_job_id> <run_grant_id> <pre_processing> "
        "<prepared_input_key> <post_processing> <skipped_families> <sensitivity_targets> "
        "<is_official> <regulatory_book_type> <cut_kind_code> <cut_id> <app_version_id> <device> "
        "<app_id> <reason> <commentary>");

    menu->Insert(
        "set",
        [&session](std::ostream& out, std::vector<std::string> args) {
            process_set(std::ref(out), std::ref(session), std::move(args));
        },
        "set <id> <name> <party_id> <description> <report_type> <fsm_state_id> "
        "<schedule_expression> <concurrency_policy> <scheduler_job_id> <run_grant_id> "
        "<pre_processing> <prepared_input_key> <post_processing> <skipped_families> "
        "<sensitivity_targets> <is_official> <regulatory_book_type> <cut_kind_code> <cut_id> "
        "<app_version_id> <device> <app_id> <reason> <commentary> [--version <n>]");

    menu->Insert(
        "put-many",
        [&session](std::ostream& out, std::vector<std::string> args) {
            process_put_many(std::ref(out), std::ref(session), std::move(args));
        },
        "put-many --count <n> <id> <name> <party_id> <description> <report_type> <fsm_state_id> "
        "<schedule_expression> <concurrency_policy> <scheduler_job_id> <run_grant_id> "
        "<pre_processing> <prepared_input_key> <post_processing> <skipped_families> "
        "<sensitivity_targets> <is_official> <regulatory_book_type> <cut_kind_code> <cut_id> "
        "<app_version_id> <device> <app_id> <reason> <commentary>");

    menu->Insert(
        "delete",
        [&session](std::ostream& out, std::vector<std::string> args) {
            process_delete(std::ref(out), std::ref(session), std::move(args));
        },
        "delete <name> <reason> <commentary> [--version <n>]");

    menu->Insert(
        "delete-many",
        [&session](std::ostream& out, std::vector<std::string> args) {
            process_delete_many(std::ref(out), std::ref(session), std::move(args));
        },
        "delete-many <name> <reason> <commentary>");

    menu->Insert(
        "versions",
        [&session](std::ostream& out, std::vector<std::string> args) {
            process_versions(std::ref(out), std::ref(session), std::move(args));
        },
        "versions <name> [--offset <n>] [--limit <n>] [--order <field>] [--desc]");

    menu->Insert(
        "version",
        [&session](std::ostream& out, std::vector<std::string> args) {
            process_version(std::ref(out), std::ref(session), std::move(args));
        },
        "version <name> --version <n>");

    ores::shell::app::insert_menu(root_menu, std::move(menu));
}

void report_definition_commands::process_list(std::ostream& out,
                                              nats_client& session,
                                              const std::vector<std::string>& args) {
    ORES_LOG_SEV(lg(), debug) << "Initiating list request.";

    using request_type = messaging::list_report_definitions_request;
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

        report_definition_apply_page(req, *parsed);
        if (!parsed->positionals.empty()) {
            fail(out) << "Expected no arguments, got " << parsed->positionals.size() << "."
                      << std::endl;
            return;
        }
    } catch (const std::exception& e) {
        fail(out) << e.what() << std::endl;
        return;
    }

    auto result = do_auth_request<messaging::list_report_definitions_response>(
        out, session, std::string(req.nats_subject), req);
    if (!result)
        return;

    out << ores::utility::codec::wire_traits<std::remove_cvref_t<decltype(*result)>>::write_json(
               *result)
        << std::endl;
}

void report_definition_commands::process_get(std::ostream& out,
                                             nats_client& session,
                                             const std::vector<std::string>& args) {
    ORES_LOG_SEV(lg(), debug) << "Initiating get request.";

    using request_type = messaging::get_report_definition_request;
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
        report_definition_read_token(req.key.name, parsed->positionals[next++], "name");
    } catch (const std::exception& e) {
        fail(out) << e.what() << std::endl;
        return;
    }

    auto result = do_auth_request<messaging::get_report_definition_response>(
        out, session, std::string(req.nats_subject), req);
    if (!result)
        return;

    out << ores::utility::codec::wire_traits<std::remove_cvref_t<decltype(*result)>>::write_json(
               *result)
        << std::endl;
}

void report_definition_commands::process_get_many(std::ostream& out,
                                                  nats_client& session,
                                                  const std::vector<std::string>& args) {
    ORES_LOG_SEV(lg(), debug) << "Initiating get-many request.";

    using request_type = messaging::get_many_report_definitions_request;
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
            messaging::report_definition_key key;
            report_definition_read_token(key.name, parsed->positionals[i + 0], "name");
            req.keys.push_back(std::move(key));
        }
    } catch (const std::exception& e) {
        fail(out) << e.what() << std::endl;
        return;
    }

    auto result = do_auth_request<messaging::get_many_report_definitions_response>(
        out, session, std::string(req.nats_subject), req);
    if (!result)
        return;

    out << ores::utility::codec::wire_traits<std::remove_cvref_t<decltype(*result)>>::write_json(
               *result)
        << std::endl;
}

void report_definition_commands::process_add(std::ostream& out,
                                             nats_client& session,
                                             const std::vector<std::string>& args) {
    ORES_LOG_SEV(lg(), debug) << "Initiating add request.";

    using request_type = messaging::put_report_definition_request;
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

        if (parsed->positionals.size() != 21 + 2) {
            fail(out) << "Expected " << (21 + 2) << " arguments, got " << parsed->positionals.size()
                      << "." << std::endl;
            return;
        }
        req.change.write.id = boost::uuids::random_generator()();
        report_definition_read_token(req.change.write.name, parsed->positionals[next++], "name");
        report_definition_read_token(
            req.change.write.party_id, parsed->positionals[next++], "party_id");
        report_definition_read_token(
            req.change.write.description, parsed->positionals[next++], "description");
        report_definition_read_token(
            req.change.write.report_type, parsed->positionals[next++], "report_type");
        report_definition_read_token(
            req.change.write.fsm_state_id, parsed->positionals[next++], "fsm_state_id");
        report_definition_read_token(req.change.write.schedule_expression,
                                     parsed->positionals[next++],
                                     "schedule_expression");
        report_definition_read_token(
            req.change.write.concurrency_policy, parsed->positionals[next++], "concurrency_policy");
        report_definition_read_token(
            req.change.write.scheduler_job_id, parsed->positionals[next++], "scheduler_job_id");
        report_definition_read_token(
            req.change.write.run_grant_id, parsed->positionals[next++], "run_grant_id");
        report_definition_read_token(
            req.change.write.pre_processing, parsed->positionals[next++], "pre_processing");
        report_definition_read_token(
            req.change.write.prepared_input_key, parsed->positionals[next++], "prepared_input_key");
        report_definition_read_token(
            req.change.write.post_processing, parsed->positionals[next++], "post_processing");
        report_definition_read_token(
            req.change.write.skipped_families, parsed->positionals[next++], "skipped_families");
        report_definition_read_token(req.change.write.sensitivity_targets,
                                     parsed->positionals[next++],
                                     "sensitivity_targets");
        report_definition_read_token(
            req.change.write.is_official, parsed->positionals[next++], "is_official");
        report_definition_read_token(req.change.write.regulatory_book_type,
                                     parsed->positionals[next++],
                                     "regulatory_book_type");
        report_definition_read_token(
            req.change.write.cut_kind_code, parsed->positionals[next++], "cut_kind_code");
        report_definition_read_token(
            req.change.write.cut_id, parsed->positionals[next++], "cut_id");
        report_definition_read_token(
            req.change.write.app_version_id, parsed->positionals[next++], "app_version_id");
        report_definition_read_token(
            req.change.write.device, parsed->positionals[next++], "device");
        report_definition_read_token(
            req.change.write.app_id, parsed->positionals[next++], "app_id");
        req.intent.reason_code = parsed->positionals[next++];
        req.intent.commentary = parsed->positionals[next++];
        req.change.precondition.kind = ores::utility::domain::precondition_kind::must_not_exist;
    } catch (const std::exception& e) {
        fail(out) << e.what() << std::endl;
        return;
    }

    auto result = do_auth_request<messaging::put_report_definition_response>(
        out, session, std::string(req.nats_subject), req);
    if (!result)
        return;

    out << ores::utility::codec::wire_traits<std::remove_cvref_t<decltype(*result)>>::write_json(
               *result)
        << std::endl;
}

void report_definition_commands::process_set(std::ostream& out,
                                             nats_client& session,
                                             const std::vector<std::string>& args) {
    ORES_LOG_SEV(lg(), debug) << "Initiating set request.";

    using request_type = messaging::put_report_definition_request;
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

        if (parsed->positionals.size() != 22 + 2) {
            fail(out) << "Expected " << (22 + 2) << " arguments, got " << parsed->positionals.size()
                      << "." << std::endl;
            return;
        }
        report_definition_read_token(req.change.write.id, parsed->positionals[next++], "id");
        report_definition_read_token(req.change.write.name, parsed->positionals[next++], "name");
        report_definition_read_token(
            req.change.write.party_id, parsed->positionals[next++], "party_id");
        report_definition_read_token(
            req.change.write.description, parsed->positionals[next++], "description");
        report_definition_read_token(
            req.change.write.report_type, parsed->positionals[next++], "report_type");
        report_definition_read_token(
            req.change.write.fsm_state_id, parsed->positionals[next++], "fsm_state_id");
        report_definition_read_token(req.change.write.schedule_expression,
                                     parsed->positionals[next++],
                                     "schedule_expression");
        report_definition_read_token(
            req.change.write.concurrency_policy, parsed->positionals[next++], "concurrency_policy");
        report_definition_read_token(
            req.change.write.scheduler_job_id, parsed->positionals[next++], "scheduler_job_id");
        report_definition_read_token(
            req.change.write.run_grant_id, parsed->positionals[next++], "run_grant_id");
        report_definition_read_token(
            req.change.write.pre_processing, parsed->positionals[next++], "pre_processing");
        report_definition_read_token(
            req.change.write.prepared_input_key, parsed->positionals[next++], "prepared_input_key");
        report_definition_read_token(
            req.change.write.post_processing, parsed->positionals[next++], "post_processing");
        report_definition_read_token(
            req.change.write.skipped_families, parsed->positionals[next++], "skipped_families");
        report_definition_read_token(req.change.write.sensitivity_targets,
                                     parsed->positionals[next++],
                                     "sensitivity_targets");
        report_definition_read_token(
            req.change.write.is_official, parsed->positionals[next++], "is_official");
        report_definition_read_token(req.change.write.regulatory_book_type,
                                     parsed->positionals[next++],
                                     "regulatory_book_type");
        report_definition_read_token(
            req.change.write.cut_kind_code, parsed->positionals[next++], "cut_kind_code");
        report_definition_read_token(
            req.change.write.cut_id, parsed->positionals[next++], "cut_id");
        report_definition_read_token(
            req.change.write.app_version_id, parsed->positionals[next++], "app_version_id");
        report_definition_read_token(
            req.change.write.device, parsed->positionals[next++], "device");
        report_definition_read_token(
            req.change.write.app_id, parsed->positionals[next++], "app_id");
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

    auto result = do_auth_request<messaging::put_report_definition_response>(
        out, session, std::string(req.nats_subject), req);
    if (!result)
        return;

    out << ores::utility::codec::wire_traits<std::remove_cvref_t<decltype(*result)>>::write_json(
               *result)
        << std::endl;
}

void report_definition_commands::process_put_many(std::ostream& out,
                                                  nats_client& session,
                                                  const std::vector<std::string>& args) {
    ORES_LOG_SEV(lg(), debug) << "Initiating put-many request.";

    using request_type = messaging::put_many_report_definitions_request;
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
        if (parsed->positionals.size() != change_count * 22 + 2) {
            fail(out) << "Expected " << (change_count * 22 + 2) << " arguments, got "
                      << parsed->positionals.size() << "." << std::endl;
            return;
        }
        for (std::uint32_t i = 0; i < change_count; ++i) {
            messaging::report_definition_change change;
            report_definition_read_token(change.write.id, parsed->positionals[next++], "id");
            report_definition_read_token(change.write.name, parsed->positionals[next++], "name");
            report_definition_read_token(
                change.write.party_id, parsed->positionals[next++], "party_id");
            report_definition_read_token(
                change.write.description, parsed->positionals[next++], "description");
            report_definition_read_token(
                change.write.report_type, parsed->positionals[next++], "report_type");
            report_definition_read_token(
                change.write.fsm_state_id, parsed->positionals[next++], "fsm_state_id");
            report_definition_read_token(change.write.schedule_expression,
                                         parsed->positionals[next++],
                                         "schedule_expression");
            report_definition_read_token(
                change.write.concurrency_policy, parsed->positionals[next++], "concurrency_policy");
            report_definition_read_token(
                change.write.scheduler_job_id, parsed->positionals[next++], "scheduler_job_id");
            report_definition_read_token(
                change.write.run_grant_id, parsed->positionals[next++], "run_grant_id");
            report_definition_read_token(
                change.write.pre_processing, parsed->positionals[next++], "pre_processing");
            report_definition_read_token(
                change.write.prepared_input_key, parsed->positionals[next++], "prepared_input_key");
            report_definition_read_token(
                change.write.post_processing, parsed->positionals[next++], "post_processing");
            report_definition_read_token(
                change.write.skipped_families, parsed->positionals[next++], "skipped_families");
            report_definition_read_token(change.write.sensitivity_targets,
                                         parsed->positionals[next++],
                                         "sensitivity_targets");
            report_definition_read_token(
                change.write.is_official, parsed->positionals[next++], "is_official");
            report_definition_read_token(change.write.regulatory_book_type,
                                         parsed->positionals[next++],
                                         "regulatory_book_type");
            report_definition_read_token(
                change.write.cut_kind_code, parsed->positionals[next++], "cut_kind_code");
            report_definition_read_token(
                change.write.cut_id, parsed->positionals[next++], "cut_id");
            report_definition_read_token(
                change.write.app_version_id, parsed->positionals[next++], "app_version_id");
            report_definition_read_token(
                change.write.device, parsed->positionals[next++], "device");
            report_definition_read_token(
                change.write.app_id, parsed->positionals[next++], "app_id");
            change.precondition.kind = ores::utility::domain::precondition_kind::must_not_exist;
            req.changes.push_back(std::move(change));
        }
        req.intent.reason_code = parsed->positionals[next++];
        req.intent.commentary = parsed->positionals[next++];
    } catch (const std::exception& e) {
        fail(out) << e.what() << std::endl;
        return;
    }

    auto result = do_auth_request<messaging::put_many_report_definitions_response>(
        out, session, std::string(req.nats_subject), req);
    if (!result)
        return;

    out << ores::utility::codec::wire_traits<std::remove_cvref_t<decltype(*result)>>::write_json(
               *result)
        << std::endl;
}

void report_definition_commands::process_delete(std::ostream& out,
                                                nats_client& session,
                                                const std::vector<std::string>& args) {
    ORES_LOG_SEV(lg(), debug) << "Initiating delete request.";

    using request_type = messaging::delete_report_definition_request;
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
        report_definition_read_token(req.removal.key.name, parsed->positionals[next++], "name");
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

    auto result = do_auth_request<messaging::delete_report_definition_response>(
        out, session, std::string(req.nats_subject), req);
    if (!result)
        return;

    out << ores::utility::codec::wire_traits<std::remove_cvref_t<decltype(*result)>>::write_json(
               *result)
        << std::endl;
}

void report_definition_commands::process_delete_many(std::ostream& out,
                                                     nats_client& session,
                                                     const std::vector<std::string>& args) {
    ORES_LOG_SEV(lg(), debug) << "Initiating delete-many request.";

    using request_type = messaging::delete_many_report_definitions_request;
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
            messaging::report_definition_key key;
            report_definition_read_token(key.name, parsed->positionals[i * 1 + 0], "name");
            req.removals.push_back(messaging::report_definition_removal{.key = std::move(key)});
        }
        req.intent.reason_code = parsed->positionals[parsed->positionals.size() - 2];
        req.intent.commentary = parsed->positionals[parsed->positionals.size() - 1];
    } catch (const std::exception& e) {
        fail(out) << e.what() << std::endl;
        return;
    }

    auto result = do_auth_request<messaging::delete_many_report_definitions_response>(
        out, session, std::string(req.nats_subject), req);
    if (!result)
        return;

    out << ores::utility::codec::wire_traits<std::remove_cvref_t<decltype(*result)>>::write_json(
               *result)
        << std::endl;
}

void report_definition_commands::process_versions(std::ostream& out,
                                                  nats_client& session,
                                                  const std::vector<std::string>& args) {
    ORES_LOG_SEV(lg(), debug) << "Initiating versions request.";

    using request_type = messaging::list_report_definition_versions_request;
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
        report_definition_read_token(req.key.name, parsed->positionals[next++], "name");
        report_definition_apply_page(req, *parsed);
    } catch (const std::exception& e) {
        fail(out) << e.what() << std::endl;
        return;
    }

    auto result = do_auth_request<messaging::list_report_definition_versions_response>(
        out, session, std::string(req.nats_subject), req);
    if (!result)
        return;

    out << ores::utility::codec::wire_traits<std::remove_cvref_t<decltype(*result)>>::write_json(
               *result)
        << std::endl;
}

void report_definition_commands::process_version(std::ostream& out,
                                                 nats_client& session,
                                                 const std::vector<std::string>& args) {
    ORES_LOG_SEV(lg(), debug) << "Initiating version request.";

    using request_type = messaging::get_report_definition_version_request;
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
        report_definition_read_token(
            req.key.report_definition.name, parsed->positionals[next++], "name");
        req.key.version =
            ores::shell::app::from_token<std::uint32_t>(parsed->flag("version"), "version");
    } catch (const std::exception& e) {
        fail(out) << e.what() << std::endl;
        return;
    }

    auto result = do_auth_request<messaging::get_report_definition_version_response>(
        out, session, std::string(req.nats_subject), req);
    if (!result)
        return;

    out << ores::utility::codec::wire_traits<std::remove_cvref_t<decltype(*result)>>::write_json(
               *result)
        << std::endl;
}

}
