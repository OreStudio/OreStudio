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
 * Template: cpp_shell_operation_tests.cpp.mustache
 * To modify, update the template and regenerate.
 */
#include "ores.logging/logger.hpp"
#include "ores.nats/service/nats_client.hpp"
#include "ores.shell/app/command_feedback.hpp"
#include "ores.shell/app/commands/marketdata/fx_vol_surface_operation_operations_commands.hpp"
#include "test_suite.hpp"
#include <algorithm>
#include <catch2/catch_test_macros.hpp>
#include <cli/cli.h>
#include <sstream>
#include <string>
#include <string_view>
#include <vector>

using ores::nats::service::nats_client;
using ores::shell::app::command_feedback;
using ores::shell::app::commands::fx_vol_surface_operation_operations_commands;
using namespace ores::logging;

namespace {

// One token per positional argument the command takes, in declaration order,
// spelled for the type the command parses it with.

}

TEST_CASE("fx_vol_surface_operation_operations_registers_every_declared_command", "[commands]") {
    auto lg(make_logger(test_suite));

    cli::Menu root_menu("root");
    nats_client session;

    fx_vol_surface_operation_operations_commands::register_commands(root_menu, session);

    // The menu's completion list is the only public view of its children, so a
    // command that is missing from it was never registered.
    const auto completions = root_menu.GetCompletions("fx_vol_surface_operation ");
    for (const auto& verb : {
             std::string{"calibrate-fx-vol-surface"},
             std::string{"publish-fx-vol-surface"},
             std::string{"get-fx-vol-surface-publish-subject"},
             std::string{"get-published-fx-vol-surface"},
             std::string{"list-published-fx-vol-surfaces"},
         })
        CHECK(std::find(completions.begin(), completions.end(), verb) != completions.end());

    ORES_LOG_SEV(lg, debug) << "Registered 5 command(s).";
}

TEST_CASE("fx_vol_surface_operation_operations_process_calibrate_fx_vol_surface_requires_a_session",
          "[commands]") {
    auto lg(make_logger(test_suite));

    nats_client session;
    std::ostringstream out;

    command_feedback::reset();
    fx_vol_surface_operation_operations_commands::process_calibrate_fx_vol_surface(
        out,
        session,
        std::vector<std::string>{
            "sample",
            "2026-01-01T00:00:00Z",
        });

    ORES_LOG_SEV(lg, debug) << "Output for a signed-out session: " << out.str();
    CHECK(out.str().find("You must be logged in") != std::string::npos);
    CHECK(command_feedback::failed());
}

TEST_CASE("fx_vol_surface_operation_operations_process_calibrate_fx_vol_surface_reports_the_"
          "expected_count",
          "[commands]") {
    auto lg(make_logger(test_suite));

    nats_client session;
    nats_client::login_info info;
    info.username = "tester";
    info.jwt = "token";
    session.set_auth(std::move(info));
    std::ostringstream out;

    command_feedback::reset();
    fx_vol_surface_operation_operations_commands::process_calibrate_fx_vol_surface(
        out, session, {});

    ORES_LOG_SEV(lg, debug) << "Output for an empty argument list: " << out.str();
    CHECK(out.str().find("Expected 2 arguments, got 0.") != std::string::npos);
    CHECK(command_feedback::failed());
}

TEST_CASE(
    "fx_vol_surface_operation_operations_process_calibrate_fx_vol_surface_reaches_the_transport",
    "[commands]") {
    auto lg(make_logger(test_suite));

    nats_client session;
    nats_client::login_info info;
    info.username = "tester";
    info.jwt = "token";
    session.set_auth(std::move(info));
    std::ostringstream out;

    command_feedback::reset();
    fx_vol_surface_operation_operations_commands::process_calibrate_fx_vol_surface(
        out,
        session,
        std::vector<std::string>{
            "sample",
            "2026-01-01T00:00:00Z",
        });

    ORES_LOG_SEV(lg, debug) << "Output for a valid token vector: " << out.str();
    // Whether the command carries a token or not, everything ahead of the
    // transport is satisfied, which is what the absence of a connection proves.
    CHECK(out.str().find("Not connected to NATS") != std::string::npos);
    CHECK(command_feedback::failed());
}

TEST_CASE("fx_vol_surface_operation_operations_process_publish_fx_vol_surface_requires_a_session",
          "[commands]") {
    auto lg(make_logger(test_suite));

    nats_client session;
    std::ostringstream out;

    command_feedback::reset();
    fx_vol_surface_operation_operations_commands::process_publish_fx_vol_surface(
        out,
        session,
        std::vector<std::string>{
            "sample",
            "2026-01-01T00:00:00Z",
        });

    ORES_LOG_SEV(lg, debug) << "Output for a signed-out session: " << out.str();
    CHECK(out.str().find("You must be logged in") != std::string::npos);
    CHECK(command_feedback::failed());
}

TEST_CASE(
    "fx_vol_surface_operation_operations_process_publish_fx_vol_surface_reports_the_expected_count",
    "[commands]") {
    auto lg(make_logger(test_suite));

    nats_client session;
    nats_client::login_info info;
    info.username = "tester";
    info.jwt = "token";
    session.set_auth(std::move(info));
    std::ostringstream out;

    command_feedback::reset();
    fx_vol_surface_operation_operations_commands::process_publish_fx_vol_surface(out, session, {});

    ORES_LOG_SEV(lg, debug) << "Output for an empty argument list: " << out.str();
    CHECK(out.str().find("Expected 2 arguments, got 0.") != std::string::npos);
    CHECK(command_feedback::failed());
}

TEST_CASE(
    "fx_vol_surface_operation_operations_process_publish_fx_vol_surface_reaches_the_transport",
    "[commands]") {
    auto lg(make_logger(test_suite));

    nats_client session;
    nats_client::login_info info;
    info.username = "tester";
    info.jwt = "token";
    session.set_auth(std::move(info));
    std::ostringstream out;

    command_feedback::reset();
    fx_vol_surface_operation_operations_commands::process_publish_fx_vol_surface(
        out,
        session,
        std::vector<std::string>{
            "sample",
            "2026-01-01T00:00:00Z",
        });

    ORES_LOG_SEV(lg, debug) << "Output for a valid token vector: " << out.str();
    // Whether the command carries a token or not, everything ahead of the
    // transport is satisfied, which is what the absence of a connection proves.
    CHECK(out.str().find("Not connected to NATS") != std::string::npos);
    CHECK(command_feedback::failed());
}

TEST_CASE("fx_vol_surface_operation_operations_process_get_fx_vol_surface_publish_subject_requires_"
          "a_session",
          "[commands]") {
    auto lg(make_logger(test_suite));

    nats_client session;
    std::ostringstream out;

    command_feedback::reset();
    fx_vol_surface_operation_operations_commands::process_get_fx_vol_surface_publish_subject(
        out,
        session,
        std::vector<std::string>{
            "sample",
        });

    ORES_LOG_SEV(lg, debug) << "Output for a signed-out session: " << out.str();
    CHECK(out.str().find("You must be logged in") != std::string::npos);
    CHECK(command_feedback::failed());
}

TEST_CASE("fx_vol_surface_operation_operations_process_get_fx_vol_surface_publish_subject_reports_"
          "the_expected_count",
          "[commands]") {
    auto lg(make_logger(test_suite));

    nats_client session;
    nats_client::login_info info;
    info.username = "tester";
    info.jwt = "token";
    session.set_auth(std::move(info));
    std::ostringstream out;

    command_feedback::reset();
    fx_vol_surface_operation_operations_commands::process_get_fx_vol_surface_publish_subject(
        out, session, {});

    ORES_LOG_SEV(lg, debug) << "Output for an empty argument list: " << out.str();
    CHECK(out.str().find("Expected 1 arguments, got 0.") != std::string::npos);
    CHECK(command_feedback::failed());
}

TEST_CASE("fx_vol_surface_operation_operations_process_get_fx_vol_surface_publish_subject_reaches_"
          "the_transport",
          "[commands]") {
    auto lg(make_logger(test_suite));

    nats_client session;
    nats_client::login_info info;
    info.username = "tester";
    info.jwt = "token";
    session.set_auth(std::move(info));
    std::ostringstream out;

    command_feedback::reset();
    fx_vol_surface_operation_operations_commands::process_get_fx_vol_surface_publish_subject(
        out,
        session,
        std::vector<std::string>{
            "sample",
        });

    ORES_LOG_SEV(lg, debug) << "Output for a valid token vector: " << out.str();
    // Whether the command carries a token or not, everything ahead of the
    // transport is satisfied, which is what the absence of a connection proves.
    CHECK(out.str().find("Not connected to NATS") != std::string::npos);
    CHECK(command_feedback::failed());
}

TEST_CASE(
    "fx_vol_surface_operation_operations_process_get_published_fx_vol_surface_requires_a_session",
    "[commands]") {
    auto lg(make_logger(test_suite));

    nats_client session;
    std::ostringstream out;

    command_feedback::reset();
    fx_vol_surface_operation_operations_commands::process_get_published_fx_vol_surface(
        out,
        session,
        std::vector<std::string>{
            "sample",
            "2026-01-01T00:00:00Z",
        });

    ORES_LOG_SEV(lg, debug) << "Output for a signed-out session: " << out.str();
    CHECK(out.str().find("You must be logged in") != std::string::npos);
    CHECK(command_feedback::failed());
}

TEST_CASE("fx_vol_surface_operation_operations_process_get_published_fx_vol_surface_reports_the_"
          "expected_count",
          "[commands]") {
    auto lg(make_logger(test_suite));

    nats_client session;
    nats_client::login_info info;
    info.username = "tester";
    info.jwt = "token";
    session.set_auth(std::move(info));
    std::ostringstream out;

    command_feedback::reset();
    fx_vol_surface_operation_operations_commands::process_get_published_fx_vol_surface(
        out, session, {});

    ORES_LOG_SEV(lg, debug) << "Output for an empty argument list: " << out.str();
    CHECK(out.str().find("Expected 2 arguments, got 0.") != std::string::npos);
    CHECK(command_feedback::failed());
}

TEST_CASE("fx_vol_surface_operation_operations_process_get_published_fx_vol_surface_reaches_the_"
          "transport",
          "[commands]") {
    auto lg(make_logger(test_suite));

    nats_client session;
    nats_client::login_info info;
    info.username = "tester";
    info.jwt = "token";
    session.set_auth(std::move(info));
    std::ostringstream out;

    command_feedback::reset();
    fx_vol_surface_operation_operations_commands::process_get_published_fx_vol_surface(
        out,
        session,
        std::vector<std::string>{
            "sample",
            "2026-01-01T00:00:00Z",
        });

    ORES_LOG_SEV(lg, debug) << "Output for a valid token vector: " << out.str();
    // Whether the command carries a token or not, everything ahead of the
    // transport is satisfied, which is what the absence of a connection proves.
    CHECK(out.str().find("Not connected to NATS") != std::string::npos);
    CHECK(command_feedback::failed());
}

TEST_CASE(
    "fx_vol_surface_operation_operations_process_list_published_fx_vol_surfaces_requires_a_session",
    "[commands]") {
    auto lg(make_logger(test_suite));

    nats_client session;
    std::ostringstream out;

    command_feedback::reset();
    fx_vol_surface_operation_operations_commands::process_list_published_fx_vol_surfaces(
        out,
        session,
        std::vector<std::string>{
            "sample",
        });

    ORES_LOG_SEV(lg, debug) << "Output for a signed-out session: " << out.str();
    CHECK(out.str().find("You must be logged in") != std::string::npos);
    CHECK(command_feedback::failed());
}

TEST_CASE("fx_vol_surface_operation_operations_process_list_published_fx_vol_surfaces_reports_the_"
          "expected_count",
          "[commands]") {
    auto lg(make_logger(test_suite));

    nats_client session;
    nats_client::login_info info;
    info.username = "tester";
    info.jwt = "token";
    session.set_auth(std::move(info));
    std::ostringstream out;

    command_feedback::reset();
    fx_vol_surface_operation_operations_commands::process_list_published_fx_vol_surfaces(
        out, session, {});

    ORES_LOG_SEV(lg, debug) << "Output for an empty argument list: " << out.str();
    CHECK(out.str().find("Expected 1 arguments, got 0.") != std::string::npos);
    CHECK(command_feedback::failed());
}

TEST_CASE("fx_vol_surface_operation_operations_process_list_published_fx_vol_surfaces_reaches_the_"
          "transport",
          "[commands]") {
    auto lg(make_logger(test_suite));

    nats_client session;
    nats_client::login_info info;
    info.username = "tester";
    info.jwt = "token";
    session.set_auth(std::move(info));
    std::ostringstream out;

    command_feedback::reset();
    fx_vol_surface_operation_operations_commands::process_list_published_fx_vol_surfaces(
        out,
        session,
        std::vector<std::string>{
            "sample",
        });

    ORES_LOG_SEV(lg, debug) << "Output for a valid token vector: " << out.str();
    // Whether the command carries a token or not, everything ahead of the
    // transport is satisfied, which is what the absence of a connection proves.
    CHECK(out.str().find("Not connected to NATS") != std::string::npos);
    CHECK(command_feedback::failed());
}
