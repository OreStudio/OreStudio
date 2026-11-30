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
#include "ores.shell/app/commands/reporting/report_operations_operations_commands.hpp"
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
using ores::shell::app::commands::report_operations_operations_commands;
using namespace ores::logging;

namespace {

// One token per positional argument the command takes, in declaration order,
// spelled for the type the command parses it with.

}

TEST_CASE("report_operations_operations_registers_every_declared_command", "[commands]") {
    auto lg(make_logger(test_suite));

    cli::Menu root_menu("root");
    nats_client session;

    report_operations_operations_commands::register_commands(root_menu, session);

    // The menu's completion list is the only public view of its children, so a
    // command that is missing from it was never registered.
    const auto completions = root_menu.GetCompletions("report_operations ");
    for (const auto& verb : {
             std::string{"trigger-report-instance"},
             std::string{"get-run-health"},
             std::string{"record-run-pricing"},
             std::string{"schedule-report-definitions"},
             std::string{"unschedule-report-definitions"},
             std::string{"resolve-market-readiness"},
             std::string{"gather-trades"},
             std::string{"gather-market-data"},
             std::string{"assemble-bundle"},
             std::string{"prepare-ore-package"},
             std::string{"submit-compute"},
             std::string{"collect-compute-results"},
             std::string{"post-process-results"},
             std::string{"finalise-report"},
             std::string{"fail-report"},
             std::string{"resolve-prepared-input"},
             std::string{"ignore-compute-results"},
             std::string{"get-next-fire"},
             std::string{"resolve-cut"},
             std::string{"list-cut-rows"},
             std::string{"get-cut-record"},
             std::string{"take-cut"},
             std::string{"list-cut-authorisation-subjects"},
             std::string{"get-market-readiness"},
         })
        CHECK(std::find(completions.begin(), completions.end(), verb) != completions.end());

    ORES_LOG_SEV(lg, debug) << "Registered 24 command(s).";
}

TEST_CASE("report_operations_operations_process_trigger_report_instance_requires_a_session",
          "[commands]") {
    auto lg(make_logger(test_suite));

    nats_client session;
    std::ostringstream out;

    command_feedback::reset();
    report_operations_operations_commands::process_trigger_report_instance(
        out,
        session,
        std::vector<std::string>{
            "00000000-0000-0000-0000-000000000001",
            "00000000-0000-0000-0000-000000000001",
        });

    ORES_LOG_SEV(lg, debug) << "Output for a signed-out session: " << out.str();
    CHECK(out.str().find("You must be logged in") != std::string::npos);
    CHECK(command_feedback::failed());
}

TEST_CASE("report_operations_operations_process_trigger_report_instance_reports_the_expected_count",
          "[commands]") {
    auto lg(make_logger(test_suite));

    nats_client session;
    nats_client::login_info info;
    info.username = "tester";
    info.jwt = "token";
    session.set_auth(std::move(info));
    std::ostringstream out;

    command_feedback::reset();
    report_operations_operations_commands::process_trigger_report_instance(out, session, {});

    ORES_LOG_SEV(lg, debug) << "Output for an empty argument list: " << out.str();
    CHECK(out.str().find("Expected 2 arguments, got 0.") != std::string::npos);
    CHECK(command_feedback::failed());
}

TEST_CASE("report_operations_operations_process_trigger_report_instance_reaches_the_transport",
          "[commands]") {
    auto lg(make_logger(test_suite));

    nats_client session;
    nats_client::login_info info;
    info.username = "tester";
    info.jwt = "token";
    session.set_auth(std::move(info));
    std::ostringstream out;

    command_feedback::reset();
    report_operations_operations_commands::process_trigger_report_instance(
        out,
        session,
        std::vector<std::string>{
            "00000000-0000-0000-0000-000000000001",
            "00000000-0000-0000-0000-000000000001",
        });

    ORES_LOG_SEV(lg, debug) << "Output for a valid token vector: " << out.str();
    // Whether the command carries a token or not, everything ahead of the
    // transport is satisfied, which is what the absence of a connection proves.
    CHECK(out.str().find("Not connected to NATS") != std::string::npos);
    CHECK(command_feedback::failed());
}

TEST_CASE("report_operations_operations_process_get_run_health_requires_a_session", "[commands]") {
    auto lg(make_logger(test_suite));

    nats_client session;
    std::ostringstream out;

    command_feedback::reset();
    report_operations_operations_commands::process_get_run_health(
        out,
        session,
        std::vector<std::string>{
            "00000000-0000-0000-0000-000000000001",
        });

    ORES_LOG_SEV(lg, debug) << "Output for a signed-out session: " << out.str();
    CHECK(out.str().find("You must be logged in") != std::string::npos);
    CHECK(command_feedback::failed());
}

TEST_CASE("report_operations_operations_process_get_run_health_reports_the_expected_count",
          "[commands]") {
    auto lg(make_logger(test_suite));

    nats_client session;
    nats_client::login_info info;
    info.username = "tester";
    info.jwt = "token";
    session.set_auth(std::move(info));
    std::ostringstream out;

    command_feedback::reset();
    report_operations_operations_commands::process_get_run_health(out, session, {});

    ORES_LOG_SEV(lg, debug) << "Output for an empty argument list: " << out.str();
    CHECK(out.str().find("Expected 1 arguments, got 0.") != std::string::npos);
    CHECK(command_feedback::failed());
}

TEST_CASE("report_operations_operations_process_get_run_health_reaches_the_transport",
          "[commands]") {
    auto lg(make_logger(test_suite));

    nats_client session;
    nats_client::login_info info;
    info.username = "tester";
    info.jwt = "token";
    session.set_auth(std::move(info));
    std::ostringstream out;

    command_feedback::reset();
    report_operations_operations_commands::process_get_run_health(
        out,
        session,
        std::vector<std::string>{
            "00000000-0000-0000-0000-000000000001",
        });

    ORES_LOG_SEV(lg, debug) << "Output for a valid token vector: " << out.str();
    // Whether the command carries a token or not, everything ahead of the
    // transport is satisfied, which is what the absence of a connection proves.
    CHECK(out.str().find("Not connected to NATS") != std::string::npos);
    CHECK(command_feedback::failed());
}

TEST_CASE("report_operations_operations_process_record_run_pricing_requires_a_session",
          "[commands]") {
    auto lg(make_logger(test_suite));

    nats_client session;
    std::ostringstream out;

    command_feedback::reset();
    report_operations_operations_commands::process_record_run_pricing(
        out,
        session,
        std::vector<std::string>{
            "00000000-0000-0000-0000-000000000001",
            "sample",
            "sample",
        });

    ORES_LOG_SEV(lg, debug) << "Output for a signed-out session: " << out.str();
    CHECK(out.str().find("You must be logged in") != std::string::npos);
    CHECK(command_feedback::failed());
}

TEST_CASE("report_operations_operations_process_record_run_pricing_reports_the_expected_count",
          "[commands]") {
    auto lg(make_logger(test_suite));

    nats_client session;
    nats_client::login_info info;
    info.username = "tester";
    info.jwt = "token";
    session.set_auth(std::move(info));
    std::ostringstream out;

    command_feedback::reset();
    report_operations_operations_commands::process_record_run_pricing(out, session, {});

    ORES_LOG_SEV(lg, debug) << "Output for an empty argument list: " << out.str();
    CHECK(out.str().find("Expected 3 arguments, got 0.") != std::string::npos);
    CHECK(command_feedback::failed());
}

TEST_CASE("report_operations_operations_process_record_run_pricing_reaches_the_transport",
          "[commands]") {
    auto lg(make_logger(test_suite));

    nats_client session;
    nats_client::login_info info;
    info.username = "tester";
    info.jwt = "token";
    session.set_auth(std::move(info));
    std::ostringstream out;

    command_feedback::reset();
    report_operations_operations_commands::process_record_run_pricing(
        out,
        session,
        std::vector<std::string>{
            "00000000-0000-0000-0000-000000000001",
            "sample",
            "sample",
        });

    ORES_LOG_SEV(lg, debug) << "Output for a valid token vector: " << out.str();
    // Whether the command carries a token or not, everything ahead of the
    // transport is satisfied, which is what the absence of a connection proves.
    CHECK(out.str().find("Not connected to NATS") != std::string::npos);
    CHECK(command_feedback::failed());
}

TEST_CASE("report_operations_operations_process_schedule_report_definitions_requires_a_session",
          "[commands]") {
    auto lg(make_logger(test_suite));

    nats_client session;
    std::ostringstream out;

    command_feedback::reset();
    report_operations_operations_commands::process_schedule_report_definitions(
        out,
        session,
        std::vector<std::string>{
            "sample",
            "sample",
        });

    ORES_LOG_SEV(lg, debug) << "Output for a signed-out session: " << out.str();
    CHECK(out.str().find("You must be logged in") != std::string::npos);
    CHECK(command_feedback::failed());
}

TEST_CASE(
    "report_operations_operations_process_schedule_report_definitions_reports_the_expected_count",
    "[commands]") {
    auto lg(make_logger(test_suite));

    nats_client session;
    nats_client::login_info info;
    info.username = "tester";
    info.jwt = "token";
    session.set_auth(std::move(info));
    std::ostringstream out;

    command_feedback::reset();
    report_operations_operations_commands::process_schedule_report_definitions(out, session, {});

    ORES_LOG_SEV(lg, debug) << "Output for an empty argument list: " << out.str();
    CHECK(out.str().find("Expected 2 arguments, got 0.") != std::string::npos);
    CHECK(command_feedback::failed());
}

TEST_CASE("report_operations_operations_process_schedule_report_definitions_reaches_the_transport",
          "[commands]") {
    auto lg(make_logger(test_suite));

    nats_client session;
    nats_client::login_info info;
    info.username = "tester";
    info.jwt = "token";
    session.set_auth(std::move(info));
    std::ostringstream out;

    command_feedback::reset();
    report_operations_operations_commands::process_schedule_report_definitions(
        out,
        session,
        std::vector<std::string>{
            "sample",
            "sample",
        });

    ORES_LOG_SEV(lg, debug) << "Output for a valid token vector: " << out.str();
    // Whether the command carries a token or not, everything ahead of the
    // transport is satisfied, which is what the absence of a connection proves.
    CHECK(out.str().find("Not connected to NATS") != std::string::npos);
    CHECK(command_feedback::failed());
}

TEST_CASE("report_operations_operations_process_unschedule_report_definitions_requires_a_session",
          "[commands]") {
    auto lg(make_logger(test_suite));

    nats_client session;
    std::ostringstream out;

    command_feedback::reset();
    report_operations_operations_commands::process_unschedule_report_definitions(
        out,
        session,
        std::vector<std::string>{
            "sample",
        });

    ORES_LOG_SEV(lg, debug) << "Output for a signed-out session: " << out.str();
    CHECK(out.str().find("You must be logged in") != std::string::npos);
    CHECK(command_feedback::failed());
}

TEST_CASE(
    "report_operations_operations_process_unschedule_report_definitions_reports_the_expected_count",
    "[commands]") {
    auto lg(make_logger(test_suite));

    nats_client session;
    nats_client::login_info info;
    info.username = "tester";
    info.jwt = "token";
    session.set_auth(std::move(info));
    std::ostringstream out;

    command_feedback::reset();
    report_operations_operations_commands::process_unschedule_report_definitions(out, session, {});

    ORES_LOG_SEV(lg, debug) << "Output for an empty argument list: " << out.str();
    CHECK(out.str().find("Expected 1 arguments, got 0.") != std::string::npos);
    CHECK(command_feedback::failed());
}

TEST_CASE(
    "report_operations_operations_process_unschedule_report_definitions_reaches_the_transport",
    "[commands]") {
    auto lg(make_logger(test_suite));

    nats_client session;
    nats_client::login_info info;
    info.username = "tester";
    info.jwt = "token";
    session.set_auth(std::move(info));
    std::ostringstream out;

    command_feedback::reset();
    report_operations_operations_commands::process_unschedule_report_definitions(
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

TEST_CASE("report_operations_operations_process_resolve_market_readiness_requires_a_session",
          "[commands]") {
    auto lg(make_logger(test_suite));

    nats_client session;
    std::ostringstream out;

    command_feedback::reset();
    report_operations_operations_commands::process_resolve_market_readiness(
        out,
        session,
        std::vector<std::string>{
            "sample",
            "sample",
            "sample",
            "sample",
        });

    ORES_LOG_SEV(lg, debug) << "Output for a signed-out session: " << out.str();
    CHECK(out.str().find("You must be logged in") != std::string::npos);
    CHECK(command_feedback::failed());
}

TEST_CASE(
    "report_operations_operations_process_resolve_market_readiness_reports_the_expected_count",
    "[commands]") {
    auto lg(make_logger(test_suite));

    nats_client session;
    nats_client::login_info info;
    info.username = "tester";
    info.jwt = "token";
    session.set_auth(std::move(info));
    std::ostringstream out;

    command_feedback::reset();
    report_operations_operations_commands::process_resolve_market_readiness(out, session, {});

    ORES_LOG_SEV(lg, debug) << "Output for an empty argument list: " << out.str();
    CHECK(out.str().find("Expected 4 arguments, got 0.") != std::string::npos);
    CHECK(command_feedback::failed());
}

TEST_CASE("report_operations_operations_process_resolve_market_readiness_reaches_the_transport",
          "[commands]") {
    auto lg(make_logger(test_suite));

    nats_client session;
    nats_client::login_info info;
    info.username = "tester";
    info.jwt = "token";
    session.set_auth(std::move(info));
    std::ostringstream out;

    command_feedback::reset();
    report_operations_operations_commands::process_resolve_market_readiness(
        out,
        session,
        std::vector<std::string>{
            "sample",
            "sample",
            "sample",
            "sample",
        });

    ORES_LOG_SEV(lg, debug) << "Output for a valid token vector: " << out.str();
    // Whether the command carries a token or not, everything ahead of the
    // transport is satisfied, which is what the absence of a connection proves.
    CHECK(out.str().find("Not connected to NATS") != std::string::npos);
    CHECK(command_feedback::failed());
}

TEST_CASE("report_operations_operations_process_gather_trades_requires_a_session", "[commands]") {
    auto lg(make_logger(test_suite));

    nats_client session;
    std::ostringstream out;

    command_feedback::reset();
    report_operations_operations_commands::process_gather_trades(out,
                                                                 session,
                                                                 std::vector<std::string>{
                                                                     "sample",
                                                                     "sample",
                                                                     "sample",
                                                                     "sample",
                                                                     "sample",
                                                                     "sample",
                                                                 });

    ORES_LOG_SEV(lg, debug) << "Output for a signed-out session: " << out.str();
    CHECK(out.str().find("You must be logged in") != std::string::npos);
    CHECK(command_feedback::failed());
}

TEST_CASE("report_operations_operations_process_gather_trades_reports_the_expected_count",
          "[commands]") {
    auto lg(make_logger(test_suite));

    nats_client session;
    nats_client::login_info info;
    info.username = "tester";
    info.jwt = "token";
    session.set_auth(std::move(info));
    std::ostringstream out;

    command_feedback::reset();
    report_operations_operations_commands::process_gather_trades(out, session, {});

    ORES_LOG_SEV(lg, debug) << "Output for an empty argument list: " << out.str();
    CHECK(out.str().find("Expected 6 arguments, got 0.") != std::string::npos);
    CHECK(command_feedback::failed());
}

TEST_CASE("report_operations_operations_process_gather_trades_reaches_the_transport",
          "[commands]") {
    auto lg(make_logger(test_suite));

    nats_client session;
    nats_client::login_info info;
    info.username = "tester";
    info.jwt = "token";
    session.set_auth(std::move(info));
    std::ostringstream out;

    command_feedback::reset();
    report_operations_operations_commands::process_gather_trades(out,
                                                                 session,
                                                                 std::vector<std::string>{
                                                                     "sample",
                                                                     "sample",
                                                                     "sample",
                                                                     "sample",
                                                                     "sample",
                                                                     "sample",
                                                                 });

    ORES_LOG_SEV(lg, debug) << "Output for a valid token vector: " << out.str();
    // Whether the command carries a token or not, everything ahead of the
    // transport is satisfied, which is what the absence of a connection proves.
    CHECK(out.str().find("Not connected to NATS") != std::string::npos);
    CHECK(command_feedback::failed());
}

TEST_CASE("report_operations_operations_process_gather_market_data_requires_a_session",
          "[commands]") {
    auto lg(make_logger(test_suite));

    nats_client session;
    std::ostringstream out;

    command_feedback::reset();
    report_operations_operations_commands::process_gather_market_data(out,
                                                                      session,
                                                                      std::vector<std::string>{
                                                                          "sample",
                                                                          "sample",
                                                                          "sample",
                                                                          "sample",
                                                                          "sample",
                                                                      });

    ORES_LOG_SEV(lg, debug) << "Output for a signed-out session: " << out.str();
    CHECK(out.str().find("You must be logged in") != std::string::npos);
    CHECK(command_feedback::failed());
}

TEST_CASE("report_operations_operations_process_gather_market_data_reports_the_expected_count",
          "[commands]") {
    auto lg(make_logger(test_suite));

    nats_client session;
    nats_client::login_info info;
    info.username = "tester";
    info.jwt = "token";
    session.set_auth(std::move(info));
    std::ostringstream out;

    command_feedback::reset();
    report_operations_operations_commands::process_gather_market_data(out, session, {});

    ORES_LOG_SEV(lg, debug) << "Output for an empty argument list: " << out.str();
    CHECK(out.str().find("Expected 5 arguments, got 0.") != std::string::npos);
    CHECK(command_feedback::failed());
}

TEST_CASE("report_operations_operations_process_gather_market_data_reaches_the_transport",
          "[commands]") {
    auto lg(make_logger(test_suite));

    nats_client session;
    nats_client::login_info info;
    info.username = "tester";
    info.jwt = "token";
    session.set_auth(std::move(info));
    std::ostringstream out;

    command_feedback::reset();
    report_operations_operations_commands::process_gather_market_data(out,
                                                                      session,
                                                                      std::vector<std::string>{
                                                                          "sample",
                                                                          "sample",
                                                                          "sample",
                                                                          "sample",
                                                                          "sample",
                                                                      });

    ORES_LOG_SEV(lg, debug) << "Output for a valid token vector: " << out.str();
    // Whether the command carries a token or not, everything ahead of the
    // transport is satisfied, which is what the absence of a connection proves.
    CHECK(out.str().find("Not connected to NATS") != std::string::npos);
    CHECK(command_feedback::failed());
}

TEST_CASE("report_operations_operations_process_assemble_bundle_requires_a_session", "[commands]") {
    auto lg(make_logger(test_suite));

    nats_client session;
    std::ostringstream out;

    command_feedback::reset();
    report_operations_operations_commands::process_assemble_bundle(out,
                                                                   session,
                                                                   std::vector<std::string>{
                                                                       "sample",
                                                                       "sample",
                                                                       "sample",
                                                                       "sample",
                                                                       "sample",
                                                                       "sample",
                                                                       "sample",
                                                                   });

    ORES_LOG_SEV(lg, debug) << "Output for a signed-out session: " << out.str();
    CHECK(out.str().find("You must be logged in") != std::string::npos);
    CHECK(command_feedback::failed());
}

TEST_CASE("report_operations_operations_process_assemble_bundle_reports_the_expected_count",
          "[commands]") {
    auto lg(make_logger(test_suite));

    nats_client session;
    nats_client::login_info info;
    info.username = "tester";
    info.jwt = "token";
    session.set_auth(std::move(info));
    std::ostringstream out;

    command_feedback::reset();
    report_operations_operations_commands::process_assemble_bundle(out, session, {});

    ORES_LOG_SEV(lg, debug) << "Output for an empty argument list: " << out.str();
    CHECK(out.str().find("Expected 7 arguments, got 0.") != std::string::npos);
    CHECK(command_feedback::failed());
}

TEST_CASE("report_operations_operations_process_assemble_bundle_reaches_the_transport",
          "[commands]") {
    auto lg(make_logger(test_suite));

    nats_client session;
    nats_client::login_info info;
    info.username = "tester";
    info.jwt = "token";
    session.set_auth(std::move(info));
    std::ostringstream out;

    command_feedback::reset();
    report_operations_operations_commands::process_assemble_bundle(out,
                                                                   session,
                                                                   std::vector<std::string>{
                                                                       "sample",
                                                                       "sample",
                                                                       "sample",
                                                                       "sample",
                                                                       "sample",
                                                                       "sample",
                                                                       "sample",
                                                                   });

    ORES_LOG_SEV(lg, debug) << "Output for a valid token vector: " << out.str();
    // Whether the command carries a token or not, everything ahead of the
    // transport is satisfied, which is what the absence of a connection proves.
    CHECK(out.str().find("Not connected to NATS") != std::string::npos);
    CHECK(command_feedback::failed());
}

TEST_CASE("report_operations_operations_process_prepare_ore_package_requires_a_session",
          "[commands]") {
    auto lg(make_logger(test_suite));

    nats_client session;
    std::ostringstream out;

    command_feedback::reset();
    report_operations_operations_commands::process_prepare_ore_package(out,
                                                                       session,
                                                                       std::vector<std::string>{
                                                                           "sample",
                                                                           "sample",
                                                                           "sample",
                                                                           "sample",
                                                                           "sample",
                                                                           "sample",
                                                                           "sample",
                                                                           "sample",
                                                                           "sample",
                                                                           "sample",
                                                                       });

    ORES_LOG_SEV(lg, debug) << "Output for a signed-out session: " << out.str();
    CHECK(out.str().find("You must be logged in") != std::string::npos);
    CHECK(command_feedback::failed());
}

TEST_CASE("report_operations_operations_process_prepare_ore_package_reports_the_expected_count",
          "[commands]") {
    auto lg(make_logger(test_suite));

    nats_client session;
    nats_client::login_info info;
    info.username = "tester";
    info.jwt = "token";
    session.set_auth(std::move(info));
    std::ostringstream out;

    command_feedback::reset();
    report_operations_operations_commands::process_prepare_ore_package(out, session, {});

    ORES_LOG_SEV(lg, debug) << "Output for an empty argument list: " << out.str();
    CHECK(out.str().find("Expected 10 arguments, got 0.") != std::string::npos);
    CHECK(command_feedback::failed());
}

TEST_CASE("report_operations_operations_process_prepare_ore_package_reaches_the_transport",
          "[commands]") {
    auto lg(make_logger(test_suite));

    nats_client session;
    nats_client::login_info info;
    info.username = "tester";
    info.jwt = "token";
    session.set_auth(std::move(info));
    std::ostringstream out;

    command_feedback::reset();
    report_operations_operations_commands::process_prepare_ore_package(out,
                                                                       session,
                                                                       std::vector<std::string>{
                                                                           "sample",
                                                                           "sample",
                                                                           "sample",
                                                                           "sample",
                                                                           "sample",
                                                                           "sample",
                                                                           "sample",
                                                                           "sample",
                                                                           "sample",
                                                                           "sample",
                                                                       });

    ORES_LOG_SEV(lg, debug) << "Output for a valid token vector: " << out.str();
    // Whether the command carries a token or not, everything ahead of the
    // transport is satisfied, which is what the absence of a connection proves.
    CHECK(out.str().find("Not connected to NATS") != std::string::npos);
    CHECK(command_feedback::failed());
}

TEST_CASE("report_operations_operations_process_submit_compute_requires_a_session", "[commands]") {
    auto lg(make_logger(test_suite));

    nats_client session;
    std::ostringstream out;

    command_feedback::reset();
    report_operations_operations_commands::process_submit_compute(out,
                                                                  session,
                                                                  std::vector<std::string>{
                                                                      "sample",
                                                                      "sample",
                                                                      "sample",
                                                                      "sample",
                                                                      "sample",
                                                                      "sample",
                                                                  });

    ORES_LOG_SEV(lg, debug) << "Output for a signed-out session: " << out.str();
    CHECK(out.str().find("You must be logged in") != std::string::npos);
    CHECK(command_feedback::failed());
}

TEST_CASE("report_operations_operations_process_submit_compute_reports_the_expected_count",
          "[commands]") {
    auto lg(make_logger(test_suite));

    nats_client session;
    nats_client::login_info info;
    info.username = "tester";
    info.jwt = "token";
    session.set_auth(std::move(info));
    std::ostringstream out;

    command_feedback::reset();
    report_operations_operations_commands::process_submit_compute(out, session, {});

    ORES_LOG_SEV(lg, debug) << "Output for an empty argument list: " << out.str();
    CHECK(out.str().find("Expected 6 arguments, got 0.") != std::string::npos);
    CHECK(command_feedback::failed());
}

TEST_CASE("report_operations_operations_process_submit_compute_reaches_the_transport",
          "[commands]") {
    auto lg(make_logger(test_suite));

    nats_client session;
    nats_client::login_info info;
    info.username = "tester";
    info.jwt = "token";
    session.set_auth(std::move(info));
    std::ostringstream out;

    command_feedback::reset();
    report_operations_operations_commands::process_submit_compute(out,
                                                                  session,
                                                                  std::vector<std::string>{
                                                                      "sample",
                                                                      "sample",
                                                                      "sample",
                                                                      "sample",
                                                                      "sample",
                                                                      "sample",
                                                                  });

    ORES_LOG_SEV(lg, debug) << "Output for a valid token vector: " << out.str();
    // Whether the command carries a token or not, everything ahead of the
    // transport is satisfied, which is what the absence of a connection proves.
    CHECK(out.str().find("Not connected to NATS") != std::string::npos);
    CHECK(command_feedback::failed());
}

TEST_CASE("report_operations_operations_process_collect_compute_results_requires_a_session",
          "[commands]") {
    auto lg(make_logger(test_suite));

    nats_client session;
    std::ostringstream out;

    command_feedback::reset();
    report_operations_operations_commands::process_collect_compute_results(out,
                                                                           session,
                                                                           std::vector<std::string>{
                                                                               "sample",
                                                                               "sample",
                                                                               "sample",
                                                                               "sample",
                                                                           });

    ORES_LOG_SEV(lg, debug) << "Output for a signed-out session: " << out.str();
    CHECK(out.str().find("You must be logged in") != std::string::npos);
    CHECK(command_feedback::failed());
}

TEST_CASE("report_operations_operations_process_collect_compute_results_reports_the_expected_count",
          "[commands]") {
    auto lg(make_logger(test_suite));

    nats_client session;
    nats_client::login_info info;
    info.username = "tester";
    info.jwt = "token";
    session.set_auth(std::move(info));
    std::ostringstream out;

    command_feedback::reset();
    report_operations_operations_commands::process_collect_compute_results(out, session, {});

    ORES_LOG_SEV(lg, debug) << "Output for an empty argument list: " << out.str();
    CHECK(out.str().find("Expected 4 arguments, got 0.") != std::string::npos);
    CHECK(command_feedback::failed());
}

TEST_CASE("report_operations_operations_process_collect_compute_results_reaches_the_transport",
          "[commands]") {
    auto lg(make_logger(test_suite));

    nats_client session;
    nats_client::login_info info;
    info.username = "tester";
    info.jwt = "token";
    session.set_auth(std::move(info));
    std::ostringstream out;

    command_feedback::reset();
    report_operations_operations_commands::process_collect_compute_results(out,
                                                                           session,
                                                                           std::vector<std::string>{
                                                                               "sample",
                                                                               "sample",
                                                                               "sample",
                                                                               "sample",
                                                                           });

    ORES_LOG_SEV(lg, debug) << "Output for a valid token vector: " << out.str();
    // Whether the command carries a token or not, everything ahead of the
    // transport is satisfied, which is what the absence of a connection proves.
    CHECK(out.str().find("Not connected to NATS") != std::string::npos);
    CHECK(command_feedback::failed());
}

TEST_CASE("report_operations_operations_process_post_process_results_requires_a_session",
          "[commands]") {
    auto lg(make_logger(test_suite));

    nats_client session;
    std::ostringstream out;

    command_feedback::reset();
    report_operations_operations_commands::process_post_process_results(out,
                                                                        session,
                                                                        std::vector<std::string>{
                                                                            "sample",
                                                                            "sample",
                                                                            "sample",
                                                                            "sample",
                                                                            "sample",
                                                                        });

    ORES_LOG_SEV(lg, debug) << "Output for a signed-out session: " << out.str();
    CHECK(out.str().find("You must be logged in") != std::string::npos);
    CHECK(command_feedback::failed());
}

TEST_CASE("report_operations_operations_process_post_process_results_reports_the_expected_count",
          "[commands]") {
    auto lg(make_logger(test_suite));

    nats_client session;
    nats_client::login_info info;
    info.username = "tester";
    info.jwt = "token";
    session.set_auth(std::move(info));
    std::ostringstream out;

    command_feedback::reset();
    report_operations_operations_commands::process_post_process_results(out, session, {});

    ORES_LOG_SEV(lg, debug) << "Output for an empty argument list: " << out.str();
    CHECK(out.str().find("Expected 5 arguments, got 0.") != std::string::npos);
    CHECK(command_feedback::failed());
}

TEST_CASE("report_operations_operations_process_post_process_results_reaches_the_transport",
          "[commands]") {
    auto lg(make_logger(test_suite));

    nats_client session;
    nats_client::login_info info;
    info.username = "tester";
    info.jwt = "token";
    session.set_auth(std::move(info));
    std::ostringstream out;

    command_feedback::reset();
    report_operations_operations_commands::process_post_process_results(out,
                                                                        session,
                                                                        std::vector<std::string>{
                                                                            "sample",
                                                                            "sample",
                                                                            "sample",
                                                                            "sample",
                                                                            "sample",
                                                                        });

    ORES_LOG_SEV(lg, debug) << "Output for a valid token vector: " << out.str();
    // Whether the command carries a token or not, everything ahead of the
    // transport is satisfied, which is what the absence of a connection proves.
    CHECK(out.str().find("Not connected to NATS") != std::string::npos);
    CHECK(command_feedback::failed());
}

TEST_CASE("report_operations_operations_process_finalise_report_requires_a_session", "[commands]") {
    auto lg(make_logger(test_suite));

    nats_client session;
    std::ostringstream out;

    command_feedback::reset();
    report_operations_operations_commands::process_finalise_report(out,
                                                                   session,
                                                                   std::vector<std::string>{
                                                                       "sample",
                                                                       "sample",
                                                                       "sample",
                                                                   });

    ORES_LOG_SEV(lg, debug) << "Output for a signed-out session: " << out.str();
    CHECK(out.str().find("You must be logged in") != std::string::npos);
    CHECK(command_feedback::failed());
}

TEST_CASE("report_operations_operations_process_finalise_report_reports_the_expected_count",
          "[commands]") {
    auto lg(make_logger(test_suite));

    nats_client session;
    nats_client::login_info info;
    info.username = "tester";
    info.jwt = "token";
    session.set_auth(std::move(info));
    std::ostringstream out;

    command_feedback::reset();
    report_operations_operations_commands::process_finalise_report(out, session, {});

    ORES_LOG_SEV(lg, debug) << "Output for an empty argument list: " << out.str();
    CHECK(out.str().find("Expected 3 arguments, got 0.") != std::string::npos);
    CHECK(command_feedback::failed());
}

TEST_CASE("report_operations_operations_process_finalise_report_reaches_the_transport",
          "[commands]") {
    auto lg(make_logger(test_suite));

    nats_client session;
    nats_client::login_info info;
    info.username = "tester";
    info.jwt = "token";
    session.set_auth(std::move(info));
    std::ostringstream out;

    command_feedback::reset();
    report_operations_operations_commands::process_finalise_report(out,
                                                                   session,
                                                                   std::vector<std::string>{
                                                                       "sample",
                                                                       "sample",
                                                                       "sample",
                                                                   });

    ORES_LOG_SEV(lg, debug) << "Output for a valid token vector: " << out.str();
    // Whether the command carries a token or not, everything ahead of the
    // transport is satisfied, which is what the absence of a connection proves.
    CHECK(out.str().find("Not connected to NATS") != std::string::npos);
    CHECK(command_feedback::failed());
}

TEST_CASE("report_operations_operations_process_fail_report_requires_a_session", "[commands]") {
    auto lg(make_logger(test_suite));

    nats_client session;
    std::ostringstream out;

    command_feedback::reset();
    report_operations_operations_commands::process_fail_report(out,
                                                               session,
                                                               std::vector<std::string>{
                                                                   "sample",
                                                                   "sample",
                                                                   "sample",
                                                                   "sample",
                                                                   "sample",
                                                               });

    ORES_LOG_SEV(lg, debug) << "Output for a signed-out session: " << out.str();
    CHECK(out.str().find("You must be logged in") != std::string::npos);
    CHECK(command_feedback::failed());
}

TEST_CASE("report_operations_operations_process_fail_report_reports_the_expected_count",
          "[commands]") {
    auto lg(make_logger(test_suite));

    nats_client session;
    nats_client::login_info info;
    info.username = "tester";
    info.jwt = "token";
    session.set_auth(std::move(info));
    std::ostringstream out;

    command_feedback::reset();
    report_operations_operations_commands::process_fail_report(out, session, {});

    ORES_LOG_SEV(lg, debug) << "Output for an empty argument list: " << out.str();
    CHECK(out.str().find("Expected 5 arguments, got 0.") != std::string::npos);
    CHECK(command_feedback::failed());
}

TEST_CASE("report_operations_operations_process_fail_report_reaches_the_transport", "[commands]") {
    auto lg(make_logger(test_suite));

    nats_client session;
    nats_client::login_info info;
    info.username = "tester";
    info.jwt = "token";
    session.set_auth(std::move(info));
    std::ostringstream out;

    command_feedback::reset();
    report_operations_operations_commands::process_fail_report(out,
                                                               session,
                                                               std::vector<std::string>{
                                                                   "sample",
                                                                   "sample",
                                                                   "sample",
                                                                   "sample",
                                                                   "sample",
                                                               });

    ORES_LOG_SEV(lg, debug) << "Output for a valid token vector: " << out.str();
    // Whether the command carries a token or not, everything ahead of the
    // transport is satisfied, which is what the absence of a connection proves.
    CHECK(out.str().find("Not connected to NATS") != std::string::npos);
    CHECK(command_feedback::failed());
}

TEST_CASE("report_operations_operations_process_resolve_prepared_input_requires_a_session",
          "[commands]") {
    auto lg(make_logger(test_suite));

    nats_client session;
    std::ostringstream out;

    command_feedback::reset();
    report_operations_operations_commands::process_resolve_prepared_input(out,
                                                                          session,
                                                                          std::vector<std::string>{
                                                                              "sample",
                                                                              "sample",
                                                                              "sample",
                                                                              "sample",
                                                                          });

    ORES_LOG_SEV(lg, debug) << "Output for a signed-out session: " << out.str();
    CHECK(out.str().find("You must be logged in") != std::string::npos);
    CHECK(command_feedback::failed());
}

TEST_CASE("report_operations_operations_process_resolve_prepared_input_reports_the_expected_count",
          "[commands]") {
    auto lg(make_logger(test_suite));

    nats_client session;
    nats_client::login_info info;
    info.username = "tester";
    info.jwt = "token";
    session.set_auth(std::move(info));
    std::ostringstream out;

    command_feedback::reset();
    report_operations_operations_commands::process_resolve_prepared_input(out, session, {});

    ORES_LOG_SEV(lg, debug) << "Output for an empty argument list: " << out.str();
    CHECK(out.str().find("Expected 4 arguments, got 0.") != std::string::npos);
    CHECK(command_feedback::failed());
}

TEST_CASE("report_operations_operations_process_resolve_prepared_input_reaches_the_transport",
          "[commands]") {
    auto lg(make_logger(test_suite));

    nats_client session;
    nats_client::login_info info;
    info.username = "tester";
    info.jwt = "token";
    session.set_auth(std::move(info));
    std::ostringstream out;

    command_feedback::reset();
    report_operations_operations_commands::process_resolve_prepared_input(out,
                                                                          session,
                                                                          std::vector<std::string>{
                                                                              "sample",
                                                                              "sample",
                                                                              "sample",
                                                                              "sample",
                                                                          });

    ORES_LOG_SEV(lg, debug) << "Output for a valid token vector: " << out.str();
    // Whether the command carries a token or not, everything ahead of the
    // transport is satisfied, which is what the absence of a connection proves.
    CHECK(out.str().find("Not connected to NATS") != std::string::npos);
    CHECK(command_feedback::failed());
}

TEST_CASE("report_operations_operations_process_ignore_compute_results_requires_a_session",
          "[commands]") {
    auto lg(make_logger(test_suite));

    nats_client session;
    std::ostringstream out;

    command_feedback::reset();
    report_operations_operations_commands::process_ignore_compute_results(out,
                                                                          session,
                                                                          std::vector<std::string>{
                                                                              "sample",
                                                                              "sample",
                                                                              "sample",
                                                                              "sample",
                                                                          });

    ORES_LOG_SEV(lg, debug) << "Output for a signed-out session: " << out.str();
    CHECK(out.str().find("You must be logged in") != std::string::npos);
    CHECK(command_feedback::failed());
}

TEST_CASE("report_operations_operations_process_ignore_compute_results_reports_the_expected_count",
          "[commands]") {
    auto lg(make_logger(test_suite));

    nats_client session;
    nats_client::login_info info;
    info.username = "tester";
    info.jwt = "token";
    session.set_auth(std::move(info));
    std::ostringstream out;

    command_feedback::reset();
    report_operations_operations_commands::process_ignore_compute_results(out, session, {});

    ORES_LOG_SEV(lg, debug) << "Output for an empty argument list: " << out.str();
    CHECK(out.str().find("Expected 4 arguments, got 0.") != std::string::npos);
    CHECK(command_feedback::failed());
}

TEST_CASE("report_operations_operations_process_ignore_compute_results_reaches_the_transport",
          "[commands]") {
    auto lg(make_logger(test_suite));

    nats_client session;
    nats_client::login_info info;
    info.username = "tester";
    info.jwt = "token";
    session.set_auth(std::move(info));
    std::ostringstream out;

    command_feedback::reset();
    report_operations_operations_commands::process_ignore_compute_results(out,
                                                                          session,
                                                                          std::vector<std::string>{
                                                                              "sample",
                                                                              "sample",
                                                                              "sample",
                                                                              "sample",
                                                                          });

    ORES_LOG_SEV(lg, debug) << "Output for a valid token vector: " << out.str();
    // Whether the command carries a token or not, everything ahead of the
    // transport is satisfied, which is what the absence of a connection proves.
    CHECK(out.str().find("Not connected to NATS") != std::string::npos);
    CHECK(command_feedback::failed());
}

TEST_CASE("report_operations_operations_process_get_next_fire_requires_a_session", "[commands]") {
    auto lg(make_logger(test_suite));

    nats_client session;
    std::ostringstream out;

    command_feedback::reset();
    report_operations_operations_commands::process_get_next_fire(out,
                                                                 session,
                                                                 std::vector<std::string>{
                                                                     "sample",
                                                                 });

    ORES_LOG_SEV(lg, debug) << "Output for a signed-out session: " << out.str();
    CHECK(out.str().find("You must be logged in") != std::string::npos);
    CHECK(command_feedback::failed());
}

TEST_CASE("report_operations_operations_process_get_next_fire_reports_the_expected_count",
          "[commands]") {
    auto lg(make_logger(test_suite));

    nats_client session;
    nats_client::login_info info;
    info.username = "tester";
    info.jwt = "token";
    session.set_auth(std::move(info));
    std::ostringstream out;

    command_feedback::reset();
    report_operations_operations_commands::process_get_next_fire(out, session, {});

    ORES_LOG_SEV(lg, debug) << "Output for an empty argument list: " << out.str();
    CHECK(out.str().find("Expected 1 arguments, got 0.") != std::string::npos);
    CHECK(command_feedback::failed());
}

TEST_CASE("report_operations_operations_process_get_next_fire_reaches_the_transport",
          "[commands]") {
    auto lg(make_logger(test_suite));

    nats_client session;
    nats_client::login_info info;
    info.username = "tester";
    info.jwt = "token";
    session.set_auth(std::move(info));
    std::ostringstream out;

    command_feedback::reset();
    report_operations_operations_commands::process_get_next_fire(out,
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

TEST_CASE("report_operations_operations_process_resolve_cut_requires_a_session", "[commands]") {
    auto lg(make_logger(test_suite));

    nats_client session;
    std::ostringstream out;

    command_feedback::reset();
    report_operations_operations_commands::process_resolve_cut(
        out,
        session,
        std::vector<std::string>{
            "00000000-0000-0000-0000-000000000001",
            "sample",
            "sample",
            "sample",
        });

    ORES_LOG_SEV(lg, debug) << "Output for a signed-out session: " << out.str();
    CHECK(out.str().find("You must be logged in") != std::string::npos);
    CHECK(command_feedback::failed());
}

TEST_CASE("report_operations_operations_process_resolve_cut_reports_the_expected_count",
          "[commands]") {
    auto lg(make_logger(test_suite));

    nats_client session;
    nats_client::login_info info;
    info.username = "tester";
    info.jwt = "token";
    session.set_auth(std::move(info));
    std::ostringstream out;

    command_feedback::reset();
    report_operations_operations_commands::process_resolve_cut(out, session, {});

    ORES_LOG_SEV(lg, debug) << "Output for an empty argument list: " << out.str();
    CHECK(out.str().find("Expected 4 arguments, got 0.") != std::string::npos);
    CHECK(command_feedback::failed());
}

TEST_CASE("report_operations_operations_process_resolve_cut_reaches_the_transport", "[commands]") {
    auto lg(make_logger(test_suite));

    nats_client session;
    nats_client::login_info info;
    info.username = "tester";
    info.jwt = "token";
    session.set_auth(std::move(info));
    std::ostringstream out;

    command_feedback::reset();
    report_operations_operations_commands::process_resolve_cut(
        out,
        session,
        std::vector<std::string>{
            "00000000-0000-0000-0000-000000000001",
            "sample",
            "sample",
            "sample",
        });

    ORES_LOG_SEV(lg, debug) << "Output for a valid token vector: " << out.str();
    // Whether the command carries a token or not, everything ahead of the
    // transport is satisfied, which is what the absence of a connection proves.
    CHECK(out.str().find("Not connected to NATS") != std::string::npos);
    CHECK(command_feedback::failed());
}

TEST_CASE("report_operations_operations_process_list_cut_rows_requires_a_session", "[commands]") {
    auto lg(make_logger(test_suite));

    nats_client session;
    std::ostringstream out;

    command_feedback::reset();
    report_operations_operations_commands::process_list_cut_rows(
        out, session, std::vector<std::string>{});

    ORES_LOG_SEV(lg, debug) << "Output for a signed-out session: " << out.str();
    CHECK(out.str().find("You must be logged in") != std::string::npos);
    CHECK(command_feedback::failed());
}

TEST_CASE("report_operations_operations_process_list_cut_rows_reaches_the_transport",
          "[commands]") {
    auto lg(make_logger(test_suite));

    nats_client session;
    nats_client::login_info info;
    info.username = "tester";
    info.jwt = "token";
    session.set_auth(std::move(info));
    std::ostringstream out;

    command_feedback::reset();
    report_operations_operations_commands::process_list_cut_rows(
        out, session, std::vector<std::string>{});

    ORES_LOG_SEV(lg, debug) << "Output for a valid token vector: " << out.str();
    // Whether the command carries a token or not, everything ahead of the
    // transport is satisfied, which is what the absence of a connection proves.
    CHECK(out.str().find("Not connected to NATS") != std::string::npos);
    CHECK(command_feedback::failed());
}

TEST_CASE("report_operations_operations_process_get_cut_record_requires_a_session", "[commands]") {
    auto lg(make_logger(test_suite));

    nats_client session;
    std::ostringstream out;

    command_feedback::reset();
    report_operations_operations_commands::process_get_cut_record(
        out,
        session,
        std::vector<std::string>{
            "00000000-0000-0000-0000-000000000001",
        });

    ORES_LOG_SEV(lg, debug) << "Output for a signed-out session: " << out.str();
    CHECK(out.str().find("You must be logged in") != std::string::npos);
    CHECK(command_feedback::failed());
}

TEST_CASE("report_operations_operations_process_get_cut_record_reports_the_expected_count",
          "[commands]") {
    auto lg(make_logger(test_suite));

    nats_client session;
    nats_client::login_info info;
    info.username = "tester";
    info.jwt = "token";
    session.set_auth(std::move(info));
    std::ostringstream out;

    command_feedback::reset();
    report_operations_operations_commands::process_get_cut_record(out, session, {});

    ORES_LOG_SEV(lg, debug) << "Output for an empty argument list: " << out.str();
    CHECK(out.str().find("Expected 1 arguments, got 0.") != std::string::npos);
    CHECK(command_feedback::failed());
}

TEST_CASE("report_operations_operations_process_get_cut_record_reaches_the_transport",
          "[commands]") {
    auto lg(make_logger(test_suite));

    nats_client session;
    nats_client::login_info info;
    info.username = "tester";
    info.jwt = "token";
    session.set_auth(std::move(info));
    std::ostringstream out;

    command_feedback::reset();
    report_operations_operations_commands::process_get_cut_record(
        out,
        session,
        std::vector<std::string>{
            "00000000-0000-0000-0000-000000000001",
        });

    ORES_LOG_SEV(lg, debug) << "Output for a valid token vector: " << out.str();
    // Whether the command carries a token or not, everything ahead of the
    // transport is satisfied, which is what the absence of a connection proves.
    CHECK(out.str().find("Not connected to NATS") != std::string::npos);
    CHECK(command_feedback::failed());
}

TEST_CASE("report_operations_operations_process_take_cut_requires_a_session", "[commands]") {
    auto lg(make_logger(test_suite));

    nats_client session;
    std::ostringstream out;

    command_feedback::reset();
    report_operations_operations_commands::process_take_cut(out,
                                                            session,
                                                            std::vector<std::string>{
                                                                "sample",
                                                                "sample",
                                                                "sample",
                                                                "sample",
                                                                "sample",
                                                                "sample",
                                                            });

    ORES_LOG_SEV(lg, debug) << "Output for a signed-out session: " << out.str();
    CHECK(out.str().find("You must be logged in") != std::string::npos);
    CHECK(command_feedback::failed());
}

TEST_CASE("report_operations_operations_process_take_cut_reports_the_expected_count",
          "[commands]") {
    auto lg(make_logger(test_suite));

    nats_client session;
    nats_client::login_info info;
    info.username = "tester";
    info.jwt = "token";
    session.set_auth(std::move(info));
    std::ostringstream out;

    command_feedback::reset();
    report_operations_operations_commands::process_take_cut(out, session, {});

    ORES_LOG_SEV(lg, debug) << "Output for an empty argument list: " << out.str();
    CHECK(out.str().find("Expected 6 arguments, got 0.") != std::string::npos);
    CHECK(command_feedback::failed());
}

TEST_CASE("report_operations_operations_process_take_cut_reaches_the_transport", "[commands]") {
    auto lg(make_logger(test_suite));

    nats_client session;
    nats_client::login_info info;
    info.username = "tester";
    info.jwt = "token";
    session.set_auth(std::move(info));
    std::ostringstream out;

    command_feedback::reset();
    report_operations_operations_commands::process_take_cut(out,
                                                            session,
                                                            std::vector<std::string>{
                                                                "sample",
                                                                "sample",
                                                                "sample",
                                                                "sample",
                                                                "sample",
                                                                "sample",
                                                            });

    ORES_LOG_SEV(lg, debug) << "Output for a valid token vector: " << out.str();
    // Whether the command carries a token or not, everything ahead of the
    // transport is satisfied, which is what the absence of a connection proves.
    CHECK(out.str().find("Not connected to NATS") != std::string::npos);
    CHECK(command_feedback::failed());
}

TEST_CASE("report_operations_operations_process_list_cut_authorisation_subjects_requires_a_session",
          "[commands]") {
    auto lg(make_logger(test_suite));

    nats_client session;
    std::ostringstream out;

    command_feedback::reset();
    report_operations_operations_commands::process_list_cut_authorisation_subjects(
        out,
        session,
        std::vector<std::string>{
            "sample",
        });

    ORES_LOG_SEV(lg, debug) << "Output for a signed-out session: " << out.str();
    CHECK(out.str().find("You must be logged in") != std::string::npos);
    CHECK(command_feedback::failed());
}

TEST_CASE("report_operations_operations_process_list_cut_authorisation_subjects_reports_the_"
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
    report_operations_operations_commands::process_list_cut_authorisation_subjects(
        out, session, {});

    ORES_LOG_SEV(lg, debug) << "Output for an empty argument list: " << out.str();
    CHECK(out.str().find("Expected 1 arguments, got 0.") != std::string::npos);
    CHECK(command_feedback::failed());
}

TEST_CASE(
    "report_operations_operations_process_list_cut_authorisation_subjects_reaches_the_transport",
    "[commands]") {
    auto lg(make_logger(test_suite));

    nats_client session;
    nats_client::login_info info;
    info.username = "tester";
    info.jwt = "token";
    session.set_auth(std::move(info));
    std::ostringstream out;

    command_feedback::reset();
    report_operations_operations_commands::process_list_cut_authorisation_subjects(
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

TEST_CASE("report_operations_operations_process_get_market_readiness_requires_a_session",
          "[commands]") {
    auto lg(make_logger(test_suite));

    nats_client session;
    std::ostringstream out;

    command_feedback::reset();
    report_operations_operations_commands::process_get_market_readiness(out,
                                                                        session,
                                                                        std::vector<std::string>{
                                                                            "sample",
                                                                            "sample",
                                                                        });

    ORES_LOG_SEV(lg, debug) << "Output for a signed-out session: " << out.str();
    CHECK(out.str().find("You must be logged in") != std::string::npos);
    CHECK(command_feedback::failed());
}

TEST_CASE("report_operations_operations_process_get_market_readiness_reports_the_expected_count",
          "[commands]") {
    auto lg(make_logger(test_suite));

    nats_client session;
    nats_client::login_info info;
    info.username = "tester";
    info.jwt = "token";
    session.set_auth(std::move(info));
    std::ostringstream out;

    command_feedback::reset();
    report_operations_operations_commands::process_get_market_readiness(out, session, {});

    ORES_LOG_SEV(lg, debug) << "Output for an empty argument list: " << out.str();
    CHECK(out.str().find("Expected 2 arguments, got 0.") != std::string::npos);
    CHECK(command_feedback::failed());
}

TEST_CASE("report_operations_operations_process_get_market_readiness_reaches_the_transport",
          "[commands]") {
    auto lg(make_logger(test_suite));

    nats_client session;
    nats_client::login_info info;
    info.username = "tester";
    info.jwt = "token";
    session.set_auth(std::move(info));
    std::ostringstream out;

    command_feedback::reset();
    report_operations_operations_commands::process_get_market_readiness(out,
                                                                        session,
                                                                        std::vector<std::string>{
                                                                            "sample",
                                                                            "sample",
                                                                        });

    ORES_LOG_SEV(lg, debug) << "Output for a valid token vector: " << out.str();
    // Whether the command carries a token or not, everything ahead of the
    // transport is satisfied, which is what the absence of a connection proves.
    CHECK(out.str().find("Not connected to NATS") != std::string::npos);
    CHECK(command_feedback::failed());
}
