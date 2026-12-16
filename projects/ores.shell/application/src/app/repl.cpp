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
#include "ores.shell/app/repl.hpp"
#include "ores.iam.api/messaging/login_protocol.hpp"
#include "ores.nats/domain/wire_codec.hpp"
#include "ores.shell/app/command_feedback.hpp"
#include "ores.shell/app/commands/accounts_commands.hpp"
#include "ores.shell/app/commands/analytics/analytics_commands.hpp"
#include "ores.shell/app/commands/assets/assets_commands.hpp"
#include "ores.shell/app/commands/bundles_commands.hpp"
#include "ores.shell/app/commands/compute/app_commands.hpp"
#include "ores.shell/app/commands/compute/app_default_commands.hpp"
#include "ores.shell/app/commands/compute/app_version_commands.hpp"
#include "ores.shell/app/commands/compute/app_version_expected_change_commands.hpp"
#include "ores.shell/app/commands/compute/app_version_platform_commands.hpp"
#include "ores.shell/app/commands/compute/batch_commands.hpp"
#include "ores.shell/app/commands/compute/host_commands.hpp"
#include "ores.shell/app/commands/compute/platform_commands.hpp"
#include "ores.shell/app/commands/compute/result_commands.hpp"
#include "ores.shell/app/commands/compute/workunit_commands.hpp"
#include "ores.shell/app/commands/compute_commands.hpp"
#include "ores.shell/app/commands/connection_commands.hpp"
#include "ores.shell/app/commands/dq/dq_commands.hpp"
#include "ores.shell/app/commands/event_channel_commands.hpp"
#include "ores.shell/app/commands/history_commands.hpp"
#include "ores.shell/app/commands/iam/iam_commands.hpp"
#include "ores.shell/app/commands/iam/role_grant_request_commands.hpp"
#include "ores.shell/app/commands/iam/role_grant_request_role_commands.hpp"
#include "ores.shell/app/commands/iam/role_request_operations_operations_commands.hpp"
#include "ores.shell/app/commands/inbox/approval_decision_commands.hpp"
#include "ores.shell/app/commands/inbox/approval_decision_type_commands.hpp"
#include "ores.shell/app/commands/inbox/approval_kind_commands.hpp"
#include "ores.shell/app/commands/inbox/approval_kind_part_commands.hpp"
#include "ores.shell/app/commands/inbox/approval_operations_operations_commands.hpp"
#include "ores.shell/app/commands/inbox/approval_part_commands.hpp"
#include "ores.shell/app/commands/inbox/approval_policy_commands.hpp"
#include "ores.shell/app/commands/inbox/approval_request_commands.hpp"
#include "ores.shell/app/commands/inbox/approval_request_part_commands.hpp"
#include "ores.shell/app/commands/inbox/approval_request_state_commands.hpp"
#include "ores.shell/app/commands/inbox/hold_reason_commands.hpp"
#include "ores.shell/app/commands/inbox/notification_argument_commands.hpp"
#include "ores.shell/app/commands/inbox/notification_channel_commands.hpp"
#include "ores.shell/app/commands/inbox/notification_commands.hpp"
#include "ores.shell/app/commands/inbox/notification_delivery_commands.hpp"
#include "ores.shell/app/commands/inbox/notification_kind_commands.hpp"
#include "ores.shell/app/commands/inbox/notification_operations_commands.hpp"
#include "ores.shell/app/commands/inbox/notification_preference_commands.hpp"
#include "ores.shell/app/commands/inbox/notification_recipient_commands.hpp"
#include "ores.shell/app/commands/lei_commands.hpp"
#include "ores.shell/app/commands/marketdata/curve_publish_operations_operations_commands.hpp"
#include "ores.shell/app/commands/marketdata/fx_forward_operation_operations_commands.hpp"
#include "ores.shell/app/commands/marketdata/fx_vol_surface_operation_operations_commands.hpp"
#include "ores.shell/app/commands/marketdata/ir_vol_surface_operation_operations_commands.hpp"
#include "ores.shell/app/commands/marketdata/produced_object_operation_operations_commands.hpp"
#include "ores.shell/app/commands/marketdata/provider_terms_operations_operations_commands.hpp"
#include "ores.shell/app/commands/marketdata/public_terms_commands.hpp"
#include "ores.shell/app/commands/marketdata/surface_resolution_operation_operations_commands.hpp"
#include "ores.shell/app/commands/marketdata_commands.hpp"
#include "ores.shell/app/commands/navigation_commands.hpp"
#include "ores.shell/app/commands/ore/ore_file_category_commands.hpp"
#include "ores.shell/app/commands/ore/ore_file_commands.hpp"
#include "ores.shell/app/commands/ore/ore_file_version_commands.hpp"
#include "ores.shell/app/commands/ore/ore_parameter_commands.hpp"
#include "ores.shell/app/commands/ore/ore_parameter_setting_value_set_commands.hpp"
#include "ores.shell/app/commands/ore/ore_parameter_settings_commands.hpp"
#include "ores.shell/app/commands/ore/ore_parameter_value_domain_commands.hpp"
#include "ores.shell/app/commands/ore/ore_parameter_value_set_catalogue_commands.hpp"
#include "ores.shell/app/commands/ore/ore_parameter_value_set_commands.hpp"
#include "ores.shell/app/commands/ore/ore_parameter_value_set_value_commands.hpp"
#include "ores.shell/app/commands/provision_commands.hpp"
#include "ores.shell/app/commands/rbac_commands.hpp"
#include "ores.shell/app/commands/refdata/refdata_commands.hpp"
#include "ores.shell/app/commands/reporting/analytic_type_commands.hpp"
#include "ores.shell/app/commands/reporting/comparison_signoff_commands.hpp"
#include "ores.shell/app/commands/reporting/concurrency_policy_commands.hpp"
#include "ores.shell/app/commands/reporting/configuration_analytic_parameter_commands.hpp"
#include "ores.shell/app/commands/reporting/configuration_commands.hpp"
#include "ores.shell/app/commands/reporting/configuration_market_binding_commands.hpp"
#include "ores.shell/app/commands/reporting/configuration_parameter_commands.hpp"
#include "ores.shell/app/commands/reporting/configuration_type_commands.hpp"
#include "ores.shell/app/commands/reporting/cut_approval_detail_commands.hpp"
#include "ores.shell/app/commands/reporting/cut_commands.hpp"
#include "ores.shell/app/commands/reporting/cut_family_commands.hpp"
#include "ores.shell/app/commands/reporting/cut_gap_commands.hpp"
#include "ores.shell/app/commands/reporting/cut_kind_commands.hpp"
#include "ores.shell/app/commands/reporting/cut_resolution_rule_commands.hpp"
#include "ores.shell/app/commands/reporting/engine_settings_building_commands.hpp"
#include "ores.shell/app/commands/reporting/engine_settings_change_commands.hpp"
#include "ores.shell/app/commands/reporting/engine_settings_commands.hpp"
#include "ores.shell/app/commands/reporting/engine_settings_execution_commands.hpp"
#include "ores.shell/app/commands/reporting/engine_settings_fixings_commands.hpp"
#include "ores.shell/app/commands/reporting/engine_settings_group_commands.hpp"
#include "ores.shell/app/commands/reporting/engine_settings_group_setting_commands.hpp"
#include "ores.shell/app/commands/reporting/file_type_commands.hpp"
#include "ores.shell/app/commands/reporting/pricing_engines_commands.hpp"
#include "ores.shell/app/commands/reporting/report_configuration_commands.hpp"
#include "ores.shell/app/commands/reporting/report_definition_commands.hpp"
#include "ores.shell/app/commands/reporting/report_error_event_commands.hpp"
#include "ores.shell/app/commands/reporting/report_error_scope_commands.hpp"
#include "ores.shell/app/commands/reporting/report_instance_commands.hpp"
#include "ores.shell/app/commands/reporting/report_instance_kind_commands.hpp"
#include "ores.shell/app/commands/reporting/report_member_commands.hpp"
#include "ores.shell/app/commands/reporting/report_operations_operations_commands.hpp"
#include "ores.shell/app/commands/reporting/report_trigger_type_commands.hpp"
#include "ores.shell/app/commands/reporting/report_type_commands.hpp"
#include "ores.shell/app/commands/reporting/report_type_configuration_type_commands.hpp"
#include "ores.shell/app/commands/reporting/run_comparison_operations_commands.hpp"
#include "ores.shell/app/commands/scheduler_commands.hpp"
#include "ores.shell/app/commands/script_commands.hpp"
#include "ores.shell/app/commands/storage/storage_commands.hpp"
#include "ores.shell/app/commands/synthetic/synthetic_entity_commands.hpp"
#include "ores.shell/app/commands/synthetic_commands.hpp"
#include "ores.shell/app/commands/trading/trading_commands.hpp"
#include "ores.shell/app/commands/variability/system_setting_commands.hpp"
#include "ores.shell/app/commands/vault/consumer_commands.hpp"
#include "ores.shell/app/commands/vault/secret_commands.hpp"
#include "ores.shell/app/commands/workflow/workflow_instance_commands.hpp"
#include "ores.shell/app/commands/workflow/workflow_operations_commands.hpp"
#include "ores.shell/app/commands/workflow/workflow_run_commands.hpp"
#include "ores.shell/app/commands/workflow/workflow_step_commands.hpp"
#include "ores.shell/app/shell_root_menu.hpp"
#include "ores.utility/streaming/std_vector.hpp" // IWYU pragma: keep.
#include "ores.utility/version/version.hpp"
#include <chrono>
#include <cli/cli.h>
#include <cli/clifilesession.h>
#include <iostream>

namespace ores::shell::app {

using namespace ores::logging;

repl::repl(ores::nats::service::nats_client& session,
           nats::config::nats_options connection_template)
    : session_(session)
    , connection_template_(std::move(connection_template)) {
    ORES_LOG_SEV(lg(), info) << "REPL created.";
}

void repl::run() {
    run(std::cin, std::cout);
}

void repl::run(std::istream& in, std::ostream& out) {
    ORES_LOG_SEV(lg(), info) << "REPL session started.";
    display_welcome(out);
    auto cli_instance = setup_menus();
    cli::CliFileSession session(*cli_instance, in, out);
    active_session_ = &session;
    session.Start();
    active_session_ = nullptr;
    cleanup();
    ORES_LOG_SEV(lg(), info) << "REPL session ended.";
}

std::unique_ptr<cli::Cli> repl::setup_menus() {
    // The shell's own root, which owns every name under it and collects
    // the verbs a unit contributes to a menu another unit owns.
    auto root = std::make_unique<shell_root_menu>();

    using namespace commands;
    dq_commands::register_commands(*root, session_);
    connection_commands::register_commands(*root, session_, connection_template_);
    trading_commands::register_commands(*root, session_);
    iam_commands::register_commands(*root, session_, pagination_);
    assets_commands::register_commands(*root, session_);
    refdata_commands::register_commands(*root, session_);
    analytics_commands::register_commands(*root, session_);
    storage_commands::register_commands(*root, session_);
    secret_commands::register_commands(*root, session_);
    consumer_commands::register_commands(*root, session_);
    accounts_commands::register_commands(*root, session_, pagination_);
    system_setting_commands::register_commands(*root, session_);
    concurrency_policy_commands::register_commands(*root, session_);
    configuration_analytic_parameter_commands::register_commands(*root, session_);
    report_definition_commands::register_commands(*root, session_);
    ore_parameter_settings_commands::register_commands(*root, session_);
    ore_parameter_setting_value_set_commands::register_commands(*root, session_);
    ore_parameter_value_set_catalogue_commands::register_commands(*root, session_);
    ore_parameter_value_set_commands::register_commands(*root, session_);
    ore_parameter_value_set_value_commands::register_commands(*root, session_);
    pricing_engines_commands::register_commands(*root, session_);
    report_instance_commands::register_commands(*root, session_);
    report_type_configuration_type_commands::register_commands(*root, session_);
    report_member_commands::register_commands(*root, session_);
    report_trigger_type_commands::register_commands(*root, session_);
    report_instance_kind_commands::register_commands(*root, session_);
    report_configuration_commands::register_commands(*root, session_);
    ore_parameter_value_domain_commands::register_commands(*root, session_);
    ore_parameter_commands::register_commands(*root, session_);
    file_type_commands::register_commands(*root, session_);
    ore_file_category_commands::register_commands(*root, session_);
    ore_file_commands::register_commands(*root, session_);
    ore_file_version_commands::register_commands(*root, session_);
    engine_settings_fixings_commands::register_commands(*root, session_);
    engine_settings_execution_commands::register_commands(*root, session_);
    engine_settings_building_commands::register_commands(*root, session_);
    engine_settings_commands::register_commands(*root, session_);
    engine_settings_change_commands::register_commands(*root, session_);
    engine_settings_group_commands::register_commands(*root, session_);
    engine_settings_group_setting_commands::register_commands(*root, session_);
    configuration_type_commands::register_commands(*root, session_);
    configuration_parameter_commands::register_commands(*root, session_);
    configuration_commands::register_commands(*root, session_);
    analytic_type_commands::register_commands(*root, session_);
    report_error_event_commands::register_commands(*root, session_);
    report_error_scope_commands::register_commands(*root, session_);
    configuration_market_binding_commands::register_commands(*root, session_);
    report_type_commands::register_commands(*root, session_);
    report_operations_operations_commands::register_commands(*root, session_);
    run_comparison_operations_commands::register_commands(*root, session_);
    cut_family_commands::register_commands(*root, session_);
    cut_resolution_rule_commands::register_commands(*root, session_);
    cut_kind_commands::register_commands(*root, session_);
    cut_commands::register_commands(*root, session_);
    cut_approval_detail_commands::register_commands(*root, session_);
    comparison_signoff_commands::register_commands(*root, session_);
    cut_gap_commands::register_commands(*root, session_);
    event_channel_commands::register_commands(*root, session_);
    rbac_commands::register_commands(*root, session_, pagination_);
    role_request_operations_operations_commands::register_commands(*root, session_);
    approval_operations_operations_commands::register_commands(*root, session_);
    role_grant_request_commands::register_commands(*root, session_);
    role_grant_request_role_commands::register_commands(*root, session_);
    navigation_commands::register_commands(*root, pagination_);
    history_commands::register_commands(*root, session_);
    script_commands::register_commands(*root, active_session_);
    bundles_commands::register_commands(*root, session_);
    workflow_instance_commands::register_commands(*root, session_);
    workflow_step_commands::register_commands(*root, session_);
    workflow_operations_commands::register_commands(*root, session_);
    workflow_run_commands::register_commands(*root, session_);
    approval_kind_commands::register_commands(*root, session_);
    hold_reason_commands::register_commands(*root, session_);
    approval_part_commands::register_commands(*root, session_);
    approval_policy_commands::register_commands(*root, session_);
    approval_request_part_commands::register_commands(*root, session_);
    approval_kind_part_commands::register_commands(*root, session_);
    approval_request_state_commands::register_commands(*root, session_);
    approval_decision_type_commands::register_commands(*root, session_);
    approval_request_commands::register_commands(*root, session_);
    approval_decision_commands::register_commands(*root, session_);
    notification_kind_commands::register_commands(*root, session_);
    notification_operations_commands::register_commands(*root, session_);
    notification_channel_commands::register_commands(*root, session_);
    notification_commands::register_commands(*root, session_);
    notification_argument_commands::register_commands(*root, session_);
    notification_recipient_commands::register_commands(*root, session_);
    notification_delivery_commands::register_commands(*root, session_);
    notification_preference_commands::register_commands(*root, session_);
    scheduler_commands::register_commands(*root, session_);
    lei_commands::register_commands(*root, session_);
    compute_commands::register_commands(*root, session_);
    app_commands::register_commands(*root, session_);
    app_version_commands::register_commands(*root, session_);
    app_default_commands::register_commands(*root, session_);
    app_version_expected_change_commands::register_commands(*root, session_);
    app_version_platform_commands::register_commands(*root, session_);
    batch_commands::register_commands(*root, session_);
    host_commands::register_commands(*root, session_);
    platform_commands::register_commands(*root, session_);
    result_commands::register_commands(*root, session_);
    workunit_commands::register_commands(*root, session_);
    marketdata_commands::register_commands(*root, session_);
    curve_publish_operations_operations_commands::register_commands(*root, session_);
    fx_forward_operation_operations_commands::register_commands(*root, session_);
    fx_vol_surface_operation_operations_commands::register_commands(*root, session_);
    ir_vol_surface_operation_operations_commands::register_commands(*root, session_);
    produced_object_operation_operations_commands::register_commands(*root, session_);
    provider_terms_operations_operations_commands::register_commands(*root, session_);
    public_terms_commands::register_commands(*root, session_);
    surface_resolution_operation_operations_commands::register_commands(*root, session_);
    synthetic_commands::register_commands(*root, session_);
    synthetic_entity_commands::register_commands(*root, session_);
    provision_commands::register_commands(*root, session_);

    // Every unit has registered, so the verbs each contributes to
    // another unit's menu can be added. Applied here rather than as the
    // menus are inserted, so the order the units register in cannot
    // decide whether an extension reaches its menu.
    root->apply_extensions();

    auto cli_instance = std::make_unique<cli::Cli>(std::move(root));
    cli_instance->ExitAction([](auto& out) { out << "Bye!" << std::endl; });

    // Route cli-level errors through command_feedback so scripts abort
    // on unknown commands and uncaught exceptions too.
    cli_instance->WrongCommandHandler([](std::ostream& out, const std::string& cmd) {
        fail(out) << "Wrong command: " << cmd << std::endl;
    });
    cli_instance->StdExceptionHandler(
        [](std::ostream& out, const std::string& cmd, const std::exception& e) {
            fail(out) << "Command failed: " << cmd << " (" << e.what() << ")" << std::endl;
        });
    return cli_instance;
}

void repl::display_welcome(std::ostream& out) const {
    out << "ORE Studio Shell REPL v" << ORES_VERSION << std::endl;
    out << "Type 'help' for available commands, 'exit' to quit." << std::endl;
    out << std::endl;
}

void repl::cleanup() {
    if (!session_.is_connected()) {
        ORES_LOG_SEV(lg(), debug) << "Not connected, skipping cleanup.";
        return;
    }
    if (session_.is_logged_in()) {
        ORES_LOG_SEV(lg(), debug) << "Sending logout request before exit.";
        try {
            std::ignore = session_.authenticated_request(
                iam::messaging::logout_request::nats_subject,
                ores::nats::default_wire_codec().encode(iam::messaging::logout_request{}),
                std::chrono::seconds(30));
            ORES_LOG_SEV(lg(), info) << "Logged out successfully.";
        } catch (const std::exception& e) {
            ORES_LOG_SEV(lg(), warn) << "Logout request failed during cleanup: " << e.what();
        }
        session_.clear_auth();
    }
    ORES_LOG_SEV(lg(), debug) << "Disconnecting from server.";
    session_.disconnect();
}

}
