# -*- mode: cmake; cmake-tab-width: 4; indent-tabs-mode: nil -*-
#
# Copyright (C) 2026 Marco Craveiro <marco.craveiro@gmail.com>
#
# This program is free software; you can redistribute it and/or modify it under
# the terms of the GNU General Public License as published by the Free Software
# Foundation; either version 3 of the License, or (at your option) any later
# version.
#
# This program is distributed in the hope that it will be useful, but WITHOUT
# ANY WARRANTY; without even the implied warranty of MERCHANTABILITY or FITNESS
# FOR A PARTICULAR PURPOSE. See the GNU General Public License for more
# details.
#
# You should have received a copy of the GNU General Public License along with
# this program; if not, write to the Free Software Foundation, Inc., 51
# Franklin Street, Fifth Floor, Boston, MA 02110-1301, USA.
#
# AUTO-GENERATED FILE - DO NOT EDIT MANUALLY
# Template: cmake_component_files_tests.mustache
# To modify, update the template and regenerate.
set(files
    "analytic_type_codec_roundtrip_tests.cpp"
    "analytic_type_protocol_codec_roundtrip_tests.cpp"
    "codec_wire_bytes_tests.cpp"
    "concurrency_policy_codec_roundtrip_tests.cpp"
    "concurrency_policy_protocol_codec_roundtrip_tests.cpp"
    "configuration_analytic_codec_roundtrip_tests.cpp"
    "configuration_analytic_parameter_codec_roundtrip_tests.cpp"
    "configuration_analytic_parameter_protocol_codec_roundtrip_tests.cpp"
    "configuration_analytic_protocol_codec_roundtrip_tests.cpp"
    "configuration_codec_roundtrip_tests.cpp"
    "configuration_market_binding_codec_roundtrip_tests.cpp"
    "configuration_market_binding_protocol_codec_roundtrip_tests.cpp"
    "configuration_parameter_codec_roundtrip_tests.cpp"
    "configuration_parameter_protocol_codec_roundtrip_tests.cpp"
    "configuration_protocol_codec_roundtrip_tests.cpp"
    "configuration_type_codec_roundtrip_tests.cpp"
    "configuration_type_protocol_codec_roundtrip_tests.cpp"
    "cut_approval_detail_codec_roundtrip_tests.cpp"
    "cut_approval_detail_protocol_codec_roundtrip_tests.cpp"
    "cut_codec_roundtrip_tests.cpp"
    "cut_family_codec_roundtrip_tests.cpp"
    "cut_family_protocol_codec_roundtrip_tests.cpp"
    "cut_gap_codec_roundtrip_tests.cpp"
    "cut_gap_protocol_codec_roundtrip_tests.cpp"
    "cut_kind_codec_roundtrip_tests.cpp"
    "cut_kind_protocol_codec_roundtrip_tests.cpp"
    "cut_protocol_codec_roundtrip_tests.cpp"
    "cut_resolution_rule_codec_roundtrip_tests.cpp"
    "cut_resolution_rule_protocol_codec_roundtrip_tests.cpp"
    "domain_concurrency_policy_tests.cpp"
    "domain_file_type_lookup_tests.cpp"
    "domain_report_definition_template_tests.cpp"
    "domain_report_definition_tests.cpp"
    "domain_report_instance_tests.cpp"
    "domain_report_type_tests.cpp"
    "domain_run_phase_tests.cpp"
    "engine_settings_building_codec_roundtrip_tests.cpp"
    "engine_settings_building_protocol_codec_roundtrip_tests.cpp"
    "engine_settings_change_codec_roundtrip_tests.cpp"
    "engine_settings_change_protocol_codec_roundtrip_tests.cpp"
    "engine_settings_codec_roundtrip_tests.cpp"
    "engine_settings_execution_codec_roundtrip_tests.cpp"
    "engine_settings_execution_protocol_codec_roundtrip_tests.cpp"
    "engine_settings_fixings_codec_roundtrip_tests.cpp"
    "engine_settings_fixings_protocol_codec_roundtrip_tests.cpp"
    "engine_settings_group_codec_roundtrip_tests.cpp"
    "engine_settings_group_protocol_codec_roundtrip_tests.cpp"
    "engine_settings_group_setting_codec_roundtrip_tests.cpp"
    "engine_settings_group_setting_protocol_codec_roundtrip_tests.cpp"
    "engine_settings_proposal_operations_protocol_codec_roundtrip_tests.cpp"
    "engine_settings_protocol_codec_roundtrip_tests.cpp"
    "file_type_codec_roundtrip_tests.cpp"
    "file_type_protocol_codec_roundtrip_tests.cpp"
    "generators_tests.cpp"
    "main.cpp"
    "report_address_market_readiness_codec_roundtrip_tests.cpp"
    "report_address_market_readiness_protocol_codec_roundtrip_tests.cpp"
    "report_cashflow_codec_roundtrip_tests.cpp"
    "report_cashflow_protocol_codec_roundtrip_tests.cpp"
    "report_configuration_codec_roundtrip_tests.cpp"
    "report_configuration_protocol_codec_roundtrip_tests.cpp"
    "report_definition_codec_roundtrip_tests.cpp"
    "report_definition_protocol_codec_roundtrip_tests.cpp"
    "report_error_event_codec_roundtrip_tests.cpp"
    "report_error_event_protocol_codec_roundtrip_tests.cpp"
    "report_error_scope_codec_roundtrip_tests.cpp"
    "report_error_scope_protocol_codec_roundtrip_tests.cpp"
    "report_instance_codec_roundtrip_tests.cpp"
    "report_instance_kind_codec_roundtrip_tests.cpp"
    "report_instance_kind_protocol_codec_roundtrip_tests.cpp"
    "report_instance_protocol_codec_roundtrip_tests.cpp"
    "report_member_codec_roundtrip_tests.cpp"
    "report_member_protocol_codec_roundtrip_tests.cpp"
    "report_metric_codec_roundtrip_tests.cpp"
    "report_metric_protocol_codec_roundtrip_tests.cpp"
    "report_operations_protocol_codec_roundtrip_tests.cpp"
    "report_run_market_readiness_codec_roundtrip_tests.cpp"
    "report_run_market_readiness_protocol_codec_roundtrip_tests.cpp"
    "report_text_value_codec_roundtrip_tests.cpp"
    "report_text_value_protocol_codec_roundtrip_tests.cpp"
    "report_trade_market_gap_codec_roundtrip_tests.cpp"
    "report_trade_market_gap_protocol_codec_roundtrip_tests.cpp"
    "report_trade_market_readiness_codec_roundtrip_tests.cpp"
    "report_trade_market_readiness_protocol_codec_roundtrip_tests.cpp"
    "report_trigger_event_codec_roundtrip_tests.cpp"
    "report_trigger_type_codec_roundtrip_tests.cpp"
    "report_trigger_type_protocol_codec_roundtrip_tests.cpp"
    "report_type_codec_roundtrip_tests.cpp"
    "report_type_configuration_type_codec_roundtrip_tests.cpp"
    "report_type_configuration_type_protocol_codec_roundtrip_tests.cpp"
    "report_type_protocol_codec_roundtrip_tests.cpp"
    "risk_report_config_codec_roundtrip_tests.cpp"
    "run_document_protocol_codec_roundtrip_tests.cpp"
    "run_result_codec_roundtrip_tests.cpp"
    "run_result_protocol_codec_roundtrip_tests.cpp"
    "workflow_report_execution_tests.cpp"
)
