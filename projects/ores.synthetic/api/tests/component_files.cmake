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
    "calibration_fallback_codec_roundtrip_tests.cpp"
    "calibration_fallback_protocol_codec_roundtrip_tests.cpp"
    "calibration_policy_codec_roundtrip_tests.cpp"
    "calibration_policy_protocol_codec_roundtrip_tests.cpp"
    "calibration_provider_order_codec_roundtrip_tests.cpp"
    "calibration_provider_order_protocol_codec_roundtrip_tests.cpp"
    "codec_wire_bytes_tests.cpp"
    "convert_fx_mixture_protocol_codec_roundtrip_tests.cpp"
    "convert_fx_simple_protocol_codec_roundtrip_tests.cpp"
    "convert_ir_parameters_protocol_codec_roundtrip_tests.cpp"
    "domain_curve_template_validation_tests.cpp"
    "domain_generation_options_tests.cpp"
    "domain_synthetic_catalog_tests.cpp"
    "domain_yield_curve_process_parameter_mapping_tests.cpp"
    "fault_operation_protocol_codec_roundtrip_tests.cpp"
    "feed_config_protocol_codec_roundtrip_tests.cpp"
    "feed_factory_tests.cpp"
    "feed_filter_tests.cpp"
    "feed_overview_protocol_codec_roundtrip_tests.cpp"
    "feed_overview_tests.cpp"
    "feed_selection_protocol_codec_roundtrip_tests.cpp"
    "feeds_derived_fx_vol_tests.cpp"
    "feeds_derived_ir_vol_tests.cpp"
    "feeds_expected_market_data_tests.cpp"
    "feeds_fixing_calibration_tests.cpp"
    "feeds_fx_vol_surface_emitter_tests.cpp"
    "feeds_fx_vol_surface_feed_tests.cpp"
    "feeds_fx_vol_surface_round_trip_tests.cpp"
    "feeds_fx_vol_surface_tick_tests.cpp"
    "feeds_generator_outputs_tests.cpp"
    "feeds_index_fixing_feed_tests.cpp"
    "feeds_index_fixings_tests.cpp"
    "feeds_ir_curve_board_points_tests.cpp"
    "feeds_ir_curve_index_rate_tests.cpp"
    "feeds_ir_curve_xccy_basis_tests.cpp"
    "feeds_publish_subject_tests.cpp"
    "feeds_swaption_vol_surface_emitter_tests.cpp"
    "feeds_variance_calibration_tests.cpp"
    "folder_codec_roundtrip_tests.cpp"
    "folder_protocol_codec_roundtrip_tests.cpp"
    "fx_mixture_conversion_tests.cpp"
    "fx_simple_conversion_tests.cpp"
    "fx_spot_fixing_item_codec_roundtrip_tests.cpp"
    "fx_spot_fixing_item_protocol_codec_roundtrip_tests.cpp"
    "fx_spot_generation_config_codec_roundtrip_tests.cpp"
    "fx_spot_generation_config_protocol_codec_roundtrip_tests.cpp"
    "fx_vol_contributor_codec_roundtrip_tests.cpp"
    "fx_vol_contributor_protocol_codec_roundtrip_tests.cpp"
    "fx_vol_surface_feed_codec_roundtrip_tests.cpp"
    "fx_vol_surface_feed_expiry_codec_roundtrip_tests.cpp"
    "fx_vol_surface_feed_expiry_protocol_codec_roundtrip_tests.cpp"
    "fx_vol_surface_feed_protocol_codec_roundtrip_tests.cpp"
    "fx_vol_view_codec_roundtrip_tests.cpp"
    "fx_vol_view_protocol_codec_roundtrip_tests.cpp"
    "gmm_component_codec_roundtrip_tests.cpp"
    "gmm_component_protocol_codec_roundtrip_tests.cpp"
    "ir_curve_generation_config_codec_roundtrip_tests.cpp"
    "ir_curve_generation_config_process_parameter_value_codec_roundtrip_tests.cpp"
    "ir_curve_generation_config_process_parameter_value_protocol_codec_roundtrip_tests.cpp"
    "ir_curve_generation_config_protocol_codec_roundtrip_tests.cpp"
    "ir_curve_index_family_codec_roundtrip_tests.cpp"
    "ir_curve_index_family_protocol_codec_roundtrip_tests.cpp"
    "ir_curve_operations_protocol_codec_roundtrip_tests.cpp"
    "ir_curve_template_entry_codec_roundtrip_tests.cpp"
    "ir_curve_template_entry_protocol_codec_roundtrip_tests.cpp"
    "ir_parameter_conversion_tests.cpp"
    "latent_checks_tests.cpp"
    "latent_market_protocol_codec_roundtrip_tests.cpp"
    "main.cpp"
    "market_data_generation_config_codec_roundtrip_tests.cpp"
    "market_data_generation_config_protocol_codec_roundtrip_tests.cpp"
    "market_data_provider_codec_roundtrip_tests.cpp"
    "market_data_provider_protocol_codec_roundtrip_tests.cpp"
    "market_regime_protocol_codec_roundtrip_tests.cpp"
    "simulate_fx_spot_paths_protocol_codec_roundtrip_tests.cpp"
    "stopped_feed_node_codec_roundtrip_tests.cpp"
    "stopped_feed_node_protocol_codec_roundtrip_tests.cpp"
    "trade_generation_book_codec_roundtrip_tests.cpp"
    "trade_generation_book_protocol_codec_roundtrip_tests.cpp"
    "trade_generation_config_codec_roundtrip_tests.cpp"
    "trade_generation_config_protocol_codec_roundtrip_tests.cpp"
    "trade_generation_counterparty_codec_roundtrip_tests.cpp"
    "trade_generation_counterparty_protocol_codec_roundtrip_tests.cpp"
    "trade_generation_trade_type_codec_roundtrip_tests.cpp"
    "trade_generation_trade_type_protocol_codec_roundtrip_tests.cpp"
    "variance_calibration_codec_roundtrip_tests.cpp"
    "variance_calibration_input_codec_roundtrip_tests.cpp"
    "variance_calibration_input_point_codec_roundtrip_tests.cpp"
    "variance_calibration_input_point_protocol_codec_roundtrip_tests.cpp"
    "variance_calibration_input_protocol_codec_roundtrip_tests.cpp"
    "variance_calibration_protocol_codec_roundtrip_tests.cpp"
    "yield_curve_process_parameter_definition_codec_roundtrip_tests.cpp"
    "yield_curve_process_parameter_definition_protocol_codec_roundtrip_tests.cpp"
    "yield_curve_process_type_codec_roundtrip_tests.cpp"
    "yield_curve_process_type_protocol_codec_roundtrip_tests.cpp"
)
