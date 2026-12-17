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
# Template: cmake_component_files_src.mustache
# To modify, update the template and regenerate.
set(files
    "app/application.cpp"
    "app/host.cpp"
    "config/options.cpp"
    "config/parser.cpp"
    "derived_fx_vol_adapter.cpp"
    "derived_ir_vol_adapter.cpp"
    "feed_kind_registry.cpp"
    "fixing_inputs.cpp"
    "main.cpp"
    "messaging/calibration_fallback_event_registrar.cpp"
    "messaging/calibration_policy_event_registrar.cpp"
    "messaging/calibration_provider_order_event_registrar.cpp"
    "messaging/cap_floor_vol_surface_feed_event_registrar.cpp"
    "messaging/cap_floor_vol_view_event_registrar.cpp"
    "messaging/event_registrar.cpp"
    "messaging/folder_event_registrar.cpp"
    "messaging/fx_spot_fixing_item_event_registrar.cpp"
    "messaging/fx_spot_generation_config_event_registrar.cpp"
    "messaging/fx_vol_surface_feed_event_registrar.cpp"
    "messaging/fx_vol_surface_feed_expiry_event_registrar.cpp"
    "messaging/fx_vol_view_event_registrar.cpp"
    "messaging/gmm_component_event_registrar.cpp"
    "messaging/ir_curve_generation_config_event_registrar.cpp"
    "messaging/ir_curve_generation_config_process_parameter_value_event_registrar.cpp"
    "messaging/ir_curve_index_family_event_registrar.cpp"
    "messaging/ir_curve_template_entry_event_registrar.cpp"
    "messaging/market_data_generation_config_event_registrar.cpp"
    "messaging/market_data_provider_event_registrar.cpp"
    "messaging/provisioning_step_registrar.cpp"
    "messaging/stopped_feed_node_event_registrar.cpp"
    "messaging/swaption_vol_surface_feed_event_registrar.cpp"
    "messaging/swaption_vol_view_event_registrar.cpp"
    "messaging/trade_generation_book_event_registrar.cpp"
    "messaging/trade_generation_config_event_registrar.cpp"
    "messaging/trade_generation_counterparty_event_registrar.cpp"
    "messaging/trade_generation_trade_type_event_registrar.cpp"
    "messaging/variance_calibration_event_registrar.cpp"
    "messaging/variance_calibration_input_event_registrar.cpp"
    "messaging/variance_calibration_input_point_event_registrar.cpp"
    "messaging/vol_contributor_event_registrar.cpp"
    "messaging/yield_curve_process_parameter_definition_event_registrar.cpp"
    "messaging/yield_curve_process_type_event_registrar.cpp"
    "registrar.cpp"
    "simulator_adapter.cpp"
)

# The headers are listed for the install and IDE targets.
set(HEADERS
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.synthetic.service/app/application.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.synthetic.service/app/application_exception.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.synthetic.service/app/host.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.synthetic.service/config/options.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.synthetic.service/config/parser.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.synthetic.service/config/parser_exception.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.synthetic.service/export.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.synthetic.service/messaging/calibration_fallback_event_registrar.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.synthetic.service/messaging/calibration_policy_event_registrar.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.synthetic.service/messaging/calibration_provider_order_event_registrar.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.synthetic.service/messaging/cap_floor_vol_surface_feed_event_registrar.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.synthetic.service/messaging/cap_floor_vol_view_event_registrar.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.synthetic.service/messaging/event_registrar.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.synthetic.service/messaging/folder_event_registrar.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.synthetic.service/messaging/fx_spot_fixing_item_event_registrar.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.synthetic.service/messaging/fx_spot_generation_config_event_registrar.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.synthetic.service/messaging/fx_vol_surface_feed_event_registrar.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.synthetic.service/messaging/fx_vol_surface_feed_expiry_event_registrar.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.synthetic.service/messaging/fx_vol_view_event_registrar.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.synthetic.service/messaging/gmm_component_event_registrar.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.synthetic.service/messaging/ir_curve_generation_config_event_registrar.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.synthetic.service/messaging/ir_curve_generation_config_process_parameter_value_event_registrar.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.synthetic.service/messaging/ir_curve_index_family_event_registrar.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.synthetic.service/messaging/ir_curve_template_entry_event_registrar.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.synthetic.service/messaging/market_data_generation_config_event_registrar.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.synthetic.service/messaging/market_data_provider_event_registrar.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.synthetic.service/messaging/provisioning_step_handler.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.synthetic.service/messaging/provisioning_step_registrar.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.synthetic.service/messaging/stopped_feed_node_event_registrar.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.synthetic.service/messaging/swaption_vol_surface_feed_event_registrar.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.synthetic.service/messaging/swaption_vol_view_event_registrar.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.synthetic.service/messaging/trade_generation_book_event_registrar.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.synthetic.service/messaging/trade_generation_config_event_registrar.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.synthetic.service/messaging/trade_generation_counterparty_event_registrar.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.synthetic.service/messaging/trade_generation_trade_type_event_registrar.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.synthetic.service/messaging/variance_calibration_event_registrar.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.synthetic.service/messaging/variance_calibration_input_event_registrar.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.synthetic.service/messaging/variance_calibration_input_point_event_registrar.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.synthetic.service/messaging/vol_contributor_event_registrar.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.synthetic.service/messaging/yield_curve_process_parameter_definition_event_registrar.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.synthetic.service/messaging/yield_curve_process_type_event_registrar.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.synthetic.service/ores.synthetic.service.hpp"
)
