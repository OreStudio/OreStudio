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
    "app/commands/synthetic/calibration_fallback_commands.cpp"
    "app/commands/synthetic/cap_floor_vol_surface_feed_commands.cpp"
    "app/commands/synthetic/cap_floor_vol_view_commands.cpp"
    "app/commands/synthetic/folder_commands.cpp"
    "app/commands/synthetic/fx_spot_fixing_item_commands.cpp"
    "app/commands/synthetic/fx_spot_generation_config_commands.cpp"
    "app/commands/synthetic/fx_vol_surface_feed_commands.cpp"
    "app/commands/synthetic/fx_vol_surface_feed_expiry_commands.cpp"
    "app/commands/synthetic/fx_vol_view_commands.cpp"
    "app/commands/synthetic/gmm_component_commands.cpp"
    "app/commands/synthetic/ir_curve_generation_config_commands.cpp"
    "app/commands/synthetic/ir_curve_generation_config_process_parameter_value_commands.cpp"
    "app/commands/synthetic/ir_curve_index_family_commands.cpp"
    "app/commands/synthetic/ir_curve_template_entry_commands.cpp"
    "app/commands/synthetic/market_data_generation_config_commands.cpp"
    "app/commands/synthetic/market_data_provider_commands.cpp"
    "app/commands/synthetic/stopped_feed_node_commands.cpp"
    "app/commands/synthetic/swaption_vol_surface_feed_commands.cpp"
    "app/commands/synthetic/swaption_vol_view_commands.cpp"
    "app/commands/synthetic/trade_generation_book_commands.cpp"
    "app/commands/synthetic/trade_generation_config_commands.cpp"
    "app/commands/synthetic/trade_generation_counterparty_commands.cpp"
    "app/commands/synthetic/trade_generation_trade_type_commands.cpp"
    "app/commands/synthetic/variance_calibration_commands.cpp"
    "app/commands/synthetic/variance_calibration_input_commands.cpp"
    "app/commands/synthetic/variance_calibration_input_point_commands.cpp"
    "app/commands/synthetic/vol_contributor_commands.cpp"
    "app/commands/synthetic/yield_curve_process_parameter_definition_commands.cpp"
    "app/commands/synthetic/yield_curve_process_type_commands.cpp"
)

# The headers are listed for the install and IDE targets.
set(HEADERS
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.shell/app/commands/synthetic/calibration_fallback_commands.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.shell/app/commands/synthetic/cap_floor_vol_surface_feed_commands.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.shell/app/commands/synthetic/cap_floor_vol_view_commands.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.shell/app/commands/synthetic/folder_commands.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.shell/app/commands/synthetic/fx_spot_fixing_item_commands.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.shell/app/commands/synthetic/fx_spot_generation_config_commands.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.shell/app/commands/synthetic/fx_vol_surface_feed_commands.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.shell/app/commands/synthetic/fx_vol_surface_feed_expiry_commands.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.shell/app/commands/synthetic/fx_vol_view_commands.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.shell/app/commands/synthetic/gmm_component_commands.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.shell/app/commands/synthetic/ir_curve_generation_config_commands.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.shell/app/commands/synthetic/ir_curve_generation_config_process_parameter_value_commands.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.shell/app/commands/synthetic/ir_curve_index_family_commands.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.shell/app/commands/synthetic/ir_curve_template_entry_commands.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.shell/app/commands/synthetic/market_data_generation_config_commands.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.shell/app/commands/synthetic/market_data_provider_commands.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.shell/app/commands/synthetic/stopped_feed_node_commands.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.shell/app/commands/synthetic/swaption_vol_surface_feed_commands.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.shell/app/commands/synthetic/swaption_vol_view_commands.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.shell/app/commands/synthetic/trade_generation_book_commands.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.shell/app/commands/synthetic/trade_generation_config_commands.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.shell/app/commands/synthetic/trade_generation_counterparty_commands.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.shell/app/commands/synthetic/trade_generation_trade_type_commands.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.shell/app/commands/synthetic/variance_calibration_commands.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.shell/app/commands/synthetic/variance_calibration_input_commands.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.shell/app/commands/synthetic/variance_calibration_input_point_commands.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.shell/app/commands/synthetic/vol_contributor_commands.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.shell/app/commands/synthetic/yield_curve_process_parameter_definition_commands.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.shell/app/commands/synthetic/yield_curve_process_type_commands.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.shell/ores.shell.synthetic.hpp"
)
