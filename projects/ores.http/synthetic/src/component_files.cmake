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
    "routes/synthetic/calibration_routes.cpp"
    "routes/synthetic/cap_floor_vol_surface_feed_web_routes.cpp"
    "routes/synthetic/cap_floor_vol_view_web_routes.cpp"
    "routes/synthetic/feed_key_routes.cpp"
    "routes/synthetic/feed_operation_routes.cpp"
    "routes/synthetic/feed_tick_buffers.cpp"
    "routes/synthetic/feed_tick_routes.cpp"
    "routes/synthetic/folder_web_routes.cpp"
    "routes/synthetic/fx_spot_generation_config_web_routes.cpp"
    "routes/synthetic/fx_vol_surface_feed_expiry_web_routes.cpp"
    "routes/synthetic/fx_vol_surface_feed_web_routes.cpp"
    "routes/synthetic/fx_vol_view_web_routes.cpp"
    "routes/synthetic/gmm_component_web_routes.cpp"
    "routes/synthetic/ir_curve_coverage.cpp"
    "routes/synthetic/ir_curve_generation_config_process_parameter_value_web_routes.cpp"
    "routes/synthetic/ir_curve_generation_config_web_routes.cpp"
    "routes/synthetic/ir_curve_index_family_routes.cpp"
    "routes/synthetic/ir_curve_index_family_web_routes.cpp"
    "routes/synthetic/ir_curve_template_entry_web_routes.cpp"
    "routes/synthetic/market_data_generation_config_web_routes.cpp"
    "routes/synthetic/market_data_provider_web_routes.cpp"
    "routes/synthetic/market_regime_routes.cpp"
    "routes/synthetic/process_preview_routes.cpp"
    "routes/synthetic/swaption_vol_surface_feed_web_routes.cpp"
    "routes/synthetic/swaption_vol_view_web_routes.cpp"
    "routes/synthetic/synthetic_routes.cpp"
    "routes/synthetic/variance_calibration_input_point_web_routes.cpp"
    "routes/synthetic/variance_calibration_input_web_routes.cpp"
    "routes/synthetic/variance_calibration_web_routes.cpp"
    "routes/synthetic/vol_contributor_web_routes.cpp"
    "routes/synthetic/yield_curve_process_parameter_definition_web_routes.cpp"
    "routes/synthetic/yield_curve_process_type_routes.cpp"
    "routes/synthetic/yield_curve_process_type_web_routes.cpp"
)

# The headers are listed for the install and IDE targets.
set(HEADERS
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.http/ores.http.synthetic.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.http/routes/synthetic/calibration_routes.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.http/routes/synthetic/cap_floor_vol_surface_feed_web_routes.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.http/routes/synthetic/cap_floor_vol_view_web_routes.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.http/routes/synthetic/feed_key_routes.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.http/routes/synthetic/feed_operation_routes.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.http/routes/synthetic/feed_tick_buffers.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.http/routes/synthetic/feed_tick_routes.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.http/routes/synthetic/folder_web_routes.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.http/routes/synthetic/fx_spot_generation_config_web_routes.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.http/routes/synthetic/fx_vol_surface_feed_expiry_web_routes.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.http/routes/synthetic/fx_vol_surface_feed_web_routes.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.http/routes/synthetic/fx_vol_view_web_routes.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.http/routes/synthetic/gmm_component_web_routes.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.http/routes/synthetic/ir_curve_coverage.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.http/routes/synthetic/ir_curve_generation_config_process_parameter_value_web_routes.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.http/routes/synthetic/ir_curve_generation_config_web_routes.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.http/routes/synthetic/ir_curve_index_family_routes.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.http/routes/synthetic/ir_curve_index_family_web_routes.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.http/routes/synthetic/ir_curve_template_entry_web_routes.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.http/routes/synthetic/market_data_generation_config_web_routes.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.http/routes/synthetic/market_data_provider_web_routes.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.http/routes/synthetic/market_regime_routes.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.http/routes/synthetic/process_preview_routes.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.http/routes/synthetic/swaption_vol_surface_feed_web_routes.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.http/routes/synthetic/swaption_vol_view_web_routes.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.http/routes/synthetic/synthetic_routes.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.http/routes/synthetic/variance_calibration_input_point_web_routes.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.http/routes/synthetic/variance_calibration_input_web_routes.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.http/routes/synthetic/variance_calibration_web_routes.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.http/routes/synthetic/vol_contributor_web_routes.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.http/routes/synthetic/yield_curve_process_parameter_definition_web_routes.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.http/routes/synthetic/yield_curve_process_type_routes.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.http/routes/synthetic/yield_curve_process_type_web_routes.hpp"
)
