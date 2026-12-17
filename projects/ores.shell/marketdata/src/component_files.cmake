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
    "app/commands/marketdata/adapter_commands.cpp"
    "app/commands/marketdata/adapter_status_commands.cpp"
    "app/commands/marketdata/composite_commands.cpp"
    "app/commands/marketdata/composite_input_commands.cpp"
    "app/commands/marketdata/curve_publish_commands.cpp"
    "app/commands/marketdata/curve_publish_operations_operations_commands.cpp"
    "app/commands/marketdata/delivery_count_commands.cpp"
    "app/commands/marketdata/demand_interval_commands.cpp"
    "app/commands/marketdata/feed_commands.cpp"
    "app/commands/marketdata/feed_scope_commands.cpp"
    "app/commands/marketdata/fx_forward_operation_operations_commands.cpp"
    "app/commands/marketdata/fx_forward_publish_commands.cpp"
    "app/commands/marketdata/fx_forward_publish_point_commands.cpp"
    "app/commands/marketdata/fx_forward_publish_spot_commands.cpp"
    "app/commands/marketdata/fx_vol_surface_calibration_commands.cpp"
    "app/commands/marketdata/fx_vol_surface_operation_operations_commands.cpp"
    "app/commands/marketdata/fx_vol_surface_publish_commands.cpp"
    "app/commands/marketdata/ir_curve_candidate_commands.cpp"
    "app/commands/marketdata/ir_vol_surface_calibration_commands.cpp"
    "app/commands/marketdata/ir_vol_surface_operation_operations_commands.cpp"
    "app/commands/marketdata/ir_vol_surface_publish_commands.cpp"
    "app/commands/marketdata/market_data_mapping_commands.cpp"
    "app/commands/marketdata/market_data_vendor_instrument_commands.cpp"
    "app/commands/marketdata/market_fixing_commands.cpp"
    "app/commands/marketdata/market_observation_commands.cpp"
    "app/commands/marketdata/market_series_asset_class_commands.cpp"
    "app/commands/marketdata/market_series_commands.cpp"
    "app/commands/marketdata/observation_lineage_commands.cpp"
    "app/commands/marketdata/oresmd_index_commands.cpp"
    "app/commands/marketdata/party_fixing_commands.cpp"
    "app/commands/marketdata/party_fixing_withdrawal_commands.cpp"
    "app/commands/marketdata/produced_object_operation_operations_commands.cpp"
    "app/commands/marketdata/provider_commands.cpp"
    "app/commands/marketdata/provider_terms_operations_operations_commands.cpp"
    "app/commands/marketdata/public_terms_commands.cpp"
    "app/commands/marketdata/rate_card_component_commands.cpp"
    "app/commands/marketdata/route_commands.cpp"
    "app/commands/marketdata/series_classification_rule_commands.cpp"
    "app/commands/marketdata/series_identity_shape_commands.cpp"
    "app/commands/marketdata/series_identity_shape_entry_commands.cpp"
    "app/commands/marketdata/subscription_commands.cpp"
    "app/commands/marketdata/subscription_interval_commands.cpp"
    "app/commands/marketdata/supplier_commands.cpp"
    "app/commands/marketdata/surface_resolution_commands.cpp"
    "app/commands/marketdata/surface_resolution_operation_operations_commands.cpp"
)

# The headers are listed for the install and IDE targets.
set(HEADERS
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.shell/app/commands/marketdata/adapter_commands.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.shell/app/commands/marketdata/adapter_status_commands.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.shell/app/commands/marketdata/composite_commands.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.shell/app/commands/marketdata/composite_input_commands.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.shell/app/commands/marketdata/curve_publish_commands.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.shell/app/commands/marketdata/curve_publish_operations_operations_commands.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.shell/app/commands/marketdata/delivery_count_commands.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.shell/app/commands/marketdata/demand_interval_commands.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.shell/app/commands/marketdata/feed_commands.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.shell/app/commands/marketdata/feed_scope_commands.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.shell/app/commands/marketdata/fx_forward_operation_operations_commands.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.shell/app/commands/marketdata/fx_forward_publish_commands.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.shell/app/commands/marketdata/fx_forward_publish_point_commands.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.shell/app/commands/marketdata/fx_forward_publish_spot_commands.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.shell/app/commands/marketdata/fx_vol_surface_calibration_commands.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.shell/app/commands/marketdata/fx_vol_surface_operation_operations_commands.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.shell/app/commands/marketdata/fx_vol_surface_publish_commands.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.shell/app/commands/marketdata/ir_curve_candidate_commands.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.shell/app/commands/marketdata/ir_vol_surface_calibration_commands.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.shell/app/commands/marketdata/ir_vol_surface_operation_operations_commands.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.shell/app/commands/marketdata/ir_vol_surface_publish_commands.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.shell/app/commands/marketdata/market_data_mapping_commands.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.shell/app/commands/marketdata/market_data_vendor_instrument_commands.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.shell/app/commands/marketdata/market_fixing_commands.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.shell/app/commands/marketdata/market_observation_commands.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.shell/app/commands/marketdata/market_series_asset_class_commands.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.shell/app/commands/marketdata/market_series_commands.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.shell/app/commands/marketdata/observation_lineage_commands.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.shell/app/commands/marketdata/oresmd_index_commands.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.shell/app/commands/marketdata/party_fixing_commands.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.shell/app/commands/marketdata/party_fixing_withdrawal_commands.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.shell/app/commands/marketdata/produced_object_operation_operations_commands.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.shell/app/commands/marketdata/provider_commands.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.shell/app/commands/marketdata/provider_terms_operations_operations_commands.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.shell/app/commands/marketdata/public_terms_commands.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.shell/app/commands/marketdata/rate_card_component_commands.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.shell/app/commands/marketdata/route_commands.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.shell/app/commands/marketdata/series_classification_rule_commands.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.shell/app/commands/marketdata/series_identity_shape_commands.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.shell/app/commands/marketdata/series_identity_shape_entry_commands.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.shell/app/commands/marketdata/subscription_commands.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.shell/app/commands/marketdata/subscription_interval_commands.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.shell/app/commands/marketdata/supplier_commands.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.shell/app/commands/marketdata/surface_resolution_commands.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.shell/app/commands/marketdata/surface_resolution_operation_operations_commands.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.shell/ores.shell.marketdata.hpp"
)
