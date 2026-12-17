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
#include "ores.shell/app/commands/synthetic/synthetic_entity_commands.hpp"
#include "ores.shell/app/commands/synthetic/cap_floor_vol_surface_feed_commands.hpp"
#include "ores.shell/app/commands/synthetic/cap_floor_vol_view_commands.hpp"
#include "ores.shell/app/commands/synthetic/folder_commands.hpp"
#include "ores.shell/app/commands/synthetic/fx_spot_fixing_item_commands.hpp"
#include "ores.shell/app/commands/synthetic/fx_spot_generation_config_commands.hpp"
#include "ores.shell/app/commands/synthetic/fx_vol_surface_feed_commands.hpp"
#include "ores.shell/app/commands/synthetic/fx_vol_surface_feed_expiry_commands.hpp"
#include "ores.shell/app/commands/synthetic/fx_vol_view_commands.hpp"
#include "ores.shell/app/commands/synthetic/gmm_component_commands.hpp"
#include "ores.shell/app/commands/synthetic/ir_curve_generation_config_commands.hpp"
#include "ores.shell/app/commands/synthetic/ir_curve_generation_config_process_parameter_value_commands.hpp"
#include "ores.shell/app/commands/synthetic/ir_curve_index_family_commands.hpp"
#include "ores.shell/app/commands/synthetic/ir_curve_template_entry_commands.hpp"
#include "ores.shell/app/commands/synthetic/market_data_generation_config_commands.hpp"
#include "ores.shell/app/commands/synthetic/market_data_provider_commands.hpp"
#include "ores.shell/app/commands/synthetic/swaption_vol_surface_feed_commands.hpp"
#include "ores.shell/app/commands/synthetic/swaption_vol_view_commands.hpp"
#include "ores.shell/app/commands/synthetic/trade_generation_book_commands.hpp"
#include "ores.shell/app/commands/synthetic/trade_generation_config_commands.hpp"
#include "ores.shell/app/commands/synthetic/trade_generation_counterparty_commands.hpp"
#include "ores.shell/app/commands/synthetic/trade_generation_trade_type_commands.hpp"
#include "ores.shell/app/commands/synthetic/variance_calibration_commands.hpp"
#include "ores.shell/app/commands/synthetic/variance_calibration_input_commands.hpp"
#include "ores.shell/app/commands/synthetic/variance_calibration_input_point_commands.hpp"
#include "ores.shell/app/commands/synthetic/vol_contributor_commands.hpp"
#include "ores.shell/app/commands/synthetic/yield_curve_process_parameter_definition_commands.hpp"
#include "ores.shell/app/commands/synthetic/yield_curve_process_type_commands.hpp"

namespace ores::shell::app::commands {

using namespace logging;

void synthetic_entity_commands::register_commands(cli::Menu& root_menu,
                                                  ores::nats::service::nats_client& session) {
    ORES_LOG_SEV(lg(), debug) << "Registering synthetic entity command surface.";

    // Every unit is generated, so a verb the model gains or loses needs no edit
    // here.
    folder_commands::register_commands(root_menu, session);
    fx_spot_generation_config_commands::register_commands(root_menu, session);
    gmm_component_commands::register_commands(root_menu, session);
    fx_spot_fixing_item_commands::register_commands(root_menu, session);
    ir_curve_generation_config_commands::register_commands(root_menu, session);
    ir_curve_template_entry_commands::register_commands(root_menu, session);
    ir_curve_generation_config_process_parameter_value_commands::register_commands(root_menu,
                                                                                   session);
    market_data_generation_config_commands::register_commands(root_menu, session);
    market_data_provider_commands::register_commands(root_menu, session);
    trade_generation_book_commands::register_commands(root_menu, session);
    trade_generation_trade_type_commands::register_commands(root_menu, session);
    trade_generation_config_commands::register_commands(root_menu, session);
    trade_generation_counterparty_commands::register_commands(root_menu, session);
    variance_calibration_input_commands::register_commands(root_menu, session);
    variance_calibration_input_point_commands::register_commands(root_menu, session);
    vol_contributor_commands::register_commands(root_menu, session);
    fx_vol_surface_feed_commands::register_commands(root_menu, session);
    fx_vol_surface_feed_expiry_commands::register_commands(root_menu, session);
    fx_vol_view_commands::register_commands(root_menu, session);
    cap_floor_vol_surface_feed_commands::register_commands(root_menu, session);
    cap_floor_vol_view_commands::register_commands(root_menu, session);
    swaption_vol_surface_feed_commands::register_commands(root_menu, session);
    swaption_vol_view_commands::register_commands(root_menu, session);
    variance_calibration_commands::register_commands(root_menu, session);
    yield_curve_process_type_commands::register_commands(root_menu, session);
    ir_curve_index_family_commands::register_commands(root_menu, session);
    yield_curve_process_parameter_definition_commands::register_commands(root_menu, session);
}

}
