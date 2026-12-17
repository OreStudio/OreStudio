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
 * Template: cpp_shell_operation_header.hpp.mustache
 * To modify, update the template and regenerate.
 */
#ifndef ORES_SHELL_APP_COMMANDS_FX_VOL_SURFACE_OPERATION_OPERATIONS_COMMANDS_HPP
#define ORES_SHELL_APP_COMMANDS_FX_VOL_SURFACE_OPERATION_OPERATIONS_COMMANDS_HPP

#include "ores.logging/logger.hpp"
#include "ores.nats/service/nats_client.hpp"
#include <ostream>
#include <string>
#include <vector>

namespace cli {

class Menu;

}

namespace ores::shell::app::commands {

/**
 * @brief The operations fx_vol_surface_operation declares that no entity's CRUD verbs state.
 *
 * One command per message the protocol declares with a subject and a response,
 * so the REPL surface and the protocol stay one declaration.
 */
class fx_vol_surface_operation_operations_commands {
private:
    inline static std::string_view logger_name =
        "ores.shell.app.commands.marketdata.fx_vol_surface_operation_operations_commands";

    static auto& lg() {
        using namespace ores::logging;
        static auto instance = make_logger(logger_name);
        return instance;
    }

public:
    /**
     * @brief Register the fx_vol_surface_operation operations on the root menu.
     */
    static void register_commands(cli::Menu& root_menu, ores::nats::service::nats_client& session);

    /**
     * @brief calibrate-fx-vol-surface <blueprint_id> <as_of>
     */
    static void process_calibrate_fx_vol_surface(std::ostream& out,
                                                 ores::nats::service::nats_client& session,
                                                 const std::vector<std::string>& args);

    /**
     * @brief publish-fx-vol-surface <blueprint_id> <as_of> [--approval_request_id <v>] [--reason
     * <v>]
     */
    static void process_publish_fx_vol_surface(std::ostream& out,
                                               ores::nats::service::nats_client& session,
                                               const std::vector<std::string>& args);

    /**
     * @brief get-fx-vol-surface-publish-subject <approval_request_id>
     */
    static void
    process_get_fx_vol_surface_publish_subject(std::ostream& out,
                                               ores::nats::service::nats_client& session,
                                               const std::vector<std::string>& args);

    /**
     * @brief get-published-fx-vol-surface <blueprint_id> <as_of> [--expiry <v>] [--strike <v>]
     */
    static void process_get_published_fx_vol_surface(std::ostream& out,
                                                     ores::nats::service::nats_client& session,
                                                     const std::vector<std::string>& args);

    /**
     * @brief list-published-fx-vol-surfaces <publish_id_one_of> [--party_id <v>] [--search <v>]
     * [--include_ended <v>] [--publication_id <v>] [--offset <v>] [--limit <v>]
     */
    static void process_list_published_fx_vol_surfaces(std::ostream& out,
                                                       ores::nats::service::nats_client& session,
                                                       const std::vector<std::string>& args);
};

}

#endif
