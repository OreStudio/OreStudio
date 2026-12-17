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
#ifndef ORES_MARKETDATA_SERVICE_MESSAGING_PROVISIONING_STEP_REGISTRAR_HPP
#define ORES_MARKETDATA_SERVICE_MESSAGING_PROVISIONING_STEP_REGISTRAR_HPP

#include "ores.database/domain/context_fwd.hpp"
#include "ores.marketdata.core/messaging/party_surface_blueprints.hpp"
#include "ores.nats/service/client.hpp"
#include "ores.nats/service/nats_client.hpp"
#include "ores.nats/service/subscription.hpp"
#include <functional>
#include <vector>

namespace ores::marketdata::service::messaging {

/**
 * @brief Registers the provisioning steps whose work ores.marketdata owns.
 *
 * The step commands come from the workflow engine on the provisioning family's
 * own stream, so they are served by their own consumer rather than beside the
 * service's other handlers.
 */
class provisioning_step_registrar {
public:
    /**
     * @param ctx The service's own database context. A step that copies the
     *            installation's blueprints reads them through it, in the tenant
     *            they live in, and writes nothing with it.
     * @param refused What the adapters refuse to send, so a step that waits for
     *            a series does not wait for one that will not come.
     */
    static std::vector<ores::nats::service::subscription>
    register_handlers(ores::nats::service::client& nats,
                      const ores::database::context& ctx,
                      ores::nats::service::nats_client::token_provider service_token,
                      std::function<ores::marketdata::messaging::refused_series()> refused = {});
};

}

#endif
