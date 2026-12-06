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
#include "ores.marketdata.service/messaging/provisioning_step_registrar.hpp"
#include "ores.database/domain/context.hpp"
#include "ores.iam.api/workflow/provision_tenant_workflow.hpp"
#include "ores.marketdata.service/messaging/provisioning_step_handler.hpp"
#include "ores.service/messaging/step_command_stream.hpp"
#include <memory>
#include <utility>

namespace ores::marketdata::service::messaging {

std::vector<ores::nats::service::subscription> provisioning_step_registrar::register_handlers(
    ores::nats::service::client& nats,
    const ores::database::context& ctx,
    ores::nats::service::nats_client::token_provider service_token,
    std::function<ores::marketdata::messaging::refused_series()> refused) {
    // The step commands come from the engine, which has proved them, so the
    // handler takes no verifier.
    //
    // The family states its own group: a group names the durable consumer, and
    // two families sharing one would replace each other's filter, so the
    // service would serve the second and silently stop serving the first.
    ores::service::messaging::step_routes routes{"provisioning"};
    auto steps = std::make_shared<provisioning_step_handler>(
        nats, ctx, std::move(service_token), std::move(refused));
    routes.on(ores::iam::workflow::marketdata_provision_tenant_step_subject,
              [steps](ores::nats::delivery delivery) { steps->step(std::move(delivery)); });

    // The curve step waits on quotes and publishes, the subscription step
    // beside it asks the catalogue, and the forward and surface steps wait on
    // one publish each: they all spend their time waiting on their own data
    // arriving, so two of them run at once and neither holds the other back.
    constexpr std::size_t provisioning_step_workers = 2;

    std::vector<ores::nats::service::subscription> subs;
    subs.push_back(ores::service::messaging::serve_step_commands(
        nats, "ores.marketdata.service", routes, provisioning_step_workers));
    return subs;
}

}
