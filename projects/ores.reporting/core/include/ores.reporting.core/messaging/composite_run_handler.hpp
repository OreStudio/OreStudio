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
#ifndef ORES_REPORTING_CORE_MESSAGING_COMPOSITE_RUN_HANDLER_HPP
#define ORES_REPORTING_CORE_MESSAGING_COMPOSITE_RUN_HANDLER_HPP

#include "ores.database/domain/context.hpp"
#include "ores.logging/logger.hpp"
#include "ores.nats/domain/delivery.hpp"
#include "ores.nats/service/client.hpp"
#include "ores.nats/service/nats_client.hpp"
#include "ores.reporting.api/domain/cut.hpp"
#include "ores.reporting.api/domain/report_instance.hpp"
#include "ores.reporting.core/export.hpp"
#include "ores.workflow.core/service/fsm_state_map.hpp"
#include <optional>
#include <string>

namespace ores::reporting::messaging {

/**
 * @brief Workflow step handlers for a composite report run.
 *
 *  reporting.v1.ops.resolve_members  — members, engines, cuts and latest runs
 *  reporting.v1.ops.launch_members   — one child run per launched member
 *  reporting.v1.ops.await_members    — records the wait; the last child answers it
 *  reporting.v1.ops.combine_members  — the group type's combination
 *
 * The composite's finalise and its compensation are the report execution
 * handler's, because a composite is a report instance like any other. Each
 * method settles its own delivery, as the execution handler's do.
 */
class ORES_REPORTING_CORE_EXPORT composite_run_handler {
private:
    inline static std::string_view logger_name = "ores.reporting.messaging.composite_run_handler";

    [[nodiscard]] static auto& lg() {
        using namespace ores::logging;
        static auto instance = make_logger(logger_name);
        return instance;
    }

public:
    composite_run_handler(ores::nats::service::client& nats,
                          const ores::database::context& ctx,
                          ores::nats::service::nats_client svc_nats,
                          ores::workflow::service::fsm_state_map instance_states);

    void resolve_members(ores::nats::delivery delivery);
    void launch_members(ores::nats::delivery delivery);
    void await_members(ores::nats::delivery delivery);
    void combine_members(ores::nats::delivery delivery);

private:
    /**
     * @brief The cut a member on @p engine_version prices from.
     *
     * The composite's own cut when the member runs its engine, and otherwise
     * that cut retaken under the member's engine: found when an earlier member
     * or delivery took it, taken when none did.
     */
    [[nodiscard]] domain::cut cut_for(const ores::database::context& tenant_ctx,
                                      const domain::cut& source,
                                      const std::string& engine_version,
                                      const std::string& composite_id);

    /**
     * @brief The newest completed run of @p definition_id within @p maximum_age_seconds.
     */
    [[nodiscard]] std::optional<domain::report_instance>
    latest_run(const ores::database::context& tenant_ctx,
               const boost::uuids::uuid& definition_id,
               int maximum_age_seconds);

    ores::nats::service::client& nats_;
    ores::database::context ctx_;
    ores::nats::service::nats_client svc_nats_;
    ores::workflow::service::fsm_state_map instance_states_;
};

}

#endif
