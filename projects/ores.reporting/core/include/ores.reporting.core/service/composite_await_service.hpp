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
#ifndef ORES_REPORTING_CORE_SERVICE_COMPOSITE_AWAIT_SERVICE_HPP
#define ORES_REPORTING_CORE_SERVICE_COMPOSITE_AWAIT_SERVICE_HPP

#include "ores.database/domain/context.hpp"
#include "ores.logging/logger.hpp"
#include "ores.nats/service/client.hpp"
#include "ores.nats/service/nats_client.hpp"
#include "ores.reporting.api/domain/report_instance.hpp"
#include "ores.reporting.core/export.hpp"
#include "ores.workflow.core/service/fsm_state_map.hpp"
#include <boost/uuid/uuid.hpp>
#include <string>
#include <vector>

namespace ores::reporting::service {

/**
 * @brief The children of a composite run, read from the runs that name it as their parent.
 */
[[nodiscard]] ORES_REPORTING_CORE_EXPORT std::vector<domain::report_instance>
children_of(const ores::database::context& tenant_ctx, const boost::uuids::uuid& composite_id);

/**
 * @brief Answers a composite run's await step once its outcome is known.
 *
 * The await step records that it waits and answers nothing. Two events can end
 * the wait: the terminal transition of a child, which checks its parent, and
 * the check the step makes when it starts, which finds the children that ended
 * before the step was recorded. Both call @ref check, so whichever sees every
 * child terminal answers the step. Two that see it at once compute the same
 * answer, because a child only moves forward, and publish it under the step's
 * own identity; the engine records the first and ignores a completion for a
 * step that is no longer in progress.
 *
 * Nothing polls: the service's start runs @ref sweep once, for a step whose
 * last child ended while the service was down.
 */
class ORES_REPORTING_CORE_EXPORT composite_await_service {
private:
    inline static std::string_view logger_name = "ores.reporting.service.composite_await_service";

    [[nodiscard]] static auto& lg() {
        using namespace ores::logging;
        static auto instance = make_logger(logger_name);
        return instance;
    }

public:
    composite_await_service(ores::nats::service::client& nats,
                            const ores::database::context& ctx,
                            ores::workflow::service::fsm_state_map instance_states);

    /**
     * @brief Answers the composite's await step if every child is terminal.
     *
     * Completes the step when every child completed. Fails it as soon as one
     * child ended otherwise, naming each such child, without waiting for the
     * rest. Does nothing when the composite holds no
     * await, which is the case before the step starts and after it is answered.
     */
    void check(const std::string& tenant_id, const boost::uuids::uuid& composite_id);

    /**
     * @brief Checks every composite that holds an await, in every active tenant.
     *
     * Lists the tenants through IAM over @p svc_nats and reads each tenant's
     * awaits inside that tenant. Never throws: a sweep that cannot list the
     * tenants, or read or answer one composite, logs it and goes on, because it
     * runs at the service's start.
     */
    void sweep(ores::nats::service::nats_client& svc_nats);

private:
    [[nodiscard]] bool is_terminal(const domain::report_instance& run) const;

    ores::nats::service::client& nats_;
    ores::database::context ctx_;
    ores::workflow::service::fsm_state_map instance_states_;
};

}

#endif
