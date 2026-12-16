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
#ifndef ORES_REPORTING_SERVICE_TENANT_SERVICE_SESSION_HPP
#define ORES_REPORTING_SERVICE_TENANT_SERVICE_SESSION_HPP

#include "ores.nats/service/nats_client.hpp"
#include "ores.reporting.core/export.hpp"
#include "ores.utility/uuid/tenant_id.hpp"
#include <expected>
#include <string>

namespace ores::reporting::service {

/**
 * @brief The reporting service's own session, entered into a tenant.
 *
 * The service's session is the system tenant's. A call that must read or write a
 * tenant's rows as the service, such as a scheduled job or the defaults a run
 * resolves its engine from, enters the tenant first: the entry gives a session of
 * the tenant that carries the service's own permissions. The system tenant needs
 * no entry and gets the service's session back.
 *
 * A tenant the service cannot enter is returned as the sentence it answered, so
 * the caller reports it rather than acting in the wrong tenant.
 */
[[nodiscard]] ORES_REPORTING_CORE_EXPORT
    std::expected<ores::nats::service::nats_client, std::string>
    enter_tenant_as_service(ores::nats::service::nats_client svc_nats,
                            const ores::utility::uuid::tenant_id& tenant);

}

#endif
