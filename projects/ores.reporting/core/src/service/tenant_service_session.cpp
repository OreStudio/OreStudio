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
#include "ores.reporting.core/service/tenant_service_session.hpp"
#include "ores.iam.api/messaging/tenant_session_protocol.hpp"
#include "ores.nats/domain/wire_codec.hpp"

namespace ores::reporting::service {

std::expected<ores::nats::service::nats_client, std::string>
enter_tenant_as_service(ores::nats::service::nats_client svc_nats,
                        const ores::utility::uuid::tenant_id& tenant) {
    if (tenant == ores::utility::uuid::tenant_id::system())
        return svc_nats;

    const auto& codec = ores::nats::default_wire_codec();
    const auto reply = svc_nats.authenticated_request(
        ores::iam::messaging::enter_tenant_as_service_request::nats_subject,
        codec.encode(ores::iam::messaging::enter_tenant_as_service_request{
            .tenant_id = tenant.to_string(), .party_id = {}}));
    const auto entered =
        codec.decode<ores::iam::messaging::enter_tenant_as_service_response>(reply.data);
    if (!entered)
        return std::unexpected("Entering tenant " + tenant.to_string() +
                               " answered with an unreadable message.");
    if (!entered->success || entered->token.empty())
        return std::unexpected("Entering tenant " + tenant.to_string() +
                               " was refused: " + entered->message);
    return svc_nats.with_delegation(entered->token);
}

}
