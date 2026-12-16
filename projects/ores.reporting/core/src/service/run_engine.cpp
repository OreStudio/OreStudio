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
#include "ores.reporting.core/service/run_engine.hpp"
#include "ores.compute.api/messaging/app_version_resolution_protocol.hpp"
#include "ores.nats/domain/headers.hpp"
#include "ores.nats/domain/wire_codec.hpp"
#include "ores.reporting.api/domain/report_definition.hpp"
#include <boost/uuid/string_generator.hpp>
#include <boost/uuid/uuid_io.hpp>
#include <format>

namespace ores::reporting::service {

std::expected<run_engine, std::string>
resolve_run_engine(ores::nats::service::nats_client session,
                   const std::string& run_pin,
                   const ores::reporting::domain::report_definition& def) {
    using ores::compute::messaging::resolve_app_version_request;
    using ores::compute::messaging::resolve_app_version_response;

    resolve_app_version_request request;
    request.run_pin_id = run_pin;
    if (def.app_version_id)
        request.definition_pin_id = boost::uuids::to_string(*def.app_version_id);
    if (def.app_id)
        request.app_id = boost::uuids::to_string(*def.app_id);

    const auto& codec = ores::nats::default_wire_codec();
    const auto reply = session.authenticated_request(resolve_app_version_request::nats_subject,
                                                     codec.encode(request));
    const auto err = reply.headers.find(std::string(ores::nats::headers::x_error));
    if (err != reply.headers.end())
        return std::unexpected(
            std::format("{} answered {}", resolve_app_version_request::nats_subject, err->second));

    const auto decoded = codec.decode<resolve_app_version_response>(reply.data);
    if (!decoded)
        return std::unexpected(std::format("{} answered a reply this service cannot read",
                                           resolve_app_version_request::nats_subject));
    if (!decoded->success)
        return std::unexpected(decoded->message);

    return run_engine{.app_version_id = boost::uuids::string_generator()(decoded->app_version_id),
                      .engine_version = decoded->engine_version,
                      .wrapper_version = decoded->wrapper_version,
                      .source = decoded->source};
}

}
