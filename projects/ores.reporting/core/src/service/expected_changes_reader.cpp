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
#include "ores.reporting.core/service/expected_changes_reader.hpp"
#include "ores.compute.api/messaging/app_version_expected_change_protocol.hpp"
#include "ores.nats/domain/headers.hpp"
#include "ores.nats/domain/wire_codec.hpp"
#include <boost/json.hpp>
#include <boost/uuid/uuid_io.hpp>
#include <format>
#include <stdexcept>

namespace ores::reporting::service {

namespace {

constexpr std::uint32_t expected_changes_page = 100;

boost::json::value optional_text(const std::optional<std::string>& v) {
    return v ? boost::json::value(*v) : boost::json::value(nullptr);
}

}

std::string read_expected_changes_json(ores::nats::service::nats_client session,
                                       const boost::uuids::uuid& app_version_id) {
    using ores::compute::messaging::list_by_app_version_id_app_version_expected_changes_request;
    using ores::compute::messaging::list_by_app_version_id_app_version_expected_changes_response;
    using request_type = list_by_app_version_id_app_version_expected_changes_request;

    const auto& codec = ores::nats::default_wire_codec();
    boost::json::array out;
    for (std::uint32_t offset = 0;; offset += expected_changes_page) {
        request_type request;
        request.app_version_id = app_version_id;
        request.offset = offset;
        request.limit = expected_changes_page;
        const auto reply =
            session.authenticated_request(request_type::nats_subject, codec.encode(request));
        const auto err = reply.headers.find(std::string(ores::nats::headers::x_error));
        if (err != reply.headers.end())
            throw std::runtime_error(
                std::format("{} answered {}", request_type::nats_subject, err->second));
        const auto decoded =
            codec.decode<list_by_app_version_id_app_version_expected_changes_response>(reply.data);
        if (!decoded)
            throw std::runtime_error(std::format("{} answered a reply this service cannot read",
                                                 request_type::nats_subject));
        if (decoded->result.outcome != ores::utility::domain::outcome::ok)
            throw std::runtime_error(decoded->result.message);
        for (const auto& change : decoded->expected_changes) {
            boost::json::object o;
            o["id"] = boost::uuids::to_string(change.id);
            o["family"] = optional_text(change.family);
            o["measure"] = optional_text(change.measure);
            o["trade_type"] = optional_text(change.trade_type);
            o["change_kind"] = change.change_kind;
            if (change.tolerance)
                o["tolerance"] = *change.tolerance;
            o["description"] = change.description;
            out.push_back(std::move(o));
        }
        if (decoded->expected_changes.size() < expected_changes_page ||
            out.size() >= decoded->total)
            break;
    }
    return boost::json::serialize(out);
}

}
