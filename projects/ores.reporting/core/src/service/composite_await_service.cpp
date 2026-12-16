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
#include "ores.reporting.core/service/composite_await_service.hpp"
#include "ores.database/service/tenant_context.hpp"
#include "ores.iam.api/messaging/tenant_protocol.hpp"
#include "ores.nats/domain/wire_codec.hpp"
#include "ores.reporting.api/messaging/composite_operations_protocol.hpp"
#include "ores.reporting.api/messaging/report_instance_protocol.hpp"
#include "ores.reporting.core/repository/composite_await_repository.hpp"
#include "ores.reporting.core/repository/report_instance_repository.hpp"
#include "ores.service/messaging/workflow_helpers.hpp"
#include "ores.utility/codec/json_codec.hpp"
#include <boost/uuid/uuid_io.hpp>
#include <format>

namespace ores::reporting::service {

using namespace ores::logging;

namespace {

// A composite names a handful of members, so one page holds every child.
constexpr std::uint32_t composite_children_page = 1000;

constexpr std::uint32_t composite_tenant_page = 100;

}

std::vector<domain::report_instance> children_of(const ores::database::context& tenant_ctx,
                                                 const boost::uuids::uuid& composite_id) {
    messaging::report_instances_filter filter;
    filter.parent_instance_id = std::optional<boost::uuids::uuid>(composite_id);
    repository::report_instance_repository repo;
    auto children = repo.read_latest(tenant_ctx, 0, composite_children_page, {}, filter);
    // A full page may not be every child, and a wait answered on part of them
    // would combine a partial set, so the read refuses instead.
    if (children.size() >= composite_children_page)
        throw std::runtime_error(std::format("The composite {} has at least {} children; its "
                                             "wait cannot read them all.",
                                             boost::uuids::to_string(composite_id),
                                             composite_children_page));
    return children;
}

composite_await_service::composite_await_service(
    ores::nats::service::client& nats,
    const ores::database::context& ctx,
    ores::workflow::service::fsm_state_map instance_states)
    : nats_(nats)
    , ctx_(ctx)
    , instance_states_(std::move(instance_states)) {}

bool composite_await_service::is_terminal(const domain::report_instance& run) const {
    if (!run.fsm_state_id)
        return false;
    const auto state = *run.fsm_state_id;
    return state == instance_states_.require("completed") ||
           state == instance_states_.require("failed") ||
           state == instance_states_.require("skipped") ||
           state == instance_states_.require("cancelled");
}

void composite_await_service::check(const std::string& tenant_id,
                                    const boost::uuids::uuid& composite_id) {
    using ores::workflow::messaging::step_outcome;
    const auto tenant_ctx = ores::database::service::tenant_context::with_tenant(ctx_, tenant_id);
    const auto composite = boost::uuids::to_string(composite_id);

    repository::composite_await_repository awaits;
    const auto held = awaits.read_latest(tenant_ctx, composite);
    if (held.empty())
        return;
    const auto& await = held.front();

    // A composite never combines a partial set, so the first child that ends
    // otherwise than completed fails the wait; the children still in flight run
    // on to their own end, because no run can be cancelled.
    const auto children = children_of(tenant_ctx, composite_id);
    std::string failures;
    bool in_flight = false;
    for (const auto& child : children) {
        if (!is_terminal(child)) {
            in_flight = true;
            continue;
        }
        if (*child.fsm_state_id == instance_states_.require("completed"))
            continue;
        if (!failures.empty())
            failures += " ";
        failures += std::format("The child run '{}' (role {}) did not complete: {}",
                                child.name,
                                child.member_role.value_or("none"),
                                child.output_message.empty() ? std::string("no reason recorded.") :
                                                               child.output_message);
    }

    if (failures.empty() && in_flight) {
        ORES_LOG_SEV(lg(), debug) << "Composite " << composite << " still waits on a child.";
        return;
    }

    if (failures.empty()) {
        messaging::composite_members_result result;
        result.success = true;
        result.message = std::format("All {} child runs completed.", children.size());
        ores::service::messaging::publish_step_completion(nats_,
                                                          await.workflow_step_id,
                                                          await.workflow_instance_id,
                                                          step_outcome::completed,
                                                          ores::utility::codec::json::write(result),
                                                          "");
    } else {
        ores::service::messaging::publish_step_completion(nats_,
                                                          await.workflow_step_id,
                                                          await.workflow_instance_id,
                                                          step_outcome::failed,
                                                          "",
                                                          failures);
    }
    ORES_LOG_SEV(lg(), info) << "Composite " << composite << " answered its await step "
                             << await.workflow_step_id
                             << (failures.empty() ? ": completed" : ": failed");
    awaits.remove(tenant_ctx, composite);
}

void composite_await_service::sweep(ores::nats::service::nats_client& svc_nats) {
    std::vector<ores::iam::domain::tenant> tenants;
    try {
        const auto& codec = ores::nats::default_wire_codec();
        std::uint32_t offset = 0;
        while (true) {
            ores::iam::messaging::list_tenants_request req;
            req.offset = offset;
            req.limit = composite_tenant_page;
            const auto reply = svc_nats.authenticated_request(
                ores::iam::messaging::list_tenants_request::nats_subject, codec.encode(req));
            auto resp = codec.decode<ores::iam::messaging::list_tenants_response>(reply.data);
            if (!resp || resp->result.outcome != ores::utility::domain::outcome::ok) {
                ORES_LOG_SEV(lg(), error) << "The sweep could not list the tenants; no await "
                                          << "is checked until the next start.";
                return;
            }
            for (auto& t : resp->tenants)
                tenants.push_back(std::move(t));
            offset += static_cast<std::uint32_t>(resp->tenants.size());
            if (resp->tenants.empty() || offset >= resp->total)
                break;
        }
    } catch (const std::exception& e) {
        ORES_LOG_SEV(lg(), error) << "The sweep could not list the tenants: " << e.what();
        return;
    }

    repository::composite_await_repository awaits;
    for (const auto& tenant : tenants) {
        const auto tenant_id = boost::uuids::to_string(tenant.id);
        std::vector<domain::composite_await> held;
        try {
            const auto tenant_ctx =
                ores::database::service::tenant_context::with_tenant(ctx_, tenant_id);
            held = awaits.read_latest(tenant_ctx);
        } catch (const std::exception& e) {
            ORES_LOG_SEV(lg(), error) << "The sweep could not read the awaits of tenant "
                                      << tenant_id << ": " << e.what();
            continue;
        }
        for (const auto& await : held) {
            try {
                check(tenant_id, await.composite_instance_id);
            } catch (const std::exception& e) {
                ORES_LOG_SEV(lg(), error)
                    << "The sweep could not check composite "
                    << boost::uuids::to_string(await.composite_instance_id) << ": " << e.what();
            }
        }
    }
}

}
