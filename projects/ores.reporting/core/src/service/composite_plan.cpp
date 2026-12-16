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
#include "ores.reporting.core/service/composite_plan.hpp"
#include "ores.reporting.api/workflow/composite_report_workflow.hpp"
#include "ores.reporting.core/repository/report_member_repository.hpp"
#include "ores.reporting.core/service/report_definition_service.hpp"
#include "ores.reporting.core/service/report_type_service.hpp"
#include <boost/uuid/uuid_io.hpp>
#include <algorithm>
#include <format>

namespace ores::reporting::service {

namespace {

// No real composite nests this deep; the walk stops here rather than trust the
// store for its own termination.
constexpr int composite_deepest_nesting = 16;

struct composite_walk {
    const ores::database::context& tenant_ctx;
    const ores::database::context& system_ctx;
    std::string kind;
    std::vector<domain::report_definition> launched;

    std::expected<std::chrono::seconds, std::string> chain_of(const domain::report_definition& def,
                                                              int depth) {
        report_type_service types(system_ctx);
        const auto type = types.get_type(def.report_type);
        if (!type)
            return std::unexpected(
                std::format("The report {} states report type '{}', which is not seeded.",
                            def.name,
                            def.report_type));

        messaging::report_execution_request req;
        req.pre_processing = def.pre_processing;
        req.prepared_input_key = def.prepared_input_key;
        req.post_processing = def.post_processing;
        req.kind = kind;
        try {
            if (type->workflow_type == workflow::report_execution_workflow_type)
                return workflow::chain_budget(workflow::build_report_execution_steps(req));
            if (type->workflow_type == workflow::composite_report_workflow_type) {
                const auto await = await_of(def, depth + 1);
                if (!await)
                    return std::unexpected(await.error());
                req.await_budget_seconds = static_cast<int>(await->count());
                return workflow::chain_budget(workflow::build_composite_steps(req));
            }
        } catch (const std::exception& e) {
            return std::unexpected(
                std::format("The report {} has no chain to run: {}", def.name, e.what()));
        }
        return std::unexpected(std::format("The report {} is of type {}, whose workflow {} no "
                                           "composite can launch.",
                                           def.name,
                                           def.report_type,
                                           type->workflow_type));
    }

    std::expected<std::chrono::seconds, std::string> await_of(const domain::report_definition& def,
                                                              int depth) {
        if (depth > composite_deepest_nesting)
            return std::unexpected(std::format("The report {} nests composites more than {} deep.",
                                               def.name,
                                               composite_deepest_nesting));

        repository::report_member_repository members(tenant_ctx);
        report_definition_service definitions(tenant_ctx);
        std::chrono::seconds longest{0};
        for (const auto& member : members.read_latest_by_composite_definition(def.id)) {
            if (member.mode != workflow::member_mode_launch)
                continue;
            const auto member_def = definitions.get_definition(member.member_definition_id);
            if (!member_def)
                return std::unexpected(
                    std::format("The report {} names a member {} that does not exist.",
                                def.name,
                                boost::uuids::to_string(member.member_definition_id)));
            const auto chain = chain_of(*member_def, depth);
            if (!chain)
                return std::unexpected(chain.error());
            if (std::ranges::none_of(launched,
                                     [&](const auto& d) { return d.id == member_def->id; }))
                launched.push_back(*member_def);
            longest = std::max(longest, *chain);
        }
        return longest + workflow::await_margin;
    }
};

}

std::expected<composite_plan, std::string> plan_composite(const ores::database::context& tenant_ctx,
                                                          const ores::database::context& system_ctx,
                                                          const domain::report_definition& def,
                                                          const std::string& kind) {
    composite_walk w{
        .tenant_ctx = tenant_ctx, .system_ctx = system_ctx, .kind = kind, .launched = {}};
    const auto await = w.await_of(def, 0);
    if (!await)
        return std::unexpected(await.error());
    return composite_plan{.await_budget = *await, .launched = std::move(w.launched)};
}

}
