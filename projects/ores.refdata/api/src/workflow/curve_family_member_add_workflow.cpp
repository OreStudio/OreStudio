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
#include "ores.refdata.api/workflow/curve_family_member_add_workflow.hpp"
#include "ores.utility/codec/struct_codec.hpp"
#include "ores.workflow.api/service/workflow_definition.hpp"
#include "ores.workflow.api/service/workflow_registry.hpp"
#include <exception>
#include <string>
#include <vector>

namespace ores::refdata::workflow {

using ores::workflow::service::write_step_timeout;

void register_curve_family_member_add_workflow(
    ores::workflow::service::workflow_registry& registry) {
    using namespace ores::workflow::service;
    workflow_definition def;
    def.type_name = std::string(curve_family_member_add_workflow_type);
    def.description = "Adds a projection member to a curve family: writes its output series in "
                      "market data, then its blueprint and pillars in reference data. Stops on "
                      "a failure and keeps the completed step, because the recovery wanted is "
                      "a retry.";
    def.on_failure = failure_policy::stop;
    def.build_steps = [](const std::string& request_json,
                         const std::string& /*tenant_id*/,
                         const std::string& /*correlation_id*/) -> std::vector<workflow_step_def> {
        curve_family_member_add_request parsed;
        try {
            parsed =
                utility::codec::object::read_json<curve_family_member_add_request>(request_json);
        } catch (const std::exception&) {
            return {};
        }
        if (parsed.config_id.empty() || parsed.output_series_id.empty() ||
            parsed.source_config_id.empty() || parsed.anchor_config_id.empty())
            return {};
        const auto build = [request_json](const std::string& /*request_json*/,
                                          const workflow_step_results& /*results*/) {
            return request_json;
        };

        workflow_step_def series;
        series.name = "series";
        series.label = "Write the output series";
        series.description = "Write the series the member's published points go to.";
        series.command_subject = std::string(create_curve_member_series_subject);
        series.timeout = write_step_timeout;
        series.build_command = build;

        workflow_step_def member;
        member.name = "member";
        member.label = "Write the blueprint";
        member.description = "Copy the source blueprint and its pillars under the family's anchor.";
        member.consumes = {"series"};
        member.command_subject = std::string(write_curve_family_member_subject);
        member.timeout = write_step_timeout;
        member.build_command = build;

        return {series, member};
    };
    registry.register_definition(std::move(def));
}

}
