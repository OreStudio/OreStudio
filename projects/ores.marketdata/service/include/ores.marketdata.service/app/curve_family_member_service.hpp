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
#ifndef ORES_MARKETDATA_SERVICE_APP_CURVE_FAMILY_MEMBER_SERVICE_HPP
#define ORES_MARKETDATA_SERVICE_APP_CURVE_FAMILY_MEMBER_SERVICE_HPP

#include "ores.database/domain/context_fwd.hpp"
#include "ores.marketdata.api/messaging/curve_family_operations_protocol.hpp"
#include "ores.marketdata.service/app/curve_batch_service.hpp"
#include "ores.marketdata.service/export.hpp"
#include "ores.refdata.api/domain/ir_curve_bootstrap_config.hpp"
#include "ores.refdata.api/workflow/curve_family_member_add_workflow.hpp"
#include <chrono>
#include <string>
#include <variant>
#include <vector>

namespace ores::marketdata::service::app {

/**
 * @brief Checks and prepares a new projection member of a curve family.
 *
 * The member is the source projection discounting off the anchor. The check
 * builds the party's blueprints of the currency with the member in the
 * source's place and under the source's identifier, so the member reads the
 * source's pillars and nothing is written. The add runs the same check and
 * refuses a member that would not solve.
 */
class ORES_MARKETDATA_SERVICE_EXPORT curve_family_member_service final {
public:
    /**
     * @brief The party's blueprints of the member's currency, with the member
     * in the source's place; pure.
     *
     * The member is derived by the reference data rule that writes it, so the
     * check builds the blueprint the add writes.
     *
     * @return the catalogue, or why the anchor and source cannot form a member.
     */
    [[nodiscard]] static std::variant<std::vector<ores::refdata::domain::ir_curve_bootstrap_config>,
                                      std::string>
    catalogue_with_member(
        const std::vector<ores::refdata::domain::ir_curve_bootstrap_config>& configs,
        const ores::refdata::workflow::curve_family_member_add_request& request);

    /**
     * @brief What the batch made of the member; pure.
     */
    [[nodiscard]] static messaging::curve_family_build_outcome
    outcome_of(const curve_batch_result& batch,
               const std::string& source_config_id,
               const std::string& name);

    /**
     * @brief Why @p name cannot name a new blueprint of the party, or empty; pure.
     */
    [[nodiscard]] static std::string
    name_refusal(const std::vector<ores::refdata::domain::ir_curve_bootstrap_config>& configs,
                 const std::string& name);

    [[nodiscard]] static messaging::check_curve_family_member_response
    check(const ores::database::context& ctx,
          const messaging::check_curve_family_member_request& request,
          std::chrono::system_clock::time_point as_of);

    /**
     * @brief The workflow request that adds the member, once the member checks.
     *
     * Fixes the identifiers of the blueprint and of its output series, so the
     * run's steps write the same rows however often they run.
     *
     * @return the workflow request, or why the member is refused.
     */
    [[nodiscard]] static std::variant<ores::refdata::workflow::curve_family_member_add_request,
                                      std::string>
    prepare_add(const ores::database::context& ctx,
                const messaging::add_curve_family_member_request& request,
                const std::string& modified_by,
                std::chrono::system_clock::time_point as_of);
};

}

#endif
