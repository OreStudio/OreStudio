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
#ifndef ORES_MARKETDATA_SERVICE_APP_CURVE_FAMILY_BUILDER_HPP
#define ORES_MARKETDATA_SERVICE_APP_CURVE_FAMILY_BUILDER_HPP

#include "ores.database/domain/context_fwd.hpp"
#include "ores.marketdata.api/messaging/curve_family_operations_protocol.hpp"
#include "ores.marketdata.service/app/curve_batch_service.hpp"
#include "ores.marketdata.service/export.hpp"
#include <chrono>
#include <vector>

namespace ores::marketdata::service::app {

/**
 * @brief Builds one party's members in one currency now, and stores candidates.
 *
 * The build is the batch build over the currency's blueprints: one read of the
 * inputs, one solve in the plan's order. Every solved member is stored as a
 * candidate in one transaction. Nothing is published.
 */
class ORES_MARKETDATA_SERVICE_EXPORT curve_family_builder final {
public:
    /**
     * @brief The reply a batch comes to, one outcome per member in plan order; pure.
     */
    [[nodiscard]] static messaging::build_curve_family_response
    answer(const std::vector<ores::refdata::domain::ir_curve_bootstrap_config>& configs,
           const curve_batch_result& batch);

    /**
     * @brief Reads the party's blueprints in the currency, builds them at @p as_of,
     * and stores each solved member as a candidate.
     */
    [[nodiscard]] static messaging::build_curve_family_response
    build(const ores::database::context& ctx,
          const messaging::build_curve_family_request& request,
          std::chrono::system_clock::time_point as_of);
};

}

#endif
