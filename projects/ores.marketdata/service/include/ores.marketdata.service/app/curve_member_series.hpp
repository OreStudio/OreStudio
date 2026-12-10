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
#ifndef ORES_MARKETDATA_SERVICE_APP_CURVE_MEMBER_SERIES_HPP
#define ORES_MARKETDATA_SERVICE_APP_CURVE_MEMBER_SERIES_HPP

#include "ores.database/domain/context_fwd.hpp"
#include "ores.marketdata.api/domain/market_series.hpp"
#include "ores.refdata.api/workflow/curve_family_member_add_workflow.hpp"
#include <string>

namespace ores::marketdata::service::app {

/**
 * @brief The output series of a new curve family member.
 *
 * A blueprint names its output series before its first build, and the
 * republish refuses one that does not exist, so the series is written first.
 * It sits at the curve's own address, on the member's party, as the seeded
 * members' series do.
 */
class curve_member_series final {
public:
    /**
     * @brief The series @p request asks for; pure.
     *
     * @throws std::invalid_argument when the member's name or currency gives no
     * curve series address.
     */
    [[nodiscard]] static domain::market_series
    make(const refdata::workflow::curve_family_member_add_request& request);

    /**
     * @brief Why the member's series cannot be written, or empty.
     *
     * Another series of the party at the member's address takes the address
     * the member needs, so the member's name is taken.
     */
    [[nodiscard]] static std::string
    clash(const ores::database::context& ctx,
          const refdata::workflow::curve_family_member_add_request& request);

    /**
     * @brief Writes the series unless it is already written, so a step that
     * runs twice writes it once.
     *
     * @throws std::runtime_error when another series holds the address.
     */
    static void write(const ores::database::context& ctx,
                      const refdata::workflow::curve_family_member_add_request& request);
};

}

#endif
