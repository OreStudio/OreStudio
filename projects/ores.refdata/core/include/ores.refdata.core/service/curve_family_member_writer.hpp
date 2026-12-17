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
#ifndef ORES_REFDATA_CORE_SERVICE_CURVE_FAMILY_MEMBER_WRITER_HPP
#define ORES_REFDATA_CORE_SERVICE_CURVE_FAMILY_MEMBER_WRITER_HPP

#include "ores.database/domain/context_fwd.hpp"
#include "ores.refdata.api/domain/ir_curve_bootstrap_config.hpp"
#include "ores.refdata.api/domain/ir_curve_bootstrap_pillar.hpp"
#include "ores.refdata.api/workflow/curve_family_member_add_workflow.hpp"
#include "ores.refdata.core/export.hpp"
#include <vector>

namespace ores::refdata::service {

/**
 * @brief A new family member: its blueprint and its pillars.
 */
struct ORES_REFDATA_CORE_EXPORT curve_family_member final {
    domain::ir_curve_bootstrap_config config;
    std::vector<domain::ir_curve_bootstrap_pillar> pillars;
};

/**
 * @brief Writes a projection member into a family, as a copy of another
 * projection of the currency re-pointed at the family's anchor.
 *
 * The member reads the quotes its source reads, on the source's pillars, and
 * discounts off the anchor, so it takes the anchor's party and funding basis.
 */
class ORES_REFDATA_CORE_EXPORT curve_family_member_writer final {
public:
    /**
     * @brief The member @p request asks for, derived from its source; pure.
     *
     * @throws std::invalid_argument when the anchor is not a funding blueprint
     * of the source's currency, or the source is not a projection.
     */
    [[nodiscard]] static curve_family_member
    derive(const workflow::curve_family_member_add_request& request,
           const domain::ir_curve_bootstrap_config& anchor,
           const domain::ir_curve_bootstrap_config& source,
           const std::vector<domain::ir_curve_bootstrap_pillar>& source_pillars);

    /**
     * @brief Writes the member in one transaction, unless it is already written.
     *
     * A member whose blueprint exists is left as it is, so a step that runs
     * twice writes it once.
     */
    static void write(const ores::database::context& ctx,
                      const workflow::curve_family_member_add_request& request);
};

}

#endif
