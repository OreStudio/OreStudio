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
#ifndef ORES_REPORTING_CORE_SERVICE_COMPOSITE_PLAN_HPP
#define ORES_REPORTING_CORE_SERVICE_COMPOSITE_PLAN_HPP

#include "ores.database/domain/context_fwd.hpp"
#include "ores.reporting.api/domain/report_definition.hpp"
#include "ores.reporting.core/export.hpp"
#include <chrono>
#include <expected>
#include <string>
#include <vector>

namespace ores::reporting::service {

/**
 * @brief What a composite's admission reads from its members before the run starts.
 *
 * The trigger budgets the composite's wait and secures each launched member's
 * consent to run, and both need the launched members, through any composite
 * among them. The dependency graph is acyclic, which the member guard enforces,
 * so the walk ends; it still stops at a depth no real composite reaches, rather
 * than trust the store for its own termination.
 */
struct composite_plan {
    /// How long the wait on the members may take: the longest launched member's chain, plus the
    /// margin.
    std::chrono::seconds await_budget{0};
    /// Every definition the run will launch, through any composite among the members.
    std::vector<domain::report_definition> launched;
};

/**
 * @brief The composite plan of @p def, or the sentence that refuses the run.
 *
 * @param tenant_ctx The tenant the composite belongs to, where its members live.
 * @param system_ctx The system tenant, where the report types are seeded.
 * @param def The composite's definition.
 * @param kind The composite's kind, which each child inherits.
 */
[[nodiscard]] ORES_REPORTING_CORE_EXPORT std::expected<composite_plan, std::string>
plan_composite(const ores::database::context& tenant_ctx,
               const ores::database::context& system_ctx,
               const domain::report_definition& def,
               const std::string& kind);

}

#endif
