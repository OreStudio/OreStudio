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
#include "ores.refdata.service/messaging/portfolio_proposal_mapping.hpp"
#include <algorithm>
#include <string>

namespace ores::refdata::messaging {

std::string invalid_lines(const std::vector<domain::portfolio_change>& lines) {
    if (lines.empty())
        return "Propose at least one change.";
    for (const auto& l : lines) {
        if (l.operation != "put" && l.operation != "delete")
            return "The operation must be put or delete: " + l.operation;
    }
    return {};
}

std::vector<std::string> required_permissions(const std::vector<domain::portfolio_change>& lines) {
    const bool deletes =
        std::ranges::any_of(lines, [](const auto& l) { return l.operation == "delete"; });
    const bool writes =
        std::ranges::any_of(lines, [](const auto& l) { return l.operation == "put"; });

    std::vector<std::string> needed;
    if (writes)
        needed.push_back("refdata::portfolios:write");
    if (deletes)
        needed.push_back("refdata::portfolios:delete");
    return needed;
}

step_result recheck_step_result(const service::portfolio_preview& preview) {
    for (const auto& l : preview.lines) {
        if (!l.refusal.empty())
            return {.completed = false,
                    .error = "Line " + std::to_string(l.line_no) + ": " + l.refusal};
    }
    return {.completed = true, .error = {}};
}

step_result apply_step_result(const service::portfolio_apply& applied) {
    if (applied.applied)
        return {.completed = true, .error = {}};
    if (applied.transient)
        return {.completed = false,
                .error = "Could not apply now, and the apply may run again: " + applied.refusal};
    if (applied.failed_line > 0)
        return {.completed = false,
                .error = "Line " + std::to_string(applied.failed_line) + ": " + applied.refusal};
    return {.completed = false, .error = applied.refusal};
}

std::vector<portfolio_line_outcome> to_outcomes(const service::portfolio_preview& preview) {
    std::vector<portfolio_line_outcome> out;
    out.reserve(preview.lines.size());
    for (const auto& l : preview.lines) {
        out.push_back({.line_no = l.line_no,
                       .operation = l.operation,
                       .entity_id = l.entity_id,
                       .columns = l.columns,
                       .refusal = l.refusal,
                       .part_codes = l.part_codes});
    }
    return out;
}

std::vector<portfolio_change_delta>
to_portfolio_deltas(const std::vector<service::line_delta>& deltas) {
    std::vector<portfolio_change_delta> out;
    out.reserve(deltas.size());
    for (const auto& d : deltas) {
        portfolio_change_delta wire{.line_no = d.line_no,
                                    .operation = d.operation,
                                    .entity_id = d.entity_id,
                                    .base_version = d.base_version,
                                    .applied = d.applied,
                                    .fields = {}};
        for (const auto& f : d.fields) {
            wire.fields.push_back(portfolio_field_delta{
                .name = f.name, .before = f.before, .after = f.after, .changed = f.changed});
        }
        out.push_back(std::move(wire));
    }
    return out;
}

}
