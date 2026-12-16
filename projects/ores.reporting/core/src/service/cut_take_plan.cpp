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
#include "ores.reporting.core/service/cut_take_plan.hpp"
#include <boost/uuid/uuid_io.hpp>
#include <algorithm>
#include <chrono>

namespace ores::reporting::service {

domain::cut plan_take(const cut_take_plan& plan,
                      const domain::cut_kind& kind,
                      boost::uuids::uuid id,
                      int take_ordinal) {
    domain::cut cut;
    cut.id = id;

    cut.kind_code = plan.kind_code;
    cut.scope_code = plan.scope_code;
    cut.business_centre_code = plan.business_centre_code;
    cut.party_id = plan.party_id;
    cut.timepoint = plan.timepoint;
    cut.timepoint_timezone = plan.timepoint_timezone;
    cut.cut_time_code = plan.cut_time_code;
    cut.take_ordinal = take_ordinal;

    cut.market_data_snapshot_id = plan.market_data_snapshot_id;
    cut.deal_population_id = plan.deal_population_id;
    cut.reference_data_version = plan.reference_data_version;
    cut.engine_version = plan.engine_version;
    cut.code_version = plan.code_version;

    cut.taken_by = plan.taken_by;
    cut.taken_at = plan.taken_at;

    const auto facts = kind_facts_of(kind);
    cut.requires_authorisation = facts.requires_authorisation;
    cut.output_is_indicative = facts.output_is_indicative;
    cut.retention_months = facts.retention_months;
    cut.retention_destination_code = facts.retention_destination_code;
    cut.legal_hold = facts.legal_hold;

    cut.modified_by = plan.taken_by;
    cut.performed_by = plan.taken_by;
    cut.change_reason_code = plan.change_reason_code;
    cut.change_commentary = plan.change_commentary;
    return cut;
}

cut_kind_facts kind_facts_of(const domain::cut_kind& kind) {
    return {.requires_authorisation = kind.approval_kind_code.has_value(),
            .output_is_indicative = kind.output_is_indicative,
            .retention_months = kind.retention_months,
            .retention_destination_code = kind.retention_destination_code,
            .legal_hold = kind.legal_hold_default};
}

// The day is the UTC day, for a take and for a retake alike, so the two agree
// on which takes share an occasion.
take_day day_of(const std::chrono::system_clock::time_point& at) {
    const auto day = std::chrono::floor<std::chrono::days>(at);
    return {.from = day, .to = day + std::chrono::days{1}};
}

int next_take_ordinal(const std::vector<domain::cut>& same_occasion) {
    int highest = 0;
    for (const auto& cut : same_occasion)
        highest = std::max(highest, cut.take_ordinal);
    return highest + 1;
}

domain::cut plan_retake(const domain::cut& source,
                        const std::string& engine_version,
                        boost::uuids::uuid id,
                        int take_ordinal,
                        const std::string& taken_by,
                        std::chrono::system_clock::time_point taken_at) {
    domain::cut cut;
    cut.id = id;

    cut.kind_code = source.kind_code;
    cut.scope_code = source.scope_code;
    cut.business_centre_code = source.business_centre_code;
    cut.party_id = source.party_id;
    cut.timepoint = source.timepoint;
    cut.timepoint_timezone = source.timepoint_timezone;
    cut.cut_time_code = source.cut_time_code;
    cut.take_ordinal = take_ordinal;

    cut.market_data_snapshot_id = source.market_data_snapshot_id;
    cut.deal_population_id = source.deal_population_id;
    cut.reference_data_version = source.reference_data_version;
    cut.engine_version = engine_version;
    cut.code_version = source.code_version;
    cut.retaken_from_cut_id = source.id;

    cut.taken_by = taken_by;
    cut.taken_at = taken_at;

    // The source carries the occasion's authorisation; a retake exists to be
    // compared, so it waits on no signature and its values are indicative.
    cut.requires_authorisation = false;
    cut.output_is_indicative = true;
    cut.retention_months = source.retention_months;
    cut.retention_destination_code = source.retention_destination_code;
    cut.legal_hold = source.legal_hold;

    cut.modified_by = taken_by;
    cut.performed_by = taken_by;
    cut.change_reason_code = "system.new_record";
    cut.change_commentary = "Retaken from cut " + boost::uuids::to_string(source.id) +
                            " under engine " + engine_version + " for a comparison.";
    return cut;
}

std::optional<domain::cut> find_retake(const std::vector<domain::cut>& same_occasion,
                                       const domain::cut& source,
                                       const std::string& engine_version) {
    for (const auto& cut : same_occasion)
        if (cut.retaken_from_cut_id == source.id && cut.engine_version == engine_version)
            return cut;
    return std::nullopt;
}

std::vector<domain::cut> without_retakes(std::vector<domain::cut> cuts) {
    std::erase_if(cuts, [](const domain::cut& cut) { return cut.retaken_from_cut_id.has_value(); });
    return cuts;
}

}
