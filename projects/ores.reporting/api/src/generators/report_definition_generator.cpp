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
/**
 * AUTO-GENERATED FILE - DO NOT EDIT MANUALLY
 * Template: cpp_domain_type_generator.cpp.mustache
 * To modify, update the template and regenerate.
 */
#include "ores.reporting.api/generators/report_definition_generator.hpp"
#include "ores.utility/generation/generation_keys.hpp"
#include "ores.utility/uuid/tenant_id.hpp"
#include <atomic>
#include <faker-cxx/faker.h> // IWYU pragma: keep.
#include <string>
#include <unordered_set>

namespace ores::reporting::generators {

using ores::utility::generation::generation_keys;

domain::report_definition
generate_synthetic_report_definition(utility::generation::generation_context& ctx) {
    [[maybe_unused]] static std::atomic<int> counter{0};
    const auto modified_by = ctx.env().get_or(std::string(generation_keys::modified_by), "system");
    const auto tid_str =
        ctx.env().get_or(std::string(generation_keys::tenant_id), std::string("system"));

    domain::report_definition r;
    r.version = 0;
    r.tenant_id =
        utility::uuid::tenant_id::from_string(tid_str).value_or(utility::uuid::tenant_id::system());
    r.id = ctx.generate_uuid();
    const auto idx = counter.fetch_add(1, std::memory_order_relaxed);
    r.name = std::string(faker::word::noun()) + "_report" + "-" + std::to_string(idx);
    r.party_id = ctx.generate_uuid();
    r.description = std::string(faker::lorem::sentence());
    r.report_type = std::string("risk");
    r.fsm_state_id = std::nullopt;
    r.schedule_expression = std::string("0 6 * * 1");
    r.concurrency_policy = std::string("skip");
    r.scheduler_job_id = std::nullopt;
    r.run_grant_id = std::nullopt;
    r.pre_processing = std::string("execute");
    r.prepared_input_key = std::string{};
    r.post_processing = std::string("execute");
    r.skipped_families = std::string{};
    r.sensitivity_targets = std::string{};
    r.is_official = true;
    r.regulatory_book_type = std::nullopt;
    r.cut_kind_code = std::nullopt;
    r.cut_id = std::nullopt;
    r.app_version_id = std::nullopt;
    r.device = std::nullopt;
    r.app_id = std::nullopt;
    r.modified_by = modified_by;
    r.performed_by = modified_by;
    r.change_reason_code = "system.test";
    r.change_commentary = "Synthetic test data";
    r.recorded_at = ctx.past_timepoint();
    return r;
}

std::vector<domain::report_definition>
generate_synthetic_report_definitions(std::size_t n, utility::generation::generation_context& ctx) {
    std::vector<domain::report_definition> r;
    r.reserve(n);
    while (r.size() < n)
        r.push_back(generate_synthetic_report_definition(ctx));
    return r;
}

}
