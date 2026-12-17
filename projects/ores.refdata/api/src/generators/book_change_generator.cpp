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
#include "ores.refdata.api/generators/book_change_generator.hpp"
#include "ores.utility/generation/generation_keys.hpp"
#include "ores.utility/uuid/tenant_id.hpp"
#include <atomic>
#include <faker-cxx/faker.h> // IWYU pragma: keep.
#include <string>
#include <unordered_set>

namespace ores::refdata::generators {

using ores::utility::generation::generation_keys;

domain::book_change generate_synthetic_book_change(utility::generation::generation_context& ctx) {
    const auto modified_by = ctx.env().get_or(std::string(generation_keys::modified_by), "system");
    const auto tid_str =
        ctx.env().get_or(std::string(generation_keys::tenant_id), std::string("system"));

    domain::book_change r;
    r.version = 0;
    r.tenant_id =
        utility::uuid::tenant_id::from_string(tid_str).value_or(utility::uuid::tenant_id::system());
    r.id = ctx.generate_uuid();
    r.request_id = ctx.generate_uuid();
    r.line_no = 1;
    r.operation = std::string("put");
    r.base_version = 0;
    r.applied = false;
    r.entity_id = ctx.generate_uuid();
    r.party_id = ctx.generate_uuid();
    r.name = std::string("BOOK_") + std::to_string(faker::number::integer(1, 999));
    r.description = std::string(faker::lorem::sentence());
    r.parent_portfolio_id = ctx.generate_uuid();
    r.owner_unit_id = std::nullopt;
    r.functional_currency = // X-0 is the sentinel code the eventing integration fixture seeds
                            // before writing this row: the functional-currency trigger accepts only
                            // codes of active currencies for the write tenant, so no fixed code is
                            // valid on its own and the seed must come first. A caller that does not
                            // seed it must overwrite this with a code it has written, or the insert
                            // is rejected.
        std::string("X-0");
    r.gl_account_ref = std::string("GL-10150-TEST");
    r.cost_center = std::string("CC-001");
    r.book_status = std::string("Active");
    r.regulatory_book_type = std::string("Trading");
    r.book_purpose_type = std::string("Trading");
    r.ledger_feed_type = std::string("None");
    r.valuation_route = std::string("Grid");
    r.is_sweepable = false;
    r.restricts_product_types = false;
    r.rates_centre_code = std::string("WRLD");
    r.sandbox_id = std::nullopt;
    r.modified_by = modified_by;
    r.performed_by = modified_by;
    r.change_reason_code = "system.test";
    r.change_commentary = "Synthetic test data";
    r.recorded_at = ctx.past_timepoint();
    return r;
}

std::vector<domain::book_change>
generate_synthetic_book_changes(std::size_t n, utility::generation::generation_context& ctx) {
    std::vector<domain::book_change> r;
    r.reserve(n);
    while (r.size() < n)
        r.push_back(generate_synthetic_book_change(ctx));
    return r;
}

}
