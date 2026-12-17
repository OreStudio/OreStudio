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
#include "ores.synthetic.api/generators/vol_contributor_generator.hpp"
#include "ores.utility/generation/generation_keys.hpp"
#include "ores.utility/uuid/tenant_id.hpp"
#include <atomic>
#include <faker-cxx/faker.h> // IWYU pragma: keep.
#include <string>
#include <unordered_set>

namespace ores::synthetic::generators {

using ores::utility::generation::generation_keys;

domain::vol_contributor
generate_synthetic_vol_contributor(utility::generation::generation_context& ctx) {
    [[maybe_unused]] static std::atomic<int> counter{0};
    const auto modified_by = ctx.env().get_or(std::string(generation_keys::modified_by), "system");
    const auto tid_str =
        ctx.env().get_or(std::string(generation_keys::tenant_id), std::string("system"));

    domain::vol_contributor r;
    r.version = 0;
    r.tenant_id =
        utility::uuid::tenant_id::from_string(tid_str).value_or(utility::uuid::tenant_id::system());
    r.id = ctx.generate_uuid();
    const auto idx = counter.fetch_add(1, std::memory_order_relaxed);
    r.party_id = ctx.generate_uuid();
    r.provider_code = // no_generator_suffix: the column is validated against the provider
                      // catalogue, so the row cycles through providers it holds.
        [idx] {
            static constexpr const char* providers[] = {
                "bloomberg", "lseg", "ice", "tradeweb", "demo", "orestudio", "ore", "composite"};
            return std::string(providers[idx % std::size(providers)]);
        }();
    r.surface_kind = // no_generator_suffix: the column is checked against the kinds, so each pass
                     // over the providers takes the next kind.
        std::string((idx / 8) % 3 == 0 ? "fx" :
                    (idx / 8) % 3 == 1 ? "swaption" :
                                         "cap_floor");
    r.noise = 0.002;
    r.wing_widening = 1.0;
    r.expiry_widening = 0.5;
    r.quote_step = 0.0005;
    r.missing_probability = 0.02;
    r.stale_probability = 0.05;
    r.outlier_probability = 0.001;
    r.outlier_size = 0.01;
    r.bias = 0.0;
    r.modified_by = modified_by;
    r.performed_by = modified_by;
    r.change_reason_code = "system.test";
    r.change_commentary = "Synthetic test data";
    r.recorded_at = ctx.past_timepoint();
    return r;
}

std::vector<domain::vol_contributor>
generate_synthetic_vol_contributors(std::size_t n, utility::generation::generation_context& ctx) {
    std::vector<domain::vol_contributor> r;
    r.reserve(n);
    while (r.size() < n)
        r.push_back(generate_synthetic_vol_contributor(ctx));
    return r;
}

}
