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
#include "ores.iam.api/generators/assistant_turn_generator.hpp"
#include "ores.utility/generation/generation_keys.hpp"
#include <atomic>
#include <faker-cxx/faker.h> // IWYU pragma: keep.
#include <string>
#include <unordered_set>

namespace ores::iam::generators {

using ores::utility::generation::generation_keys;

domain::assistant_turn
generate_synthetic_assistant_turn([[maybe_unused]] utility::generation::generation_context& ctx) {
    [[maybe_unused]] static std::atomic<int> counter{0};

    domain::assistant_turn r;
    const auto idx = counter.fetch_add(1, std::memory_order_relaxed);
    r.id = std::string(faker::word::noun()) + "-" + std::to_string(idx);
    r.conversation_id = std::string(faker::word::noun());
    r.tenant_id = std::string(faker::word::noun());
    r.question = std::string(faker::word::noun());
    r.retrieval = std::string(faker::word::noun());
    r.answer = std::string(faker::word::noun());
    r.thought = std::string(faker::word::noun());
    r.status = std::string(faker::word::noun());
    r.done = std::string(faker::word::noun());
    r.failure = std::string(faker::word::noun());
    r.model = std::string(faker::word::noun());
    return r;
}

std::vector<domain::assistant_turn>
generate_synthetic_assistant_turns(std::size_t n, utility::generation::generation_context& ctx) {
    std::vector<domain::assistant_turn> r;
    r.reserve(n);
    while (r.size() < n)
        r.push_back(generate_synthetic_assistant_turn(ctx));
    return r;
}

}
