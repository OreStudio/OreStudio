/* -*- mode: c++; tab-width: 4; c-basic-offset: 4; indent-tabs-mode: nil -*-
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
#include "ores.http/routes/iam/pending_sign_in.hpp"
#include <utility>

namespace ores::http::routes::iam {

void pending_sign_ins::put(const std::string& state, pending_sign_in flow) {
    const auto now = std::chrono::system_clock::now();
    std::lock_guard lock(mutex_);
    std::erase_if(flows_, [&](const auto& kept) { return kept.second.expires_at <= now; });
    flows_[state] = entry{std::move(flow), now + lifetime};
}

std::optional<pending_sign_in> pending_sign_ins::take(const std::string& state) {
    const auto now = std::chrono::system_clock::now();
    std::lock_guard lock(mutex_);
    const auto it = flows_.find(state);
    if (it == flows_.end())
        return std::nullopt;
    if (it->second.expires_at <= now) {
        flows_.erase(it);
        return std::nullopt;
    }
    auto flow = std::move(it->second.flow);
    flows_.erase(it);
    return flow;
}

std::size_t pending_sign_ins::size() const {
    std::lock_guard lock(mutex_);
    return flows_.size();
}

}
