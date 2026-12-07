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
#include "ores.http/routes/iam/oauth_authorizations.hpp"
#include "ores.http.api/oidc/provider_metadata.hpp"
#include <utility>

namespace ores::http::routes::iam {

oauth_authorizations::oauth_authorizations(oauth_authorizations_options options)
    : options_(std::move(options)) {
    if (!options_.make_token)
        options_.make_token = [] {
            return ores::http::oidc::random_token();
        };
}

void oauth_authorizations::drop_expired(std::chrono::steady_clock::time_point now) {
    std::erase_if(waiting_, [&](const auto& kept) { return kept.second.expires_at <= now; });
    std::erase_if(granted_, [&](const auto& kept) { return kept.second.expires_at <= now; });
}

std::optional<std::string> oauth_authorizations::ask(oauth_asked asked) {
    const auto now = options_.now();
    auto id = options_.make_token();
    std::lock_guard lock(mutex_);
    drop_expired(now);
    if (id.empty() || waiting_.size() >= options_.most_kept || waiting_.contains(id))
        return std::nullopt;
    waiting_.emplace(id, waiting{std::move(asked), now + options_.decision_lifetime});
    return id;
}

oauth_authorizations::waiting* oauth_authorizations::bound_to(
    const std::string& id, const std::string& reader, std::chrono::steady_clock::time_point now) {
    const auto it = waiting_.find(id);
    if (reader.empty() || it == waiting_.end() || it->second.expires_at <= now)
        return nullptr;
    auto& kept = it->second;
    if (kept.reader.empty())
        kept.reader = reader;
    return kept.reader == reader ? &kept : nullptr;
}

std::optional<oauth_asked> oauth_authorizations::find(const std::string& id,
                                                      const std::string& reader) {
    const auto now = options_.now();
    std::lock_guard lock(mutex_);
    const auto* kept = bound_to(id, reader, now);
    return kept != nullptr ? std::optional(kept->asked) : std::nullopt;
}

std::optional<oauth_asked> oauth_authorizations::claim(const std::string& id,
                                                       const std::string& reader) {
    const auto now = options_.now();
    std::lock_guard lock(mutex_);
    auto* kept = bound_to(id, reader, now);
    if (kept == nullptr || kept->claimed)
        return std::nullopt;
    kept->claimed = true;
    return kept->asked;
}

void oauth_authorizations::release(const std::string& id) {
    std::lock_guard lock(mutex_);
    if (const auto it = waiting_.find(id); it != waiting_.end())
        it->second.claimed = false;
}

void oauth_authorizations::close(const std::string& id) {
    std::lock_guard lock(mutex_);
    waiting_.erase(id);
}

std::optional<std::string> oauth_authorizations::approve(oauth_approved approved) {
    const auto now = options_.now();
    auto code = options_.make_token();
    std::lock_guard lock(mutex_);
    drop_expired(now);
    if (code.empty() || granted_.contains(code))
        return std::nullopt;
    granted_.emplace(code, granted{std::move(approved), now + options_.code_lifetime});
    return code;
}

std::optional<oauth_approved> oauth_authorizations::redeem(const std::string& code) {
    const auto now = options_.now();
    std::lock_guard lock(mutex_);
    const auto it = granted_.find(code);
    if (it == granted_.end())
        return std::nullopt;
    auto approved = std::move(it->second.approved);
    const auto live = it->second.expires_at > now;
    granted_.erase(it);
    return live ? std::optional(std::move(approved)) : std::nullopt;
}

}
