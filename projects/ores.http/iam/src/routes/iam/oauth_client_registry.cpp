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
#include "ores.http/routes/iam/oauth_client_registry.hpp"
#include <algorithm>
#include <cctype>
#include <charconv>

namespace ores::http::routes::iam {

namespace {

std::string lowercase(std::string_view text) {
    std::string out(text);
    std::ranges::transform(
        out, out.begin(), [](unsigned char c) { return static_cast<char>(std::tolower(c)); });
    return out;
}

}

std::chrono::seconds oauth_client_lifetime(std::string_view stated,
                                           std::chrono::seconds otherwise) {
    const auto rule = lowercase(stated);
    if (rule.find("no-store") != std::string::npos || rule.find("no-cache") != std::string::npos)
        return std::chrono::seconds(0);
    constexpr std::string_view name = "max-age=";
    const auto at = rule.find(name);
    if (at == std::string::npos)
        return otherwise;
    long long seconds = 0;
    const auto* from = rule.data() + at + name.size();
    const auto read = std::from_chars(from, rule.data() + rule.size(), seconds);
    if (read.ec != std::errc{} || seconds < 0)
        return otherwise;
    return std::chrono::seconds(seconds);
}

oauth_client_registry::oauth_client_registry(ores::http::client::net::transport& transport,
                                             oauth_client_registry_options options)
    : transport_(transport)
    , options_(std::move(options)) {}

std::expected<ores::http::oauth::client, std::string>
oauth_client_registry::find(const std::string& id) {
    if (const auto refusal = ores::http::oauth::client_identifier_refusal(id))
        return std::unexpected(*refusal);

    const auto now = options_.now();
    {
        const std::lock_guard lock(mutex_);
        if (const auto found = kept_.find(id); found != kept_.end()) {
            if (now < found->second.until)
                return found->second.client;
            kept_.erase(found);
        }
    }

    const auto answer = transport_.get(id, options_.limits);
    if (!answer)
        return std::unexpected("The client's document could not be read: " +
                               answer.error().message);
    if (answer->status != 200)
        return std::unexpected("The client's document answered status " +
                               std::to_string(answer->status) + ".");
    if (lowercase(answer->content_type).find("json") == std::string::npos)
        return std::unexpected("The client's document is not served as JSON.");

    auto read = ores::http::oauth::parse_client_document(id, answer->body);
    if (!read)
        return read;

    const auto stated = answer->headers.find("cache-control");
    const auto lifetime = std::min(
        oauth_client_lifetime(stated == answer->headers.end() ? std::string_view{} : stated->second,
                              options_.default_lifetime),
        options_.longest_lifetime);
    if (lifetime > std::chrono::seconds(0)) {
        const std::lock_guard lock(mutex_);
        kept_.insert_or_assign(id, kept{.client = *read, .until = now + lifetime});
    }
    return read;
}

}
