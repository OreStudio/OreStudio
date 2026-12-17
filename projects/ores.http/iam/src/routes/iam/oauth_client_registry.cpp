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
#include <vector>

namespace ores::http::routes::iam {

namespace {

std::string lowercase(std::string_view text) {
    std::string out(text);
    std::ranges::transform(
        out, out.begin(), [](unsigned char c) { return static_cast<char>(std::tolower(c)); });
    return out;
}

std::string trimmed(std::string_view text) {
    const auto first = text.find_first_not_of(" \t");
    if (first == std::string_view::npos)
        return {};
    return std::string(text.substr(first, text.find_last_not_of(" \t") - first + 1));
}

/// The directives of a Cache-Control value, each in lower case and trimmed.
std::vector<std::string> directives_of(std::string_view stated) {
    std::vector<std::string> out;
    while (!stated.empty()) {
        const auto comma = stated.find(',');
        out.push_back(lowercase(trimmed(stated.substr(0, comma))));
        if (comma == std::string_view::npos)
            break;
        stated.remove_prefix(comma + 1);
    }
    return out;
}

/// Whether @p content_type names JSON: application/json, or a type ending +json.
bool is_json(std::string_view content_type) {
    const auto media = lowercase(trimmed(content_type.substr(0, content_type.find(';'))));
    return media == "application/json" || media.ends_with("+json");
}

}

std::chrono::seconds oauth_client_lifetime(std::string_view stated,
                                           std::chrono::seconds otherwise) {
    auto lifetime = otherwise;
    for (const auto& directive : directives_of(stated)) {
        if (directive == "no-store" || directive == "no-cache")
            return std::chrono::seconds(0);
        constexpr std::string_view name = "max-age=";
        if (!directive.starts_with(name))
            continue;
        const auto digits = std::string_view(directive).substr(name.size());
        if (digits.empty() ||
            !std::ranges::all_of(digits, [](unsigned char c) { return std::isdigit(c); }))
            continue;
        long long seconds = 0;
        const auto read = std::from_chars(digits.data(), digits.data() + digits.size(), seconds);
        // A number too large to read is a lifetime longer than any the registry keeps.
        lifetime =
            read.ec == std::errc{} ? std::chrono::seconds(seconds) : std::chrono::seconds::max();
    }
    return lifetime;
}

oauth_client_registry::oauth_client_registry(ores::http::client::net::transport& transport,
                                             oauth_client_registry_options options)
    : transport_(transport)
    , options_(std::move(options)) {}

void oauth_client_registry::make_room(std::chrono::steady_clock::time_point now) {
    std::erase_if(kept_, [&](const auto& entry) { return entry.second.until <= now; });
    while (kept_.size() >= options_.most_kept && !kept_.empty())
        kept_.erase(std::ranges::min_element(
            kept_, {}, [](const auto& entry) { return entry.second.until; }));
}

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
    if (!is_json(answer->content_type))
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
        make_room(now);
        kept_.insert_or_assign(id, kept{.client = *read, .until = now + lifetime});
    }
    return read;
}

}
