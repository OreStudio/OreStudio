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
#include "ores.http.api/oauth/authorization_request.hpp"
#include "ores.http.api/oidc/pkce.hpp"
#include <boost/url/parse.hpp>
#include <boost/url/url.hpp>
#include <algorithm>
#include <cctype>

namespace ores::http::oauth {

namespace {

constexpr std::size_t s256_challenge_length = 43;
constexpr std::size_t longest_state = 1024;
constexpr std::size_t longest_agent_name = 64;
constexpr std::size_t client_mark_length = 8;

bool is_base64url(std::string_view text) {
    return std::ranges::all_of(
        text, [](unsigned char c) { return std::isalnum(c) != 0 || c == '-' || c == '_'; });
}

std::unexpected<authorization_fault> fault(std::string code, std::string description) {
    return std::unexpected(authorization_fault{std::move(code), std::move(description)});
}

}

std::expected<authorization_request, authorization_fault>
read_authorization_request(const authorization_parameters& asked, std::string_view resource) {
    if (asked.response_type != "code")
        return fault("unsupported_response_type", "This server answers a request for a code only.");
    if (asked.state.size() > longest_state)
        return fault("invalid_request", "The state is too long.");
    if (asked.code_challenge_method != "S256")
        return fault("invalid_request", "A code challenge of the S256 method is required.");
    if (asked.code_challenge.size() != s256_challenge_length || !is_base64url(asked.code_challenge))
        return fault("invalid_request", "The code challenge is not an S256 challenge.");
    if (asked.resource != resource)
        return fault("invalid_target",
                     "This server gives tokens for " + std::string(resource) + " only.");
    return authorization_request{.client_id = asked.client_id,
                                 .redirect_uri = asked.redirect_uri,
                                 .state = asked.state,
                                 .code_challenge = asked.code_challenge,
                                 .resource = asked.resource};
}

std::string redirect_with(std::string_view redirect_uri,
                          const std::vector<std::pair<std::string, std::string>>& members) {
    const auto parsed = boost::urls::parse_uri(redirect_uri);
    if (!parsed)
        return {};
    boost::urls::url address(*parsed);
    auto params = address.params();
    for (const auto& [name, value] : members)
        if (!value.empty())
            params.append({name, value});
    return std::string(address.buffer());
}

std::string redirect_authority(std::string_view redirect_uri) {
    const auto parsed = boost::urls::parse_uri(redirect_uri);
    return parsed ? std::string(parsed->encoded_host_and_port()) : std::string{};
}

std::string agent_name_of(std::string_view client_name, std::string_view client_id) {
    const auto mark = oidc::challenge_of(client_id).substr(0, client_mark_length);
    const auto longest_stem = longest_agent_name - client_mark_length - 1;
    std::string stem;
    for (const unsigned char c : client_name) {
        if (stem.size() == longest_stem)
            break;
        if (std::isalnum(c) != 0 || c == '.' || c == '_' || c == '-')
            stem.push_back(static_cast<char>(c));
        else if (!stem.empty() && stem.back() != '-')
            stem.push_back('-');
    }
    while (!stem.empty() && stem.back() == '-')
        stem.pop_back();
    return (stem.empty() ? std::string("client") : stem) + "-" + mark;
}

}
