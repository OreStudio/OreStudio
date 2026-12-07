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
#include "ores.http.api/oauth/token_request.hpp"
#include "ores.http.api/oidc/pkce.hpp"
#include <boost/json.hpp>
#include <boost/url/parse_query.hpp>
#include <map>

namespace ores::http::oauth {

namespace {

std::unexpected<token_fault> unreadable(std::string description) {
    return std::unexpected(token_fault{"invalid_request", std::move(description)});
}

}

std::expected<token_parameters, token_fault> read_token_form(std::string_view body) {
    const auto parsed = boost::urls::parse_query(body);
    if (!parsed)
        return unreadable("The body is not a form.");

    boost::urls::encoding_opts form;
    form.space_as_plus = true;
    std::map<std::string, std::string, std::less<>> members;
    for (const auto& member : *parsed) {
        auto name = member.key.decode(form);
        if (!members.emplace(std::move(name), member.value.decode(form)).second)
            return unreadable("A member is stated twice.");
    }

    const auto of = [&](std::string_view name) {
        const auto found = members.find(name);
        return found == members.end() ? std::string{} : found->second;
    };
    return token_parameters{.grant_type = of("grant_type"),
                            .code = of("code"),
                            .redirect_uri = of("redirect_uri"),
                            .client_id = of("client_id"),
                            .code_verifier = of("code_verifier"),
                            .resource = of("resource"),
                            .refresh_token = of("refresh_token")};
}

std::optional<token_fault> code_exchange_fault(const token_parameters& asked,
                                               const authorization_request& approved) {
    const auto refused = [](std::string description) {
        return token_fault{"invalid_grant", std::move(description)};
    };
    if (asked.client_id.empty() || asked.redirect_uri.empty() || asked.code_verifier.empty())
        return token_fault{"invalid_request",
                           "State the client, the redirect address and the code verifier."};
    if (asked.client_id != approved.client_id)
        return refused("The code was given to another client.");
    if (asked.redirect_uri != approved.redirect_uri)
        return refused("The code was given for another redirect address.");
    if (!oidc::is_valid_verifier(asked.code_verifier) ||
        oidc::challenge_of(asked.code_verifier) != approved.code_challenge)
        return refused("The code verifier does not answer the code's challenge.");
    if (!asked.resource.empty() && asked.resource != approved.resource)
        return token_fault{"invalid_target", "The code was given for another resource."};
    return std::nullopt;
}

std::string token_answer(std::string_view access_token,
                         std::int64_t expires_in,
                         std::string_view refresh_token) {
    boost::json::object answer;
    answer["access_token"] = access_token;
    answer["token_type"] = "Bearer";
    answer["expires_in"] = expires_in;
    answer["refresh_token"] = refresh_token;
    return boost::json::serialize(answer);
}

std::string token_refusal(const token_fault& fault) {
    boost::json::object answer;
    answer["error"] = fault.code;
    answer["error_description"] = fault.description;
    return boost::json::serialize(answer);
}

}
