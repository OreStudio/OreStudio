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
#include "ores.http.api/oidc/provider_metadata.hpp"
#include "ores.http.api/oidc/base64url.hpp"
#include "ores.http.api/oidc/pkce.hpp"
#include <boost/json.hpp>
#include <boost/url.hpp>
#include <array>
#include <cstdint>
#include <openssl/rand.h>
#include <span>

namespace ores::http::oidc {

namespace {

namespace json = boost::json;

std::string read_document_string(const json::object& object, std::string_view name) {
    if (const auto* value = object.if_contains(name))
        if (value->is_string())
            return std::string(value->as_string());
    return {};
}

}

std::string random_token() {
    std::array<unsigned char, 32> bytes{};
    if (RAND_bytes(bytes.data(), static_cast<int>(bytes.size())) != 1)
        return {};
    return base64url::encode(std::span<const std::uint8_t>(bytes.data(), bytes.size()));
}

std::expected<provider_metadata, std::string> parse_discovery(std::string_view text) {
    boost::system::error_code error;
    const auto parsed = json::parse(text, error);
    if (error || !parsed.is_object())
        return std::unexpected("The discovery document is not a JSON object.");
    const auto& object = parsed.as_object();

    provider_metadata metadata;
    metadata.issuer = read_document_string(object, "issuer");
    metadata.authorization_endpoint = read_document_string(object, "authorization_endpoint");
    metadata.token_endpoint = read_document_string(object, "token_endpoint");
    metadata.jwks_uri = read_document_string(object, "jwks_uri");

    if (metadata.issuer.empty())
        return std::unexpected("The discovery document names no issuer.");
    if (metadata.authorization_endpoint.empty())
        return std::unexpected("The discovery document names no authorization endpoint.");
    if (metadata.token_endpoint.empty())
        return std::unexpected("The discovery document names no token endpoint.");
    if (metadata.jwks_uri.empty())
        return std::unexpected("The discovery document names no key set.");
    return metadata;
}

authorization_request begin_authorization(const provider_metadata& metadata,
                                          std::string_view client_id,
                                          std::string_view redirect_uri,
                                          std::string_view scopes) {
    const auto pkce = make_pkce();
    authorization_request request;
    request.state = random_token();
    request.nonce = random_token();
    request.code_verifier = pkce.verifier;

    const auto parsed = boost::urls::parse_uri(metadata.authorization_endpoint);
    if (parsed.has_error())
        return request;
    boost::urls::url url(*parsed);
    auto params = url.params();
    params.append({"response_type", "code"});
    params.append({"client_id", client_id});
    params.append({"redirect_uri", redirect_uri});
    params.append({"scope", scopes});
    params.append({"state", request.state});
    params.append({"nonce", request.nonce});
    params.append({"code_challenge", pkce.challenge});
    params.append({"code_challenge_method", "S256"});
    request.url = std::string(url.buffer());
    return request;
}

std::string form_encode(std::string_view value) {
    static constexpr char hex[] = "0123456789ABCDEF";
    std::string encoded;
    encoded.reserve(value.size());
    for (const auto c : value) {
        const bool unreserved = (c >= 'A' && c <= 'Z') || (c >= 'a' && c <= 'z') ||
                                (c >= '0' && c <= '9') || c == '-' || c == '.' || c == '_' ||
                                c == '~';
        if (unreserved) {
            encoded.push_back(c);
            continue;
        }
        const auto byte = static_cast<unsigned char>(c);
        encoded.push_back('%');
        encoded.push_back(hex[byte >> 4]);
        encoded.push_back(hex[byte & 0x0F]);
    }
    return encoded;
}

std::string token_request_body(std::string_view code,
                               std::string_view redirect_uri,
                               std::string_view client_id,
                               std::string_view client_secret,
                               std::string_view code_verifier) {
    std::string body;
    body += "grant_type=authorization_code";
    body += "&code=" + form_encode(code);
    body += "&redirect_uri=" + form_encode(redirect_uri);
    body += "&client_id=" + form_encode(client_id);
    // A public client presents no secret, so the pair is absent rather than empty.
    if (!client_secret.empty())
        body += "&client_secret=" + form_encode(client_secret);
    body += "&code_verifier=" + form_encode(code_verifier);
    return body;
}

std::expected<std::string, std::string> id_token_of(std::string_view text) {
    boost::system::error_code error;
    const auto parsed = json::parse(text, error);
    if (error || !parsed.is_object())
        return std::unexpected("The token endpoint did not answer with a JSON object.");
    const auto& object = parsed.as_object();
    if (const auto id_token = read_document_string(object, "id_token"); !id_token.empty())
        return id_token;

    if (const auto described = read_document_string(object, "error_description");
        !described.empty())
        return std::unexpected(described);
    if (const auto code = read_document_string(object, "error"); !code.empty())
        return std::unexpected(code);
    return std::unexpected("The token endpoint answered without an ID token.");
}

}
