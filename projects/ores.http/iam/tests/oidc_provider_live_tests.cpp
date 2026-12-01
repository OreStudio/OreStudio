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
#include "ores.http.api/oidc/id_token.hpp"
#include "ores.http.api/oidc/jwks.hpp"
#include "ores.http.api/oidc/provider_metadata.hpp"
#include "ores.http.client/net/transport.hpp"
#include "ores.logging/logger.hpp"
#include "ores.platform/environment/environment.hpp"
#include "test_suite.hpp"
#include <catch2/catch_test_macros.hpp>
#include <cctype>
#include <optional>
#include <string>
#include <string_view>

using namespace ores::logging;

namespace {

/**
 * @brief An environment variable, or nothing when the run states none.
 */
std::optional<std::string> stated_by_the_run(const char* name) {
    auto value = ores::platform::environment::environment::get_value(name);
    if (value && !value->empty())
        return value;
    return std::nullopt;
}

/**
 * @brief One query parameter out of an address, or nothing.
 *
 * The provider answers the authorization request with no body at all: the code
 * and the state are in the =Location= it states.
 */
std::optional<std::string> query_parameter(const std::string& url, const std::string& name) {
    const auto from = url.find('?');
    if (from == std::string::npos)
        return std::nullopt;
    auto rest = url.substr(from + 1);
    const auto hash = rest.find('#');
    if (hash != std::string::npos)
        rest.erase(hash);
    const auto key = name + "=";
    std::size_t at = 0;
    while (at < rest.size()) {
        const auto end = rest.find('&', at);
        const auto pair = rest.substr(at, end == std::string::npos ? std::string::npos : end - at);
        if (pair.starts_with(key))
            return pair.substr(key.size());
        if (end == std::string::npos)
            break;
        at = end + 1;
    }
    return std::nullopt;
}

/**
 * @brief @p text with its =%XX= escapes read back, as the form's own decoder
 * would read them.
 *
 * The provider states the code in the address it redirects to, so the code
 * arrives escaped; posting it as it arrived would escape it a second time and
 * the provider would not recognise its own grant.
 */
std::string percent_decoded(const std::string& text) {
    static constexpr auto hex = "0123456789abcdef";
    std::string out;
    out.reserve(text.size());
    for (std::size_t i = 0; i < text.size(); ++i) {
        if (text[i] == '+') {
            out.push_back(' ');
        } else if (text[i] == '%' && i + 2 < text.size()) {
            const auto high = std::string_view(hex).find(
                static_cast<char>(std::tolower(static_cast<unsigned char>(text[i + 1]))));
            const auto low = std::string_view(hex).find(
                static_cast<char>(std::tolower(static_cast<unsigned char>(text[i + 2]))));
            if (high != std::string_view::npos && low != std::string_view::npos) {
                out.push_back(static_cast<char>(high * 16 + low));
                i += 2;
                continue;
            }
            out.push_back(text[i]);
        } else {
            out.push_back(text[i]);
        }
    }
    return out;
}

/// The address the provider sends the browser back to. Nothing serves it here:
/// the test reads the code out of the redirect and exchanges it itself.
constexpr std::string_view redirect_uri = "http://localhost:1/callback";

}

/**
 * The relying party's half against a provider that is really there: discovery,
 * PKCE, the authorization request, the code, the token exchange, the published
 * key set and the ID token's own checks. No Google account and no network are
 * needed — the provider is a process the run started, and
 * =build/scripts/test_oidc_provider.py= is the one this deployment uses.
 *
 * The case states the address to prove against and skips when nothing answers
 * it, because a working tree with no provider running is the normal state of a
 * checkout and a failure there would be noise rather than a signal. To run it:
 *
 * #+begin_example
 * python3 build/scripts/test_oidc_provider.py --port 20499 &
 * ORES_TEST_OIDC_ISSUER=http://127.0.0.1:20499 ores.http.iam.tests "[oidc]"
 * #+end_example
 */
TEST_CASE("the_relying_partys_half_runs_against_a_provider", "[oidc][live]") {
    auto lg(make_logger(test_suite));

    const auto configured = stated_by_the_run("ORES_TEST_OIDC_ISSUER");
    if (!configured)
        SKIP("This run states no provider: set ORES_TEST_OIDC_ISSUER to prove the flow");

    const auto issuer = *configured;
    const auto client_id =
        stated_by_the_run("ORES_TEST_OIDC_CLIENT_ID").value_or("ores-test-client");
    const auto secret = stated_by_the_run("ORES_TEST_OIDC_CLIENT_SECRET").value_or(std::string{});
    ORES_LOG_SEV(lg, info) << "Proving the relying party's half against " << issuer;

    ores::http::client::net::beast_transport transport;

    const auto discovery = transport.get(issuer + "/.well-known/openid-configuration");
    if (!discovery || discovery->status != 200)
        SKIP("No provider answers " + issuer + ": start build/scripts/test_oidc_provider.py");
    const auto metadata = ores::http::oidc::parse_discovery(discovery->body);
    REQUIRE(metadata.has_value());
    CHECK(metadata->issuer == issuer);
    REQUIRE(!metadata->token_endpoint.empty());
    REQUIRE(!metadata->jwks_uri.empty());

    auto request = ores::http::oidc::begin_authorization(
        *metadata, client_id, std::string(redirect_uri), "openid email profile");
    REQUIRE(!request.url.empty());
    CHECK(request.url.starts_with(metadata->authorization_endpoint));
    CHECK(request.state.size() >= 20);
    CHECK(request.nonce.size() >= 20);
    CHECK(request.code_verifier.size() >= 43);

    // The provider approves at once, so the authorization request answers with
    // the address it would send a browser to.
    const auto approved = transport.get(request.url);
    REQUIRE(approved.has_value());
    REQUIRE(approved->status == 302);
    const auto location = approved->headers.find("location");
    REQUIRE(location != approved->headers.end());
    CHECK(location->second.starts_with(std::string(redirect_uri)));
    const auto stated = query_parameter(location->second, "code");
    REQUIRE(stated.has_value());
    const auto code = percent_decoded(*stated);
    CHECK(query_parameter(location->second, "state").value_or("") == request.state);

    const auto exchanged = transport.post(
        metadata->token_endpoint,
        "application/x-www-form-urlencoded",
        ores::http::oidc::token_request_body(
            code, std::string(redirect_uri), client_id, secret, request.code_verifier));
    REQUIRE(exchanged.has_value());
    REQUIRE(exchanged->status == 200);
    const auto id_token = ores::http::oidc::id_token_of(exchanged->body);
    REQUIRE(id_token.has_value());

    const auto kid = ores::http::oidc::kid_of_token(*id_token);
    REQUIRE(kid.has_value());
    const auto published = transport.get(metadata->jwks_uri);
    REQUIRE(published.has_value());
    REQUIRE(published->status == 200);
    const auto key = ores::http::oidc::pem_for_kid(published->body, *kid);
    REQUIRE(key.has_value());

    const auto claims =
        ores::http::oidc::validate(*id_token, *key, metadata->issuer, client_id, request.nonce);
    REQUIRE(claims.has_value());
    ORES_LOG_SEV(lg, info) << "The token names " << claims->subject << " at " << claims->email;
    CHECK(!claims->subject.empty());
    CHECK(!claims->email.empty());

    /*
     * A token from another client is a token for another door: the same
     * signature and the same issuer, and the audience check alone refuses it.
     */
    const auto borrowed = ores::http::oidc::validate(
        *id_token, *key, metadata->issuer, "another-client", request.nonce);
    CHECK_FALSE(borrowed.has_value());
}
