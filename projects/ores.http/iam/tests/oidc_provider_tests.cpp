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
#include "ores.testing/mock_oidc_provider.hpp"
#include "test_suite.hpp"
#include <algorithm>
#include <catch2/catch_test_macros.hpp>
#include <string>
#include <string_view>

using namespace ores::logging;

namespace {

/// The address the provider sends the browser back to. Nothing serves it: the
/// test reads the code out of the redirect and exchanges it itself.
constexpr std::string_view redirect_uri = "http://localhost:1/callback";

/// The secret this run states, so the token exchange proves the client resolved it.
constexpr std::string_view client_secret = "the-secret-this-suite-states";

}

/**
 * The relying party's half, against a provider the case runs itself: discovery,
 * PKCE, the authorization request, the code, the token exchange, the published
 * key set and the ID token's own checks.
 *
 * The provider is a mock the case holds, on a loopback port it chooses, taken
 * down when the case ends. Nothing here states an issuer, reads an environment
 * variable or needs the network, so the case cannot skip and a broken relying
 * party cannot hide behind a checkout that has no provider running.
 */
TEST_CASE("the_relying_partys_half_runs_against_a_provider", "[oidc]") {
    auto lg(make_logger(test_suite));

    ores::testing::mock_oidc_provider_options options;
    options.client_secret = std::string(client_secret);
    ores::testing::mock_oidc_provider provider(options);

    const auto issuer = provider.issuer();
    const auto client_id = provider.client_id();
    ORES_LOG_SEV(lg, info) << "Proving the relying party's half against " << issuer;

    ores::http::client::net::beast_transport transport;

    const auto discovery = transport.get(issuer + "/.well-known/openid-configuration");
    REQUIRE(discovery.has_value());
    REQUIRE(discovery->status == 200);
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
    const auto& redirected = location->second;
    const auto query_from = redirected.find('?');
    REQUIRE(query_from != std::string::npos);
    const auto query = std::string_view(redirected).substr(query_from + 1);
    const auto code = ores::testing::form_value(query, "code");
    REQUIRE(code.has_value());
    const auto echoed = ores::testing::form_value(query, "state");
    REQUIRE(echoed.has_value());
    CHECK(*echoed == request.state);

    // The exchange succeeds only because the verifier this request kept hashes
    // to the challenge the authorization request stated, so a pass proves the
    // challenge travelled and that it is the right one.
    const auto sent = provider.endpoint().requests();
    const auto authorize = std::find_if(
        sent.begin(), sent.end(), [](const auto& seen) { return seen.path() == "/authorize"; });
    REQUIRE(authorize != sent.end());
    CHECK(authorize->query("code_challenge_method").value_or(std::string{}) == "S256");
    CHECK(!authorize->query("code_challenge").value_or(std::string{}).empty());

    const auto exchanged =
        transport.post(metadata->token_endpoint,
                       "application/x-www-form-urlencoded",
                       ores::http::oidc::token_request_body(*code,
                                                            std::string(redirect_uri),
                                                            client_id,
                                                            std::string(client_secret),
                                                            request.code_verifier));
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
    CHECK(claims->subject == provider.subject());
    CHECK(!claims->email.empty());

    /*
     * A token from another client is a token for another door: the same
     * signature and the same issuer, and the audience check alone refuses it.
     */
    const auto borrowed = ores::http::oidc::validate(
        *id_token, *key, metadata->issuer, "another-client", request.nonce);
    CHECK_FALSE(borrowed.has_value());
}
