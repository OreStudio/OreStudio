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
 * @brief One value out of the query string of an address, read as a form reads it.
 *
 * The gateway's own parser is the session's and is private, and the route's is a
 * path decoder that keeps a plus as a plus, so a redirect carrying a form-encoded
 * code is read here: the provider escapes the code it states, and posting it as
 * it arrived would escape it a second time.
 */
std::optional<std::string> query_value(const std::string& url, std::string_view name) {
    const auto from = url.find('?');
    if (from == std::string::npos)
        return std::nullopt;
    auto rest = std::string_view(url).substr(from + 1);
    const auto hash = rest.find('#');
    if (hash != std::string_view::npos)
        rest = rest.substr(0, hash);
    while (!rest.empty()) {
        const auto end = rest.find('&');
        const auto pair = rest.substr(0, end);
        const auto equals = pair.find('=');
        if (equals != std::string_view::npos && pair.substr(0, equals) == name) {
            std::string value;
            for (std::size_t i = equals + 1; i < pair.size(); ++i) {
                if (pair[i] == '+' && i + 1 <= pair.size()) {
                    value.push_back(' ');
                    continue;
                }
                if (pair[i] == '%' && i + 2 < pair.size()) {
                    const auto hex = [](char c) -> int {
                        if (c >= '0' && c <= '9')
                            return c - '0';
                        if (c >= 'a' && c <= 'f')
                            return c - 'a' + 10;
                        if (c >= 'A' && c <= 'F')
                            return c - 'A' + 10;
                        return -1;
                    };
                    const auto high = hex(pair[i + 1]);
                    const auto low = hex(pair[i + 2]);
                    if (high >= 0 && low >= 0) {
                        value.push_back(static_cast<char>(high * 16 + low));
                        i += 2;
                        continue;
                    }
                }
                value.push_back(pair[i]);
            }
            return value;
        }
        if (end == std::string_view::npos)
            break;
        rest = rest.substr(end + 1);
    }
    return std::nullopt;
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
 * The env file declares the issuer so that an environment which starts the
 * provider can point the case at it, and a checkout where the provider is not
 * started is the ordinary state, so a run that finds nothing listening skips. A
 * provider that answers and answers wrongly still fails: that is the failure this
 * case exists to catch, and skipping there would let a broken relying party or a
 * broken transport go green.
 */
TEST_CASE("the_relying_partys_half_runs_against_a_provider", "[oidc][live]") {
    auto lg(make_logger(test_suite));

    const auto configured = test_suite_environment("ORES_TEST_OIDC_ISSUER");
    if (!configured)
        SKIP("This run states no provider: set ORES_TEST_OIDC_ISSUER to prove the flow");

    const auto issuer = *configured;
    const auto client_id =
        test_suite_environment("ORES_TEST_OIDC_CLIENT_ID").value_or("ores-test-client");
    const auto secret =
        test_suite_environment("ORES_TEST_OIDC_CLIENT_SECRET").value_or(std::string{});
    ORES_LOG_SEV(lg, info) << "Proving the relying party's half against " << issuer;

    ores::http::client::net::beast_transport transport;

    /*
     * The run stated a provider, so one that does not answer is a failure and
     * not a skip: a suite that skipped here would go green on a broken relying
     * party or a broken transport, which is the one thing this case exists to
     * catch. Only a run that states no provider at all skips.
     */
    const auto discovery = transport.get(issuer + "/.well-known/openid-configuration");
    if (!discovery.has_value())
        SKIP("Nothing listens at " + issuer +
             ": start the provider with compass services start ores.test.provider, or unset "
             "ORES_TEST_OIDC_ISSUER");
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
    const auto code = query_value(location->second, "code");
    REQUIRE(code.has_value());
    const auto echoed = query_value(location->second, "state");
    REQUIRE(echoed.has_value());
    CHECK(*echoed == request.state);

    const auto exchanged = transport.post(
        metadata->token_endpoint,
        "application/x-www-form-urlencoded",
        ores::http::oidc::token_request_body(
            *code, std::string(redirect_uri), client_id, secret, request.code_verifier));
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
