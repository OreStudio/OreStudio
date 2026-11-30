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
#include "ores.http/routes/iam/external_sign_in_routes.hpp"
#include "ores.http.api/net/record_routes.hpp"
#include "ores.http.api/oidc/id_token.hpp"
#include "ores.http.api/oidc/jwks.hpp"
#include "ores.http.nats/forwarding.hpp"
#include "ores.http/routes/iam/browser_session.hpp"
#include "ores.iam.api/messaging/external_link_protocol.hpp"
#include "ores.iam.api/messaging/identity_provider_door_protocol.hpp"
#include "ores.iam.api/messaging/login_protocol.hpp"
#include "ores.utility/codec/json_codec.hpp"
#include <boost/json.hpp>
#include <algorithm>
#include <cctype>
#include <expected>
#include <sstream>
#include <string>
#include <utility>
#include <vector>

namespace ores::http::routes::iam {

using ores::http::domain::http_request;
using ores::http::domain::http_response;
using ores::http::domain::http_status;
using ores::http::domain::session_cookie;
using ores::http::domain::session_record;
namespace messaging = ores::iam::messaging;
namespace rr = ores::http::net::record_routes;

namespace {

std::string escaped(std::string_view text) {
    static constexpr char hex[] = "0123456789abcdef";
    std::string out;
    out.reserve(text.size());
    for (const auto c : text) {
        const auto byte = static_cast<unsigned char>(c);
        if (c == '"' || c == '\\') {
            out.push_back('\\');
            out.push_back(c);
        } else if (byte < 0x20) {
            out += "\\u00";
            out.push_back(hex[byte >> 4]);
            out.push_back(hex[byte & 0x0F]);
        } else {
            out.push_back(c);
        }
    }
    return out;
}

/// The answer as the screen reads it: a name and the code its route carries.
std::string door_json(const std::vector<ores::iam::domain::identity_provider>& providers) {
    std::string body = "{\"providers\":[";
    bool first = true;
    for (const auto& provider : providers) {
        if (!provider.is_enabled)
            continue;
        if (!first)
            body += ",";
        first = false;
        body += "{\"code\":\"" + escaped(provider.code) + "\",\"display_name\":\"" +
                escaped(provider.display_name) + "\"}";
    }
    body += "]}";
    return body;
}

/// The provider asked the browser to come back to this address and no other.
std::string callback_path(std::string_view code) {
    return "/api/auth/" + std::string(code) + "/callback";
}

/**
 * @brief How this deployment names the cookie that ties a state to one browser.
 *
 * The state travels in the address so the provider can echo it, and in a cookie
 * this gateway issues so the browser that comes back is the browser that left.
 * One without the other is refused: a state alone is a value a stranger can
 * present, and a sign-in is not a thing a stranger hands another person.
 */
ores::http::domain::cookie_settings
flow_settings(const ores::http::domain::cookie_settings& session) {
    auto settings = session;
    settings.name = session.name + "-flow";
    return settings;
}

/**
 * @brief The host and port the browser used, as the browser sees them.
 *
 * A deployment ends TLS at a proxy, so the authority the browser typed is what
 * the proxy says it was: the forwarded header when the proxy sets one, and the
 * request's own when it does not, which is what a direct connection to the
 * gateway looks like.
 */
std::string authority_of(const http_request& req) {
    auto authority = req.get_header("x-forwarded-host");
    if (authority.empty())
        authority = req.get_header("host");
    return authority;
}

/// The authority without its port, which is what names a tenant.
std::string host_of(const http_request& req) {
    auto host = authority_of(req);
    // An IPv6 literal carries colons of its own inside its brackets, and only
    // the ones after the closing bracket are the port's.
    const auto port_from = host.starts_with('[') ? host.find("]:") : host.find(':');
    if (port_from == std::string::npos)
        return host;
    host.erase(host.starts_with('[') ? port_from + 1 : port_from);
    return host;
}

/// The scheme and authority a redirect comes back to.
std::string base_url(const http_request& req) {
    auto scheme = req.get_header("x-forwarded-proto");
    if (scheme.empty())
        scheme = "http";
    return scheme + "://" + authority_of(req);
}

/// @p text in lower case, because a domain's case is not its meaning.
std::string lowercased(std::string text) {
    std::ranges::transform(
        text, text.begin(), [](unsigned char c) { return static_cast<char>(std::tolower(c)); });
    return text;
}

/**
 * @brief Why the address a provider stated is not one this tenant accepts, or
 * nothing when it is.
 *
 * The domains a tenant accepts are its own data, and the address is what the
 * provider verified. An empty list accepts any domain, which is what a
 * deployment that trusts its provider states; a list refuses every address
 * outside it, so a workspace that lets its administrator mint addresses cannot
 * carry one into ORE.
 */
std::optional<std::string> domain_refusal(const std::string& accepted, const std::string& address) {
    if (accepted.empty())
        return std::nullopt;
    const auto at = address.rfind('@');
    if (at == std::string::npos || at + 1 == address.size())
        return "The provider stated an address with no domain.";
    const auto stated = lowercased(address.substr(at + 1));

    std::stringstream accepted_list(accepted);
    std::string entry;
    while (std::getline(accepted_list, entry, ',')) {
        if (stated == lowercased(entry))
            return std::nullopt;
    }
    return "The address this provider stated is not at a domain this deployment accepts.";
}

/// The caller's links as the screen reads them.
std::string links_json(const std::vector<messaging::external_link>& links) {
    std::string body = "{\"links\":[";
    bool first = true;
    for (const auto& link : links) {
        if (!first)
            body += ",";
        first = false;
        body += "{\"id\":\"" + escaped(link.id) + "\",\"provider_code\":\"" +
                escaped(link.provider_code) + "\",\"issuer\":\"" + escaped(link.issuer) +
                "\",\"email\":\"" + escaped(link.email) + "\",\"linked_at\":\"" +
                escaped(link.linked_at) + "\",\"last_used_at\":\"" + escaped(link.last_used_at) +
                "\"}";
    }
    body += "]}";
    return body;
}

/// The providers this address offers, read from IAM, or the refusal to return.
std::expected<std::vector<ores::iam::domain::identity_provider>, http_response> providers_for(
    const http_request& req, ores::nats::service::nats_client& session, const std::string& host) {
    messaging::identity_providers_by_host_request request;
    request.hostname = host;
    const auto answer = ores::http::forwarding::forward(req, session, request);
    if (!answer.success) {
        const auto code =
            answer.error_code.empty() ? std::string("providers-unavailable") : answer.error_code;
        const auto words =
            answer.message.empty() ? "This deployment cannot say how to sign in." : answer.message;
        return std::unexpected(rr::refused(http_status::not_found, code, words));
    }
    return answer.providers;
}

}

external_sign_in_routes::external_sign_in_routes(
    ores::nats::service::nats_client& session,
    std::shared_ptr<http::domain::session_store> sessions,
    verifier_finder find_verifier,
    http::domain::cookie_settings cookie,
    ores::http::client::net::transport& transport,
    secret_resolver resolve_secret)
    : session_(session)
    , sessions_(std::move(sessions))
    , find_verifier_(std::move(find_verifier))
    , cookie_(std::move(cookie))
    , transport_(transport)
    , resolve_secret_(std::move(resolve_secret)) {}

void external_sign_in_routes::register_routes(
    std::shared_ptr<http::net::router> router,
    std::shared_ptr<http::openapi::endpoint_registry> registry) {
    const auto providers_route =
        router->get("/api/auth/providers")
            .catalogue("auth_get_providers", "auth", "identity_provider", false)
            .summary("The providers this address offers for signing in")
            .tags({"auth"})
            .auth_optional()
            .handler([this](const http_request& req) -> boost::asio::awaitable<http_response> {
                co_return providers(req);
            })
            .build();
    router->add_route(providers_route);
    registry->register_route(providers_route);

    const auto start_route =
        router->get("/api/auth/{code}/start")
            .catalogue("auth_get_provider_start", "auth", "identity_provider", false)
            .summary("Send the browser to a provider to sign in")
            .tags({"auth"})
            .auth_optional()
            .handler([this](const http_request& req) -> boost::asio::awaitable<http_response> {
                co_return start(req);
            })
            .build();
    router->add_route(start_route);
    registry->register_route(start_route);

    const auto callback_route =
        router->get("/api/auth/{code}/callback")
            .catalogue("auth_get_provider_callback", "auth", "identity_provider", false)
            .summary("Take the provider's answer and open a session")
            .tags({"auth"})
            .auth_optional()
            .handler([this](const http_request& req) -> boost::asio::awaitable<http_response> {
                co_return callback(req);
            })
            .build();
    router->add_route(callback_route);
    registry->register_route(callback_route);

    const auto link_route =
        router->post("/api/auth/{code}/link")
            .catalogue("auth_post_provider_link", "auth", "external_link", true)
            .summary("Attach a provider account to the signed-in account")
            .tags({"auth"})
            .auth_required()
            .rate_limit("credential")
            .json_body()
            .handler([this](const http_request& req) -> boost::asio::awaitable<http_response> {
                co_return link_start(req);
            })
            .build();
    router->add_route(link_route);
    registry->register_route(link_route);

    const auto links_route =
        router->get("/api/auth/links")
            .catalogue("auth_get_links", "auth", "external_link", false)
            .summary("The provider accounts this account signs in with")
            .tags({"auth"})
            .auth_required()
            .handler([this](const http_request& req) -> boost::asio::awaitable<http_response> {
                co_return links(req);
            })
            .build();
    router->add_route(links_route);
    registry->register_route(links_route);

    const auto unlink_route =
        router->delete_("/api/auth/links/{id}")
            .catalogue("auth_delete_links_id", "auth", "external_link", true)
            .summary("Remove a provider account from this account")
            .tags({"auth"})
            .auth_required()
            .no_body()
            .handler([this](const http_request& req) -> boost::asio::awaitable<http_response> {
                co_return unlink(req);
            })
            .build();
    router->add_route(unlink_route);
    registry->register_route(unlink_route);
}

http_response external_sign_in_routes::providers(const http_request& req) {
    auto answer = providers_for(req, session_, host_of(req));
    if (!answer)
        return answer.error();
    return http_response::json(door_json(*answer));
}

http_response external_sign_in_routes::start(const http_request& req) {
    return begin_at_provider(req, req.get_path_param("code"), pending_intent::sign_in, {});
}

http_response external_sign_in_routes::begin_at_provider(const http_request& req,
                                                         const std::string& code,
                                                         pending_intent intent,
                                                         std::string account_id) {
    if (code.empty())
        return rr::refused(http_status::bad_request, "invalid-provider", "Name a provider.");

    auto offered = providers_for(req, session_, host_of(req));
    if (!offered)
        return offered.error();

    const auto found = std::find_if(offered->begin(), offered->end(), [&](const auto& provider) {
        return provider.code == code && provider.is_enabled;
    });
    if (found == offered->end())
        return rr::refused(http_status::not_found,
                           "provider-not-offered",
                           "This deployment does not offer that way of signing in.");

    const auto metadata = metadata_of(found->issuer);
    if (!metadata)
        return rr::refused(http_status::bad_gateway,
                           "provider-unreachable",
                           "The provider could not be reached to begin a sign-in.");

    const auto redirect_uri = base_url(req) + callback_path(code);
    auto request =
        oidc::begin_authorization(*metadata, found->client_id, redirect_uri, found->scopes);
    if (request.url.empty())
        return rr::refused(http_status::bad_gateway,
                           "provider-unreachable",
                           "The provider's address could not be read.");

    pending_.put(request.state,
                 pending_sign_in{.intent = intent,
                                 .provider_code = code,
                                 .account_id = std::move(account_id),
                                 .nonce = std::move(request.nonce),
                                 .code_verifier = std::move(request.code_verifier),
                                 .redirect_uri = redirect_uri});

    http_response response;
    response.status = http_status::found;
    response.set_header("Location", request.url);
    response.set_header("Set-Cookie", session_cookie::issue(flow_settings(cookie_), request.state));
    return response;
}

http_response external_sign_in_routes::link_start(const http_request& req) {
    if (!req.authenticated_user)
        return rr::refused(http_status::unauthorized,
                           "not-signed-in",
                           "Sign in before you attach a provider account.");

    /*
     * The password is proven before the browser leaves for the provider. A
     * session on its own must not be enough to attach a provider account to
     * the person it belongs to: the person who widens an account types the one
     * thing a stolen cookie does not carry.
     */
    std::string password;
    try {
        const auto parsed = boost::json::parse(req.body);
        if (parsed.is_object())
            if (const auto* value = parsed.as_object().if_contains("password");
                value != nullptr && value->is_string())
                password = std::string(value->as_string());
    } catch (const std::exception&) {
        return rr::refused(http_status::bad_request,
                           "invalid-request",
                           "A password is required to attach a provider account.");
    }
    if (password.empty())
        return rr::refused(http_status::bad_request,
                           "invalid-request",
                           "A password is required to attach a provider account.");

    messaging::verify_my_password_request verify;
    verify.password = password;
    const auto proven = ores::http::forwarding::forward(req, session_, verify);
    if (!proven.success)
        return rr::refused(http_status::forbidden,
                           proven.error_code.empty() ? "password-refused" : proven.error_code,
                           proven.message.empty() ?
                               "That password is not the one this account signs in with." :
                               proven.message);

    return begin_at_provider(
        req, req.get_path_param("code"), pending_intent::link, req.authenticated_user->subject);
}

http_response external_sign_in_routes::links(const http_request& req) {
    if (!req.authenticated_user)
        return rr::refused(
            http_status::unauthorized, "not-signed-in", "Sign in to read your links.");

    messaging::list_external_links_request request;
    const auto answer = ores::http::forwarding::forward(req, session_, request);
    if (!answer.success)
        return rr::refused(http_status::bad_gateway,
                           "links-unavailable",
                           answer.message.empty() ? "The links could not be read." :
                                                    answer.message);
    return http_response::json(links_json(answer.links));
}

http_response external_sign_in_routes::unlink(const http_request& req) {
    if (!req.authenticated_user)
        return rr::refused(
            http_status::unauthorized, "not-signed-in", "Sign in to remove one of your links.");
    const auto id = req.get_path_param("id");
    if (id.empty())
        return rr::refused(http_status::bad_request, "invalid-request", "Name the link to remove.");

    messaging::unlink_external_account_request request;
    request.link_id = id;
    const auto answer = ores::http::forwarding::forward(req, session_, request);
    if (!answer.success) {
        const auto code =
            answer.error_code.empty() ? std::string("unlink-refused") : answer.error_code;
        const auto status = code == "not_found" ? http_status::not_found : http_status::conflict;
        return rr::refused(status,
                           code,
                           answer.message.empty() ? "The link could not be removed." :
                                                    answer.message);
    }
    return http_response::json(R"({"removed":true})");
}

http_response external_sign_in_routes::callback(const http_request& req) {
    const auto provider_code = req.get_path_param("code");
    const auto state = req.get_query_param("state");
    const auto authorization_code = req.get_query_param("code");
    if (const auto refusal = req.get_query_param("error_description"); !refusal.empty())
        return rr::refused(http_status::unauthorized, "provider-refused", refusal);

    const auto bound = session_cookie::read(req.get_header("cookie"), flow_settings(cookie_));
    if (!bound || *bound != state)
        return rr::refused(http_status::bad_request,
                           "invalid-state",
                           "That sign-in has lapsed or belongs to another browser. Begin again.");

    auto flow = pending_.take(state);
    if (!flow || flow->provider_code != provider_code)
        return rr::refused(http_status::bad_request,
                           "invalid-state",
                           "That sign-in has lapsed or belongs to another browser. Begin again.");
    if (authorization_code.empty())
        return rr::refused(
            http_status::bad_request, "invalid-request", "The provider returned no code.");

    auto offered = providers_for(req, session_, host_of(req));
    if (!offered)
        return offered.error();
    const auto found = std::find_if(offered->begin(), offered->end(), [&](const auto& provider) {
        return provider.code == provider_code && provider.is_enabled;
    });
    if (found == offered->end())
        return rr::refused(http_status::not_found,
                           "provider-not-offered",
                           "This deployment does not offer that way of signing in.");

    const auto metadata = metadata_of(found->issuer);
    if (!metadata)
        return rr::refused(http_status::bad_gateway,
                           "provider-unreachable",
                           "The provider could not be reached to finish a sign-in.");

    /*
     * The client's secret is the one value a sign-in must hold and must not
     * read back: the provider row names it in the vault and this process asks
     * for it as the consumer its deployment registered. A provider that issues
     * public clients names none, and presents none.
     */
    std::string secret;
    if (!found->client_secret_ref.empty()) {
        try {
            const auto resolved =
                resolve_secret_ ? resolve_secret_(found->client_secret_ref) : std::nullopt;
            if (!resolved)
                return rr::refused(http_status::bad_gateway,
                                   "secret-unavailable",
                                   "This deployment cannot read the provider's client secret.");
            secret = *resolved;
        } catch (const std::exception& e) {
            // The vault's refusal is logged without the value, which is the
            // whole point of keeping it out of this process until now.
            ORES_LOG_SEV(lg(), ores::logging::error)
                << "The vault refused " << found->client_secret_ref << ": " << e.what();
            return rr::refused(http_status::bad_gateway,
                               "secret-unavailable",
                               "The provider's client secret could not be read.");
        }
    }
    const auto exchanged = transport_.post(
        metadata->token_endpoint,
        "application/x-www-form-urlencoded",
        oidc::token_request_body(
            authorization_code, flow->redirect_uri, found->client_id, secret, flow->code_verifier));
    if (!exchanged || exchanged->status != 200)
        return rr::refused(http_status::unauthorized,
                           "token-refused",
                           "The provider would not exchange the code for a token.");

    const auto id_token = oidc::id_token_of(exchanged->body);
    if (!id_token)
        return rr::refused(http_status::unauthorized, "token-refused", id_token.error());

    const auto kid = oidc::kid_of_token(*id_token);
    if (!kid)
        return rr::refused(http_status::unauthorized, "token-refused", kid.error());
    const auto key = key_of(metadata->jwks_uri, *kid);
    if (!key)
        return rr::refused(http_status::bad_gateway,
                           "provider-unreachable",
                           "The provider's key could not be read.");

    auto claims = oidc::validate(*id_token, *key, found->issuer, found->client_id, flow->nonce);
    if (!claims) {
        /*
         * A provider may rotate the key behind a kid it keeps, so the set is
         * read again once before the token is refused. A key that is merely
         * unknown reads the same way, and costs one fetch either way.
         */
        ORES_LOG_SEV(lg(), ores::logging::info)
            << "The provider's token did not verify against the key held; reading its key set "
               "again once";
        const auto refreshed = key_of(metadata->jwks_uri, *kid, true);
        if (refreshed)
            claims =
                oidc::validate(*id_token, *refreshed, found->issuer, found->client_id, flow->nonce);
    }
    if (!claims)
        return rr::refused(http_status::unauthorized, "token-refused", claims.error());
    if (!claims->email_verified)
        return rr::refused(http_status::forbidden,
                           "address-unverified",
                           "The provider has not verified the address this account signs in with.");
    if (const auto refusal = domain_refusal(found->allowed_email_domains, claims->email);
        refusal.has_value())
        return rr::refused(http_status::forbidden, "address-not-allowed", *refusal);

    /*
     * A link is not a sign-in: the person is already signed in, proved their
     * password before leaving, and the provider's answer attaches an account to
     * theirs. The browser must still be that person, so the account the flow
     * was begun for is checked against the session that came back.
     */
    if (flow->intent == pending_intent::link) {
        if (!req.authenticated_user || req.authenticated_user->subject != flow->account_id)
            return rr::refused(
                http_status::forbidden,
                "another-account",
                "That sign-in belongs to another account. Begin again from your own.");

        messaging::link_external_account_request link;
        link.issuer = found->issuer;
        link.subject = claims->subject;
        link.email = claims->email;
        link.email_verified = claims->email_verified;
        const auto answer = ores::http::forwarding::forward(req, session_, link);
        if (!answer.success)
            return rr::refused(http_status::conflict,
                               answer.error_code.empty() ? "link-refused" : answer.error_code,
                               answer.message.empty() ? "The link could not be made." :
                                                        answer.message);

        http_response linked;
        linked.status = http_status::found;
        linked.set_header("Location", "/");
        return linked;
    }

    /*
     * The principal states the address and no person: the provider proof is
     * what names the account, and the address is what routes the request to
     * the tenant whose links it reads.
     */
    messaging::login_request login;
    login.principal = "@" + host_of(req);
    login.provider_issuer = found->issuer;
    login.provider_subject = claims->subject;
    const auto answer = ores::http::forwarding::forward(req, session_, login);
    if (!answer.success || answer.token.empty())
        return rr::refused(http_status::unauthorized,
                           answer.error_code.empty() ? "sign-in-refused" : answer.error_code,
                           answer.message.empty() ? "The sign-in was refused." : answer.message);

    const auto verifier = find_verifier_ ? find_verifier_() : nullptr;
    if (!verifier || !verifier->is_configured())
        return http_response::internal_error("The token could not be read");
    const auto verified = verifier->validate(answer.token);
    if (!verified)
        return http_response::internal_error("The token could not be read");

    session_record record;
    record.token = answer.token;
    record.claims = *verified;
    record.view = ores::utility::codec::json::write(session_of(answer));
    auto response = http_response{};
    response.status = http_status::found;
    response.set_header("Location", "/");
    response.set_header("Set-Cookie",
                        session_cookie::issue(cookie_, sessions_->open(std::move(record))));
    return response;
}

std::optional<oidc::provider_metadata>
external_sign_in_routes::metadata_of(const std::string& issuer) {
    {
        std::lock_guard lock(cache_mutex_);
        if (const auto it = metadata_.find(issuer); it != metadata_.end())
            return it->second;
    }
    const auto address = issuer + "/.well-known/openid-configuration";
    const auto document = transport_.get(address);
    if (!document) {
        ORES_LOG_SEV(lg(), ores::logging::warn)
            << "The provider's discovery could not be read from " << address << ": "
            << document.error().message;
        return std::nullopt;
    }
    if (document->status != 200) {
        ORES_LOG_SEV(lg(), ores::logging::warn)
            << "The provider's discovery answered " << document->status << " at " << address;
        return std::nullopt;
    }
    const auto parsed = oidc::parse_discovery(document->body);
    if (!parsed) {
        ORES_LOG_SEV(lg(), ores::logging::warn)
            << "The provider's discovery could not be read: " << parsed.error();
        return std::nullopt;
    }
    std::lock_guard lock(cache_mutex_);
    metadata_[issuer] = *parsed;
    return *parsed;
}

std::optional<std::string>
external_sign_in_routes::key_of(const std::string& jwks_uri, const std::string& kid, bool refresh) {
    const auto cache_key = jwks_uri + "#" + kid;
    if (!refresh) {
        std::lock_guard lock(cache_mutex_);
        if (const auto it = keys_.find(cache_key); it != keys_.end())
            return it->second;
    }
    const auto published = transport_.get(jwks_uri);
    if (!published || published->status != 200)
        return std::nullopt;
    const auto pem = oidc::pem_for_kid(published->body, kid);
    if (!pem)
        return std::nullopt;
    std::lock_guard lock(cache_mutex_);
    keys_[cache_key] = *pem;
    return *pem;
}

}
