/* -*- mode: c++; tab-width: 4; indent-tabs-mode: nil; c-basic-offset: 4 -*-
 *
 * Copyright (C) 2025 Marco Craveiro <marco.craveiro@gmail.com>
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
#include "ores.http.server/app/application.hpp"
#include "ores.database/domain/context.hpp"
#include "ores.database/service/context_factory.hpp"
#include "ores.database/service/tenant_context.hpp"
#include "ores.eventing.api/service/event_bus.hpp"
#include "ores.eventing.core/service/postgres_event_source.hpp"
#include "ores.http.api/mcp/catalogue_tools.hpp"
#include "ores.http.api/mcp/endpoint.hpp"
#include "ores.http.api/net/http_server.hpp"
#include "ores.http.api/oauth/metadata.hpp"
#include "ores.http.client/net/transport.hpp"
#include "ores.http.core/routes/assistant_routes.hpp"
#include "ores.http.core/routes/change_reason_routes.hpp"
#include "ores.http.core/routes/change_routes.hpp"
#include "ores.http.core/routes/history_routes.hpp"
#include "ores.http.core/routes/site_routes.hpp"
#include "ores.http.core/routes/storage_routes.hpp"
#include "ores.http.core/routes/variability_routes.hpp"
#include "ores.http.core/routes/web_bundle_routes.hpp"
#include "ores.http.core/stream/change_feed.hpp"
#include "ores.http.core/stream/change_ticker.hpp"
#include "ores.http.server/app/agent_writes.hpp"
#include "ores.http.server/messaging/registrar.hpp"
#include "ores.http/routes/analytics/analytics_routes.hpp"
#include "ores.http/routes/assets/assets_routes.hpp"
#include "ores.http/routes/compute/compute_routes.hpp"
#include "ores.http/routes/dq/dq_routes.hpp"
#include "ores.http/routes/iam/agent_key_exchange.hpp"
#include "ores.http/routes/iam/auth_session_routes.hpp"
#include "ores.http/routes/iam/bootstrap_screen_routes.hpp"
#include "ores.http/routes/iam/browser_session_routes.hpp"
#include "ores.http/routes/iam/external_sign_in_routes.hpp"
#include "ores.http/routes/iam/iam_routes.hpp"
#include "ores.http/routes/iam/oauth_authorization_routes.hpp"
#include "ores.http/routes/iam/oauth_client_registry.hpp"
#include "ores.http/routes/iam/oauth_token_routes.hpp"
#include "ores.http/routes/iam/session_renewal.hpp"
#include "ores.http/routes/marketdata/marketdata_routes.hpp"
#include "ores.http/routes/marketdata/series_identity_shape_entry_web_routes.hpp"
#include "ores.http/routes/marketdata/series_identity_shape_web_routes.hpp"
#include "ores.http/routes/refdata/refdata_routes.hpp"
#include "ores.http/routes/reporting/reporting_routes.hpp"
#include "ores.http/routes/scheduler/scheduler_routes.hpp"
#include "ores.http/routes/synthetic/synthetic_routes.hpp"
#include "ores.http/routes/trading/trading_routes.hpp"
#include "ores.http/routes/vault/vault_routes.hpp"
#include "ores.http/routes/workflow/workflow_routes.hpp"
#include "ores.iam.api/service/auth_session_service.hpp"
#include "ores.iam.client/client/service_token_provider.hpp"
#include "ores.iam.core/repository/agent_call_log.hpp"
#include "ores.iam.core/repository/assistant_conversation_store.hpp"
#include "ores.iam.core/repository/session_repository.hpp"
#include "ores.iam.core/service/authorization_service.hpp"
#include "ores.nats/service/client.hpp"
#include "ores.platform/environment/environment.hpp"
#include "ores.service/service/domain_service_runner.hpp"
#include "ores.service/service/heartbeat_publisher.hpp"
#include "ores.utility/version/version.hpp"
#include "ores.variability.api/eventing/system_setting_event.hpp"
#include "ores.variability.core/service/system_settings_service.hpp"
#include "ores.vault.client/client/credential_bootstrap.hpp"
#include "ores.vault.client/client/service_password.hpp"
#include <boost/asio/co_spawn.hpp>
#include <boost/asio/detached.hpp>
#include <boost/uuid/string_generator.hpp>
#include <chrono>
#include <filesystem>
#include <optional>
#include <string>
#include <string_view>
#include <utility>

namespace ores::http::server::app {

using namespace ores::logging;
namespace asio = boost::asio;

namespace {
constexpr std::string_view service_name = "ores.http.server";
constexpr std::string_view service_version = ORES_VERSION;
}

boost::asio::awaitable<void> application::run(asio::io_context& io_ctx,
                                              const config::options& cfg) {

    ORES_LOG_SEV(lg(), info) << utility::version::format_startup_message("ORE Studio HTTP Server");
    ORES_LOG_SEV(lg(), debug) << "Configuration: " << cfg;

    const std::string http_base_url = cfg.http_base_url.empty() ?
                                          "http://localhost:" + std::to_string(cfg.server.port) :
                                          cfg.http_base_url;

    nats::service::client nats(cfg.nats);
    nats.connect();

    // The generated route units forward over NATS rather than calling a
    // service in process, so the gateway needs a service-path client. Each
    // route delegates the caller's own token on top of this identity, which
    // is what the downstream service checks.
    nats::service::nats_client service_nats(
        nats,
        iam::client::make_service_token_provider(nats, cfg.database.user, cfg.database.password));

    ORES_LOG_SEV(lg(), info) << "Initializing database connection...";
    database::context_factory::configuration db_cfg{
        .database_options = cfg.database,
        .pool_min = static_cast<std::size_t>(cfg.database.pool_min),
        .pool_max = static_cast<std::size_t>(cfg.database.pool_max),
        .pool_idle_seconds = static_cast<std::size_t>(cfg.database.pool_idle),
        .num_attempts = 10,
        .wait_time_in_seconds = 1,
        .service_account = cfg.database.user};
    auto ctx = database::context_factory::make_context(db_cfg);

    ORES_LOG_SEV(lg(), info) << "Initializing shared services...";
    auto system_flags = std::make_shared<variability::service::system_settings_service>(
        ctx, database::service::tenant_context::system_tenant_id);
    system_flags->refresh();
    auto sessions = std::make_shared<iam::service::auth_session_service>();
    auto auth_service = std::make_shared<iam::service::authorization_service>(ctx);

    ORES_LOG_SEV(lg(), info) << "Initializing event bus...";
    eventing::service::event_bus event_bus;
    eventing::service::postgres_event_source event_source(ctx, event_bus);

    // The canonical mapping, not the legacy one: the notify trigger publishes
    // the specification's event fields, and the event's own traits convert them.
    event_source.register_entity_event_mapping<variability::messaging::system_setting_event>(
        "ores_variability_system_settings");

    auto flags_sub = event_bus.subscribe<variability::messaging::system_setting_event>(
        [&system_flags](const variability::messaging::system_setting_event& e) {
            ORES_LOG_SEV(lg(), info) << "System setting changed: " << e.key.name << " (" << e.action
                                     << "), refreshing the settings cache";
            system_flags->refresh();
        });

    event_source.start();

    http::net::http_server server(io_ctx, cfg.server);

    auto session_repo = std::make_shared<iam::repository::session_repository>();
    server.set_session_bytes_callback(
        [session_repo, ctx](const std::string& session_id_str,
                            std::chrono::system_clock::time_point start_time,
                            std::size_t bytes_sent,
                            std::size_t bytes_received) {
            try {
                boost::uuids::string_generator gen;
                auto session_id = gen(session_id_str);
                session_repo->update_bytes(ctx, session_id, start_time, bytes_sent, bytes_received);
            } catch (const std::exception& e) {
                ORES_LOG_SEV(lg(), warn) << "Failed to update session bytes: " << e.what();
            }
        });

    auto router = server.get_router();
    auto registry = server.get_registry();

    http::openapi::api_info api_info;
    api_info.title = "OreStudio REST API";
    api_info.description = "RESTful API for OreStudio risk management platform";
    api_info.version = "1.0.0";
    api_info.contact_name = "Marco Craveiro";
    api_info.contact_email = "marco.craveiro@gmail.com";
    api_info.license_name = "GPL-3.0";
    registry->set_info(api_info);

    ORES_LOG_SEV(lg(), info) << "Registering API routes...";

    auto api_info_builder =
        router->get("/api/v1/info")
            .catalogue("get_info", "operations", "info", false)
            .summary("API Information")
            .description("Returns information about the API")
            .tags({"info"})
            .auth_optional()
            .handler([](const http::domain::http_request&)
                         -> asio::awaitable<http::domain::http_response> {
                co_return http::domain::http_response::json(
                    R"({"name":"OreStudio API","version":"1.0.0","status":"running"})");
            });
    router->add_route(api_info_builder.build());

    ores::http::routes::iam::iam_routes::register_routes(router, registry, service_nats);

    // The vault's two routes are hand-written because neither forwards a body
    // unchanged: a write seals in this process, and a reveal opens what the
    // vault sealed to this process. The keys are the unit's credentials, and a
    // gateway without them fails here rather than serving a route that cannot
    // answer.
    ores::http::routes::vault::vault_routes::register_routes(
        router, registry, service_nats, ores::http::routes::vault::vault_routes::load_keys());

    routes::variability_routes variability(ctx, system_flags, sessions);
    variability.register_routes(router, registry);

    ores::http::routes::assets::assets_routes::register_routes(router, registry, service_nats);

    ores::http::routes::dq::dq_routes::register_routes(router, registry, service_nats);
    ores::http::routes::scheduler::scheduler_routes::register_routes(
        router, registry, service_nats);
    ores::http::routes::refdata::refdata_routes::register_routes(
        router,
        registry,
        service_nats,
        {&ores::http::routes::marketdata::series_identity_shape_web_routes::catalogue_entry,
         &ores::http::routes::marketdata::series_identity_shape_entry_web_routes::catalogue_entry});

    ores::http::routes::history_routes::register_routes(router, registry, service_nats);

    ores::http::routes::change_reason_routes::register_routes(router, registry, service_nats);

    /*
     * The site the served client reads about itself is the BFF's file, chosen the
     * same way, so a deployment states it once for both. A server with none still
     * answers the liveness probe.
     */
    std::optional<http::site::loaded_site> site;
    try {
        site = http::site::load_site(cfg.site_config, cfg.site_env, [](std::string_view name) {
            return ores::platform::environment::environment::get_value(std::string(name));
        });
        ORES_LOG_SEV(lg(), info) << "Serving site environment " << site->served.id << " from "
                                 << site->source;
    } catch (const std::exception& e) {
        ORES_LOG_SEV(lg(), warn) << "No site routes: " << e.what();
    }
    ores::http::routes::site_routes::register_routes(router, registry, std::move(site));

    ores::http::routes::compute::compute_routes::register_routes(
        router, registry, service_nats, cfg.storage_dir);
    ores::http::routes::workflow::workflow_routes::register_routes(router, registry, service_nats);
    ores::http::routes::synthetic::synthetic_routes::register_routes(
        router, registry, service_nats);
    ores::http::routes::analytics::analytics_routes::register_routes(
        router, registry, service_nats);
    ores::http::routes::marketdata::marketdata_routes::register_routes(
        router, registry, service_nats);
    ores::http::routes::reporting::reporting_routes::register_routes(
        router, registry, service_nats, cfg.storage_dir);
    ores::http::routes::trading::trading_routes::register_routes(router, registry, service_nats);

    /*
     * The browser's door: a sign-in keeps the token here and gives the browser a
     * cookie. The session's cookie name is the deployment's, so two deployments on
     * one host do not share one.
     */
    http::domain::cookie_settings session_cookie;
    session_cookie.name = cfg.web_session_name;
    session_cookie.secure = cfg.server.enable_ssl;
    session_cookie.path = cfg.web_session_path;
    server.set_cookie_settings(session_cookie);
    // A browser session outlives its first token: the gateway renews it before it expires.
    server.set_token_renewer(http::routes::iam::session_renewal::renewer(
        service_nats, [&server] { return server.verifier(); }));
    // An LLM agent sends its key as a bearer value; the gateway exchanges it
    // with IAM for a token naming the person and the agent, and keeps the token
    // until a grant or key change clears it.
    auto agent_keys = std::make_shared<http::routes::iam::agent_key_cache>();
    server.set_bearer_exchanger(
        http::routes::iam::agent_key_exchange::exchanger(service_nats, agent_keys));
    // An agent's write is held for its person, unless a policy exempts it,
    // and replayed when they approve it.
    const auto hold_agent_write = ores::http::server::app::agent_writes::holder(ctx, service_nats);
    server.set_exchanged_write_holder(hold_agent_write);
    // Made after the server and the client its replays use, so it stops first.
    ores::http::server::app::agent_write_replays agent_replays(ctx, service_nats, server);
    // Every call an agent makes is logged for its person, reads as well as
    // writes, from the token's own claims: never the request or the answer.
    const http::domain::exchanged_call_recorder record_agent_call =
        [ctx](const http::domain::exchanged_call& call) {
            iam::domain::agent_call row;
            row.called_at = std::chrono::system_clock::now();
            row.tenant_id = call.claims.tenant_id.value_or("");
            row.party_id = call.claims.party_id.value_or("");
            row.grant_id = call.claims.grant_id.value_or("");
            row.session_id = call.claims.session_id.value_or("");
            row.grantor_account_id = call.claims.subject;
            row.method = call.method;
            row.route = call.route;
            row.status = call.status;
            row.duration_ms = static_cast<int>(call.duration.count());
            iam::repository::agent_call_log(ctx).record(std::move(row));
        };
    server.set_exchanged_call_recorder(record_agent_call);

    /*
     * The door finds the verifier when a sign-in needs it. The runner installs the
     * verifier from IAM's public key after the routes are built, so a door that kept
     * the one it was given would keep an empty one and refuse every sign-in.
     */
    http::routes::iam::auth_session_routes auth_sessions(
        service_nats, server.sessions(), [&server] { return server.verifier(); }, session_cookie);
    auth_sessions.register_routes(router, registry);

    /*
     * The door to an account held elsewhere, at the BFF's addresses beside the
     * password one. It answers before there is a session, which is the point.
     *
     * The one value it needs and must not read back is the client secret the
     * token exchange presents. The provider row names it in the vault, and this
     * unit asks for it as the consumer its deployment registered: the same
     * exchange the adapter reads a publisher's key through. A checkout that
     * placed no key resolves nothing, and a provider that issues public clients
     * asks for nothing.
     */
    ores::http::client::net::beast_transport provider_transport;

    // The browser's own session routes, at the BFF's addresses, beside the door.
    http::routes::iam::browser_session_routes browser_sessions(
        service_nats,
        server.sessions(),
        [&server] { return server.verifier(); },
        session_cookie,
        &provider_transport);
    browser_sessions.register_routes(router, registry);
    std::optional<ores::vault::client::bootstrap_credentials> vault_credentials;
    if (const auto consumer = ores::vault::client::consumer_from_environment()) {
        try {
            vault_credentials = ores::vault::client::read_credentials(*consumer);
        } catch (const std::exception& e) {
            ORES_LOG_SEV(lg(), warn)
                << "This unit cannot read the vault's credentials: " << e.what();
        }
    }
    const http::routes::iam::external_sign_in_routes::secret_resolver provider_secret =
        [&service_nats, vault_credentials](const std::string& name) -> std::optional<std::string> {
        if (!vault_credentials)
            return std::nullopt;
        const ores::vault::client::request_fn send = [&service_nats](std::string_view subject,
                                                                     std::string_view body) {
            const auto reply = service_nats.request(subject, body);
            return std::string(reinterpret_cast<const char*>(reply.data.data()), reply.data.size());
        };
        return ores::vault::client::resolve_credential(send, *vault_credentials, name);
    };
    http::routes::iam::external_sign_in_routes external_sign_in(
        service_nats,
        server.sessions(),
        [&server] { return server.verifier(); },
        session_cookie,
        provider_transport,
        provider_secret);
    external_sign_in.register_routes(router, registry);

    // The setup screens say whether the browser sent the cookie, so they share it.
    http::routes::iam::bootstrap_screen_routes bootstrap_screens(service_nats, session_cookie);
    bootstrap_screens.register_routes(router, registry);

    routes::storage_routes storage(cfg.storage_dir, auth_service, cfg.server.max_body_size);
    storage.register_routes(router, registry);

    /*
     * The change stream. One hub per process, so a publisher reaches every stream
     * and a stream reads only what it was given. The keep-alive is what a proxy
     * needs to see on a quiet market.
     */
    auto changes = std::make_shared<http::stream::change_hub>(
        database::service::tenant_context::system_tenant_id);
    auto gathered = std::make_shared<http::stream::change_coalescer>();
    routes::change_routes change_stream(changes, std::chrono::milliseconds(15000));
    change_stream.register_routes(router, registry);

    /*
     * A window short enough that a screen does not notice it, and long enough that a
     * bulk import arrives as one frame per collection rather than one per row. The
     * feed fills the window from what the stores announce, so both ends of the
     * stream now exist.
     */
    auto ticker = std::make_shared<http::stream::change_ticker>(
        *gathered, *changes, std::chrono::milliseconds(150));
    auto feed = std::make_shared<http::stream::change_feed>(*gathered);

    /*
     * Last, because the bundle answers what no other route claimed: a screen path
     * deep in the application reaches the shell, and the browser's router decides.
     */
    if (!cfg.web_dir.empty()) {
        if (std::filesystem::is_directory(cfg.web_dir)) {
            routes::web_bundle_routes::register_routes(
                std::make_shared<routes::web_bundle_routes>(cfg.web_dir), router, registry);
        } else {
            ORES_LOG_SEV(lg(), warn)
                << "No browser bundle at " << cfg.web_dir << "; the server serves no application";
        }
    }

    // An LLM agent reaches ORE's operations through MCP, with its own key.
    const auto operations = std::make_shared<const mcp::operation_catalogue>(router->routes());
    mcp::register_routes(
        std::make_shared<const mcp::endpoint>(
            std::make_shared<const mcp::catalogue_tools>(
                operations,
                mcp::catalogue_tools_options{.hold = hold_agent_write,
                                             .record = record_agent_call}),
            mcp::endpoint_options{.server_version = std::string(service_version),
                                  .instructions =
                                      "Find an operation with find_operations, or walk them from "
                                      "list_areas, then call it with call_operation."}),
        router,
        registry);

    /*
     * The assistant answers from the same catalogue the agents walk, so it and
     * they name one set of operations. Its own routes are registered after the
     * catalogue is built: the assistant does not name itself.
     */
    const auto assistant_conversations =
        std::make_shared<const iam::repository::assistant_conversation_store>(ctx);
    /*
     * A stream settles its exchange on the io thread, where a database call
     * would stall every connection; the writer's own thread makes the call.
     */
    const std::shared_ptr<http::assistant::turn_sink> assistant_turns =
        std::make_shared<http::assistant::turn_writer>(
            [assistant_conversations](const http::assistant::turn_write& w) {
                if (!w.end) {
                    assistant_conversations->save_partial(w.tenant_id, w.turn, w.answer, w.thought);
                    return;
                }
                const bool failed = *w.end == http::assistant::turn_end::failed;
                assistant_conversations->finish(
                    w.tenant_id,
                    w.turn,
                    http::assistant::to_string(*w.end),
                    w.answer,
                    w.thought,
                    *w.end == http::assistant::turn_end::done ? w.event : std::string{},
                    failed ? w.event : std::string{});
            },
            [](const std::string& turn, const std::string& why) {
                ORES_LOG_SEV(lg(), warn)
                    << "An exchange of the assistant was not stored: " << turn << ": " << why;
            });
    routes::assistant_routes assistant_answers(
        http::assistant::settings{.host = cfg.assistant_host,
                                  .port = cfg.assistant_port,
                                  .model = cfg.assistant_model,
                                  .context_tokens = cfg.assistant_context_tokens},
        operations,
        assistant_conversations,
        assistant_turns);
    assistant_answers.register_routes(router, registry);

    // A client that MCP refuses finds ORE's own sign-in from what these publish.
    oauth::register_routes(router, registry);

    http::routes::iam::oauth_client_registry oauth_clients(provider_transport);
    const auto oauth_kept = std::make_shared<http::routes::iam::oauth_authorizations>();
    http::routes::iam::oauth_authorization_routes oauth_authorization(
        [&oauth_clients](const std::string& id) { return oauth_clients.find(id); },
        http::routes::iam::oauth_authorization_routes::granting_through(service_nats),
        oauth_kept);
    oauth_authorization.register_routes(router, registry);

    http::routes::iam::oauth_token_routes oauth_token(
        oauth_kept,
        http::routes::iam::oauth_token_routes::exchanging_through(service_nats),
        http::routes::iam::oauth_token_routes::rotating_through(service_nats));
    oauth_token.register_routes(router, registry);

    // Every route states its place in the catalogue an LLM agent walks, so the
    // catalogue is complete by construction: a server with one that does not
    // refuses to start.
    if (const auto undeclared = router->uncatalogued(); !undeclared.empty()) {
        for (const auto& route : undeclared)
            ORES_LOG_SEV(lg(), error) << "Route without a catalogue declaration: " << route;
        throw std::runtime_error(std::to_string(undeclared.size()) +
                                 " routes declare no place in the operation catalogue.");
    }

    ORES_LOG_SEV(lg(), info) << "API routes registered.";
    ORES_LOG_SEV(lg(), info) << "Total endpoints: " << router->routes().size();
    ORES_LOG_SEV(lg(), info) << "OpenAPI spec available at /openapi.json";
    ORES_LOG_SEV(lg(), info) << "Swagger UI available at /swagger";
    ORES_LOG_SEV(lg(), info) << "HTTP base URL advertised via NATS: " << http_base_url;

    // Bound before the await, so no lambda of the call lives in this frame; see run().
    auto service_run = ores::service::service::run(
        io_ctx,
        nats,
        service_name,
        [&http_base_url, &server, feed, agent_keys, &agent_replays](auto& n, auto verifier) {
            if (!verifier)
                throw std::runtime_error(
                    "JWT verifier is required to register HTTP server handlers.");
            // The runner has IAM's public key; the HTTP routes need it too,
            // because the callers hold the RS256 session tokens IAM signs.
            server.set_verifier(
                std::make_shared<ores::security::jwt::jwt_authenticator>(*verifier));
            auto subs = ores::http::server::messaging::registrar::register_handlers(
                n, std::move(*verifier), http_base_url, feed);
            // One replica takes each approval, so no two replay one write.
            subs.push_back(n.queue_subscribe("inbox.v1.events.approval_requests.>",
                                             "ores.http.server.agent_writes",
                                             [&agent_replays](ores::nats::message msg) {
                                                 agent_replays.on_request_event(msg);
                                             }));
            // A revoked grant or key must stop its agent at the next call, so
            // every change to either clears the agent token cache.
            for (const auto* subject :
                 {"iam.v1.events.agent_grants.>", "iam.v1.events.agent_keys.>"})
                subs.push_back(n.subscribe(std::string(subject), [agent_keys](ores::nats::message) {
                    agent_keys->clear();
                }));
            return subs;
        },
        [&, ticker](asio::io_context& ioc) {
            auto hb = std::make_shared<ores::service::service::heartbeat_publisher>(
                std::string(service_name), std::string(service_version), nats);
            asio::co_spawn(ioc, [hb]() { return hb->run(); }, asio::detached);
            asio::co_spawn(
                ioc,
                [ticker, executor = ioc.get_executor()]() -> asio::awaitable<void> {
                    co_await ticker->run(executor);
                },
                asio::detached);
            asio::co_spawn(
                ioc,
                [&server]() -> asio::awaitable<void> { co_await server.run(); },
                asio::detached);
        },
        [&, ticker]() {
            server.stop();
            event_source.stop();
            ticker->stop();
        });
    co_await std::move(service_run);
    co_return;
}

}
