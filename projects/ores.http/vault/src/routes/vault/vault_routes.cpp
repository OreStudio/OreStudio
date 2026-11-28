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
#include "ores.http/routes/vault/vault_routes.hpp"
#include "ores.http.nats/forwarding.hpp"
#include "ores.nats/service/request_helpers.hpp"
#include "ores.platform/credentials/credential_store.hpp"
#include "ores.security/crypto/sealed_box.hpp"
#include "ores.utility/convert/base64_converter.hpp"
#include "ores.vault.api/messaging/consumer_protocol.hpp"
#include "ores.vault.api/messaging/custody_context.hpp"
#include "ores.vault.api/messaging/secret_operations_protocol.hpp"
#include "ores.vault.api/messaging/secret_protocol.hpp"
#include <boost/json.hpp>
#include <map>
#include <string>
#include <utility>
#include <vector>

namespace ores::http::routes::vault {

using namespace ores::logging;
using ores::platform::credentials::credential_store;
using ores::security::crypto::sealed_box;
using ores::utility::convert::base64_converter;
using ores::vault::messaging::custody_context;

namespace {

/// The credential the deployment places for the gateway's own key pair.
constexpr std::string_view gateway_credential = "gateway.transport.key";

/// Reads a paging number from the query string, defaulting when it is absent.
[[nodiscard]] std::uint32_t number_param(const ores::http::domain::http_request& req,
                                         std::string_view name,
                                         std::uint32_t fallback) {
    const auto raw = req.get_query_param(std::string(name));
    if (raw.empty()) {
        return fallback;
    }
    try {
        return static_cast<std::uint32_t>(std::stoul(raw));
    } catch (const std::exception&) {
        throw std::runtime_error("The query parameter " + std::string(name) + " is not a number");
    }
}

/**
 * @brief Whether a name is a path the vault and its screens can group.
 *
 * A secret is named by a path so that a family of them shares a prefix, as a
 * key-value store does: =vendor/bloomberg/production/api_key=. Each segment is
 * lower case letters, digits and the three separators a service name uses, so a
 * name that predates paths — =db.marketdata_service.password= — is one segment
 * and still valid.
 */
bool is_secret_path(std::string_view name) {
    if (name.empty() || name.size() > 255 || name.front() == '/' || name.back() == '/')
        return false;
    auto segment_length = std::size_t{0};
    for (const auto c : name) {
        if (c == '/') {
            if (segment_length == 0)
                return false;
            segment_length = 0;
            continue;
        }
        const auto lower = c >= 'a' && c <= 'z';
        const auto digit = c >= '0' && c <= '9';
        if (!lower && !digit && c != '_' && c != '-' && c != '.')
            return false;
        ++segment_length;
    }
    return segment_length > 0;
}

/// Reads one string member of a JSON body, refusing a body that lacks it.
[[nodiscard]] std::string field(const boost::json::object& body, std::string_view name) {
    const auto found = body.find(name);
    if (found == body.end() || !found->value().is_string()) {
        throw std::runtime_error("The body names no " + std::string(name));
    }
    return std::string(found->value().as_string());
}

/**
 * @brief The labels a body states, refusing a body shaped like none.
 *
 * The values are not checked here: the vault is the boundary every label
 * crosses, and it states what a label may be in its own words. This reads the
 * shape, because a body that is not an object of strings cannot be forwarded at
 * all.
 */
[[nodiscard]] std::map<std::string, std::string> labels_of(const boost::json::object& body) {
    const auto found = body.find("labels");
    if (found == body.end()) {
        return {};
    }
    if (!found->value().is_object()) {
        throw std::runtime_error("The body's labels are not an object of strings");
    }

    std::map<std::string, std::string> labels;
    for (const auto& [key, value] : found->value().as_object()) {
        if (!value.is_string()) {
            throw std::runtime_error("The label " + std::string(key) + " is not a string");
        }
        labels.emplace(std::string(key), std::string(value.as_string()));
    }
    return labels;
}

/**
 * @brief One secret as a screen reads it: its metadata, its labels, and no
 * value.
 *
 * The generated list answers the stored rows, and a row carries the JSON object
 * the labels column holds and the sealed value beside it. The public answer
 * states the labels as the object they are and states no ciphertext at all, so
 * the list cannot hand out a value that no permission asked for.
 */
[[nodiscard]] boost::json::object secret_summary(const boost::json::object& row) {
    const auto at = [&row](std::string_view name) -> const boost::json::value& {
        static const boost::json::value missing;
        const auto found = row.find(name);
        return found == row.end() ? missing : found->value();
    };

    boost::json::object summary;
    summary["id"] = at("id");
    summary["name"] = at("name");
    summary["owner"] = at("owner");
    summary["description"] = at("description");
    summary["key_version"] = at("key_version");
    summary["modified_by"] = at("modified_by");
    summary["recorded_at"] = at("recorded_at");

    const auto& labels = at("labels");
    summary["labels"] =
        labels.is_string() ? boost::json::parse(labels.as_string()) : boost::json::object{};
    return summary;
}

}

std::shared_ptr<const vault_routes::gateway_keys> vault_routes::load_keys() {
    auto keys = std::make_shared<gateway_keys>();
    keys->private_key = credential_store::read(gateway_credential, sealed_box::KEY_LEN);
    keys->public_key = sealed_box::public_key_of(keys->private_key);
    ORES_LOG_SEV(lg(), info) << "Read the gateway's transport key";
    return keys;
}

void vault_routes::register_routes(std::shared_ptr<ores::http::net::router> router,
                                   std::shared_ptr<ores::http::openapi::endpoint_registry> registry,
                                   ores::nats::service::nats_client& session,
                                   std::shared_ptr<const gateway_keys> keys) {
    ORES_LOG_SEV(lg(), info) << "Registering vault routes";

    auto write_route = router->post("/api/v1/vault/secrets")
                           .summary("Store a secret")
                           .description("Seals the value to the vault and forwards the write.")
                           .tags({"vault"})
                           .entity_catalogue("vault", "secrets", "write")
                           .json_body()
                           .auth_required()
                           .handler([&session, keys](const ores::http::domain::http_request& req) {
                               return handle_write(req, session, *keys);
                           });
    const auto write_built = write_route.build();
    router->add_route(write_built);
    registry->register_route(write_built);

    auto list_route = router->get("/api/v1/vault/secrets")
                          .summary("List the secrets")
                          .description("The secrets this tenant keeps, without their values.")
                          .tags({"vault"})
                          .entity_catalogue("vault", "secrets", "list")
                          .no_body()
                          .auth_required()
                          .handler([&session](const ores::http::domain::http_request& req) {
                              return handle_list_secrets(req, session);
                          });
    const auto list_built = list_route.build();
    router->add_route(list_built);
    registry->register_route(list_built);

    auto consumers_route = router->get("/api/v1/vault/consumers")
                               .summary("List the consumers")
                               .description("The services that may receive a secret, and whether "
                                            "each is enabled.")
                               .tags({"vault"})
                               .entity_catalogue("vault", "consumers", "list")
                               .no_body()
                               .auth_required()
                               .handler([&session](const ores::http::domain::http_request& req) {
                                   return handle_list_consumers(req, session);
                               });
    const auto consumers_built = consumers_route.build();
    router->add_route(consumers_built);
    registry->register_route(consumers_built);

    auto describe_route = router->get("/api/v1/vault/secrets/{name}")
                              .summary("Read one secret's metadata")
                              .description("The record a screen shows: the consumer that owns the "
                                           "secret, the key version that protects it, the labels "
                                           "that say what it is and when it was last written. "
                                           "Never its value, which is a separate ask.")
                              .tags({"vault"})
                              .entity_catalogue("vault", "secrets", "describe")
                              .no_body()
                              .auth_required()
                              .handler([&session](const ores::http::domain::http_request& req) {
                                  return handle_describe(req, session);
                              });
    const auto describe_built = describe_route.build();
    router->add_route(describe_built);
    registry->register_route(describe_built);

    auto labels_route = router->put("/api/v1/vault/secrets/{name}/labels")
                            .summary("Replace one secret's labels")
                            .description("Says what a secret is, without reading or changing its "
                                         "value. The whole set is replaced, so an empty set clears "
                                         "every label.")
                            .tags({"vault"})
                            .entity_catalogue("vault", "secrets", "label")
                            .json_body()
                            .auth_required()
                            .handler([&session](const ores::http::domain::http_request& req) {
                                return handle_labels(req, session);
                            });
    const auto labels_built = labels_route.build();
    router->add_route(labels_built);
    registry->register_route(labels_built);

    auto remove_route = router->delete_("/api/v1/vault/secrets/{name}")
                            .summary("Delete one secret")
                            .description("Forwards the removal with the person's own token. The "
                                         "vault records the ask, so the secret keeps a use record "
                                         "after the row is gone.")
                            .tags({"vault"})
                            .entity_catalogue("vault", "secrets", "delete")
                            .no_body()
                            .auth_required()
                            .handler([&session](const ores::http::domain::http_request& req) {
                                return handle_remove(req, session);
                            });
    const auto remove_built = remove_route.build();
    router->add_route(remove_built);
    registry->register_route(remove_built);

    auto reveal_route =
        router->get("/api/v1/vault/secrets/{name}/value")
            .summary("Reveal one secret")
            .description("Checks the caller holds the resolve permission, asks the vault as this "
                         "process because it holds the key the answer is sealed to, and opens it.")
            .tags({"vault"})
            .entity_catalogue("vault", "secrets", "resolve")
            .no_body()
            .auth_required()
            .handler([&session, keys](const ores::http::domain::http_request& req) {
                return handle_reveal(req, session, *keys);
            });
    const auto reveal_built = reveal_route.build();
    router->add_route(reveal_built);
    registry->register_route(reveal_built);
}

boost::asio::awaitable<ores::http::domain::http_response>
vault_routes::handle_write(const ores::http::domain::http_request& req,
                           ores::nats::service::nats_client& session,
                           const gateway_keys& keys) {
    using namespace ores::http::forwarding;

    try {
        const auto body = boost::json::parse(req.body).as_object();
        const auto name = field(body, "name");
        const auto owner = field(body, "owner");
        const auto value = field(body, "value");

        if (!is_secret_path(name)) {
            co_return ores::http::domain::http_response::bad_request(
                "A secret's name is a path of lower case segments separated by /, such as "
                "vendor/bloomberg/production/api_key");
        }

        // The vault publishes the key a caller seals to. A write cannot happen
        // without it, and it is not a secret, so a miss is a bad request and
        // not an authorisation failure.
        const auto published =
            authenticated_request_and_decode<ores::vault::messaging::vault_public_key_response>(
                session,
                ores::vault::messaging::vault_public_key_request::nats_subject,
                ores::vault::messaging::vault_public_key_request{});
        if (!published.has_value() || !published->success) {
            co_return ores::http::domain::http_response::internal_error(
                "The vault published no transport key");
        }

        const auto raw_key = base64_converter::convert(published->public_key);
        const auto sealed =
            sealed_box::seal(std::vector<unsigned char>(raw_key.begin(), raw_key.end()),
                             value,
                             custody_context::write(name, owner));

        ores::vault::messaging::write_secret_request request;
        request.name = name;
        request.owner = owner;
        request.sealed_value = sealed;

        // The person's own token travels with the request, so the vault checks
        // the permission they hold and records them as the actor.
        co_return respond(req, session, request);
    } catch (const ores::http::net::record_routes::refusal& r) {
        co_return ores::http::net::record_routes::answer(r);
    } catch (const std::exception& e) {
        ORES_LOG_SEV(lg(), warn) << "Write refused: " << e.what();
        co_return ores::http::domain::http_response::bad_request(e.what());
    }
}

boost::asio::awaitable<ores::http::domain::http_response>
vault_routes::handle_list_secrets(const ores::http::domain::http_request& req,
                                  ores::nats::service::nats_client& session) {
    try {
        ores::http::forwarding::require_permission(
            req, session, "vault::secrets:read", "Listing the secrets");
        ores::vault::messaging::list_secrets_request request;
        request.offset = number_param(req, "offset", request.offset);
        request.limit = number_param(req, "limit", request.limit);

        const auto answer = ores::http::forwarding::forward(req, session, request);
        ores::http::net::record_routes::require_ok(answer.result);

        // The list states what the vault holds and never what it keeps: the
        // rows are read as the store answers them and restated as the metadata
        // a screen shows, so no ciphertext is on this door at all.
        const auto rows =
            boost::json::parse(ores::utility::codec::wire_traits<
                               ores::vault::messaging::list_secrets_response>::write_json(answer));
        boost::json::array summaries;
        for (const auto& row : rows.at("secrets").as_array()) {
            summaries.push_back(secret_summary(row.as_object()));
        }

        boost::json::object body;
        body["result"] = rows.at("result");
        body["secrets"] = std::move(summaries);
        body["total"] = rows.at("total");
        co_return ores::http::domain::http_response::json(boost::json::serialize(body));
    } catch (const ores::http::net::record_routes::refusal& r) {
        co_return ores::http::net::record_routes::answer(r);
    } catch (const std::exception& e) {
        ORES_LOG_SEV(lg(), warn) << "List refused: " << e.what();
        co_return ores::http::domain::http_response::bad_request(e.what());
    }
}

boost::asio::awaitable<ores::http::domain::http_response>
vault_routes::handle_list_consumers(const ores::http::domain::http_request& req,
                                    ores::nats::service::nats_client& session) {
    try {
        ores::http::forwarding::require_permission(
            req, session, "vault::secrets:read", "Listing the consumers");
        ores::vault::messaging::list_consumers_request request;
        request.offset = number_param(req, "offset", request.offset);
        request.limit = number_param(req, "limit", request.limit);
        co_return ores::http::forwarding::respond(req, session, request);
    } catch (const ores::http::net::record_routes::refusal& r) {
        co_return ores::http::net::record_routes::answer(r);
    } catch (const std::exception& e) {
        ORES_LOG_SEV(lg(), warn) << "List refused: " << e.what();
        co_return ores::http::domain::http_response::bad_request(e.what());
    }
}

boost::asio::awaitable<ores::http::domain::http_response>
vault_routes::handle_describe(const ores::http::domain::http_request& req,
                              ores::nats::service::nats_client& session) {
    try {
        const auto name = req.get_path_param("name");
        if (name.empty()) {
            co_return ores::http::domain::http_response::bad_request("The path names no secret");
        }

        ores::http::forwarding::require_permission(
            req, session, "vault::secrets:read", "Reading a secret's metadata");
        co_return ores::http::forwarding::respond(
            req, session, ores::vault::messaging::describe_secret_request{.name = name});
    } catch (const ores::http::net::record_routes::refusal& r) {
        co_return ores::http::net::record_routes::answer(r);
    } catch (const std::exception& e) {
        ORES_LOG_SEV(lg(), warn) << "Describe refused: " << e.what();
        co_return ores::http::domain::http_response::bad_request(e.what());
    }
}

boost::asio::awaitable<ores::http::domain::http_response>
vault_routes::handle_labels(const ores::http::domain::http_request& req,
                            ores::nats::service::nats_client& session) {
    try {
        const auto name = req.get_path_param("name");
        if (name.empty()) {
            co_return ores::http::domain::http_response::bad_request("The path names no secret");
        }

        ores::http::forwarding::require_permission(
            req, session, "vault::secrets:write", "Labelling a secret");

        const auto body = boost::json::parse(req.body).as_object();
        ores::vault::messaging::label_secret_request request;
        request.name = name;
        request.labels = labels_of(body);

        // The person's own token travels with the request, so the vault checks
        // the permission they hold and records them as the actor.
        co_return ores::http::forwarding::respond(req, session, request);
    } catch (const ores::http::net::record_routes::refusal& r) {
        co_return ores::http::net::record_routes::answer(r);
    } catch (const std::exception& e) {
        ORES_LOG_SEV(lg(), warn) << "Label refused: " << e.what();
        co_return ores::http::domain::http_response::bad_request(e.what());
    }
}

boost::asio::awaitable<ores::http::domain::http_response>
vault_routes::handle_remove(const ores::http::domain::http_request& req,
                            ores::nats::service::nats_client& session) {
    try {
        const auto name = req.get_path_param("name");
        if (name.empty()) {
            co_return ores::http::domain::http_response::bad_request("The path names no secret");
        }

        ores::http::forwarding::require_permission(
            req, session, "vault::secrets:delete", "Deleting a secret");
        co_return ores::http::forwarding::respond(
            req, session, ores::vault::messaging::remove_secret_request{.name = name});
    } catch (const ores::http::net::record_routes::refusal& r) {
        co_return ores::http::net::record_routes::answer(r);
    } catch (const std::exception& e) {
        ORES_LOG_SEV(lg(), warn) << "Delete refused: " << e.what();
        co_return ores::http::domain::http_response::bad_request(e.what());
    }
}

boost::asio::awaitable<ores::http::domain::http_response>
vault_routes::handle_reveal(const ores::http::domain::http_request& req,
                            ores::nats::service::nats_client& session,
                            const gateway_keys& keys) {
    try {
        const auto name = req.get_path_param("name");
        if (name.empty()) {
            co_return ores::http::domain::http_response::bad_request("The path names no secret");
        }

        // The vault seals to the consumer its own token names, and the resolve
        // below is asked as this process, so the person's permission is checked
        // here: without it a session could reveal a secret it may not read.
        ores::http::forwarding::require_permission(
            req, session, "vault::secrets:resolve", "Revealing a secret");

        // The vault seals only to a consumer it knows, so the gateway states
        // its own public key first. The row is about this process: the vault
        // takes the name from the token, so this can only ever register the
        // caller. Repeating it is harmless, and a failed registration is left
        // for the resolve to report.
        ores::vault::messaging::register_consumer_request registration;
        registration.public_key = base64_converter::convert(keys.public_key);
        const auto registered = ores::nats::service::authenticated_request_and_decode<
            ores::vault::messaging::register_consumer_response>(
            session, ores::vault::messaging::register_consumer_request::nats_subject, registration);
        if (!registered.has_value() || !registered->success) {
            ORES_LOG_SEV(lg(), warn) << "The gateway could not register its key with the vault";
        }

        // The gateway resolves as itself: the vault seals to the consumer its
        // own token names, which is the only consumer holding a key here. The
        // person's permission is the vault's to check on the write and the
        // gateway's log records them on the read.
        const auto resolved = ores::nats::service::authenticated_request_and_decode<
            ores::vault::messaging::resolve_secret_response>(
            session,
            ores::vault::messaging::resolve_secret_request::nats_subject,
            ores::vault::messaging::resolve_secret_request{.name = name});
        if (!resolved.has_value()) {
            co_return ores::http::domain::http_response::internal_error(
                "The vault answered nothing");
        }
        if (!resolved->success) {
            co_return ores::http::domain::http_response::not_found(resolved->message);
        }

        const auto value = sealed_box::open(
            keys.private_key,
            resolved->sealed_value,
            custody_context::delivery(resolved->subject, resolved->name, resolved->key_version));

        boost::json::object answer_body;
        answer_body["name"] = resolved->name;
        answer_body["key_version"] = resolved->key_version;
        answer_body["value"] = value;
        auto answer = ores::http::domain::http_response::json(boost::json::serialize(answer_body));
        // A value a person asked for is never cached by anything between here
        // and the screen.
        answer.headers["Cache-Control"] = "no-store";
        co_return answer;
    } catch (const ores::http::net::record_routes::refusal& r) {
        co_return ores::http::net::record_routes::answer(r);
    } catch (const std::exception& e) {
        ORES_LOG_SEV(lg(), warn) << "Reveal refused: " << e.what();
        co_return ores::http::domain::http_response::bad_request(e.what());
    }
}

}
