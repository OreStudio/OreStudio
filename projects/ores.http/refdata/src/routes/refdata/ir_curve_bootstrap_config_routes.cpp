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
/**
 * AUTO-GENERATED FILE - DO NOT EDIT MANUALLY
 * Template: cpp_http_route_impl.cpp.mustache
 * To modify, update the template and regenerate.
 */
#include "ores.http/routes/refdata/ir_curve_bootstrap_config_routes.hpp"
#include "ores.http.nats/forwarding.hpp"
#include "ores.refdata.api/messaging/ir_curve_bootstrap_config_protocol.hpp"
#include "ores.utility/codec/wire_traits_fwd.hpp"
#include <boost/lexical_cast.hpp>
#include <boost/uuid/uuid_io.hpp>
#include <algorithm>
#include <cstdint>
#include <exception>
#include <initializer_list>
#include <memory>
#include <optional>
#include <stdexcept>
#include <string>
#include <string_view>
#include <type_traits>
#include <utility>
#include <vector>

namespace ores::http::routes::refdata {

using namespace logging;
using ores::http::domain::http_request;
using ores::http::domain::http_response;
using ores::http::domain::http_status;
using ores::nats::service::nats_client;
namespace messaging = ores::refdata::messaging;

namespace {

/**
 * @brief The request a body states, or nothing when it states none.
 *
 * The request's own codec reads it, so this unit needs no shape of the types the
 * request holds.
 */
template <typename T>
std::optional<T> ir_curve_bootstrap_config_read_body(std::string_view body) {
    try {
        return ores::utility::codec::wire_traits<T>::read_json(body);
    } catch (const std::exception&) {
        return std::nullopt;
    }
}

/**
 * @brief Read one path or query parameter as the member's own type.
 *
 * A string member takes the parameter verbatim; every other member goes
 * through the lexical conversion its own type defines. The parameter's name
 * travels with the value so a malformed one names the member it belongs to
 * rather than the exception's own text.
 */
template <typename T>
T ir_curve_bootstrap_config_read_param(const std::string& raw, const std::string& name) {
    try {
        if constexpr (std::is_same_v<T, std::string>) {
            return raw;
        } else if constexpr (std::is_same_v<T, bool>) {
            return raw == "true" || raw == "1";
        } else {
            return boost::lexical_cast<T>(raw);
        }
    } catch (const std::exception&) {
        throw std::runtime_error("Invalid value for " + name + ": " + raw);
    }
}


/**
 * @brief Apply the page and the order a caller stated.
 *
 * A parameter the caller left out leaves the request's own default standing,
 * so a route that documents a page cannot silently change a request that
 * stated none.
 */
template <typename Request>
void ir_curve_bootstrap_config_apply_page(Request& msg, const http_request& req) {
    if (const auto raw = req.get_query_param("offset"); !raw.empty()) {
        msg.offset = ir_curve_bootstrap_config_read_param<std::uint32_t>(raw, "offset");
    }
    if (const auto raw = req.get_query_param("limit"); !raw.empty()) {
        msg.limit = ir_curve_bootstrap_config_read_param<std::uint32_t>(raw, "limit");
    }
    if (const auto raw = req.get_query_param("sort"); !raw.empty()) {
        msg.order.field = raw;
    }
    msg.order.descending = req.get_query_param("descending") == "true";
}

/**
 * @brief Read a comma-separated parameter as a list of the member's own type.
 *
 * An empty item is refused, because it would otherwise match the empty value.
 */
template <typename T>
std::vector<T> ir_curve_bootstrap_config_read_list(const std::string& raw,
                                                   const std::string& name) {
    std::vector<T> values;
    std::string::size_type begin = 0;
    while (true) {
        const auto end = raw.find(',', begin);
        const auto item = raw.substr(begin, end == std::string::npos ? end : end - begin);
        if (item.empty()) {
            throw std::runtime_error("Invalid value for " + name + ": " + raw);
        }
        values.push_back(ir_curve_bootstrap_config_read_param<T>(item, name));
        if (end == std::string::npos) {
            return values;
        }
        begin = end + 1;
    }
}

/**
 * @brief Refuse a filter this route does not declare.
 *
 * A filter that narrowed nothing would read as an answer, so the route names it
 * rather than ignoring it.
 */
[[maybe_unused]] void ir_curve_bootstrap_config_refuse_undeclared_filters(
    const http_request& req, std::initializer_list<std::string_view> declared) {
    for (const auto& [name, value] : req.query_params) {
        if (name.starts_with("f.") &&
            std::find(declared.begin(), declared.end(), name) == declared.end()) {
            throw std::runtime_error("This list cannot be filtered by " + name.substr(2) + ".");
        }
    }
}

}

boost::asio::awaitable<http_response>
ir_curve_bootstrap_config_routes::handle_list(const http_request& req, nats_client& session) {
    using request_type = messaging::list_ir_curve_bootstrap_configs_request;
    try {
        request_type msg;
        ir_curve_bootstrap_config_refuse_undeclared_filters(req,
                                                            {
                                                                "f.currency_code",
                                                                "f.curve_family_role",
                                                                "f.funding_basis_code",
                                                                "f.discount_curve_config_id",
                                                                "f.foreign_anchor_config_id",
                                                                "f.index_curve_config_id",
                                                                "f.id_one_of",
                                                                "f.currency_code_one_of",
                                                                "f.curve_family_role_one_of",
                                                                "f.funding_basis_code_one_of",
                                                                "f.discount_curve_config_id_one_of",
                                                                "f.foreign_anchor_config_id_one_of",
                                                                "f.index_curve_config_id_one_of",
                                                            });
        ir_curve_bootstrap_config_apply_page(msg, req);
        if (const auto raw = req.get_query_param("search"); !raw.empty()) {
            msg.filter = messaging::ir_curve_bootstrap_configs_filter{};
            msg.filter->search = raw;
        }
        if (const auto raw = req.get_query_param("f.currency_code"); !raw.empty()) {
            if (!msg.filter)
                msg.filter = messaging::ir_curve_bootstrap_configs_filter{};
            msg.filter->currency_code =
                ir_curve_bootstrap_config_read_param<std::string>(raw, "f.currency_code");
        }
        if (const auto raw = req.get_query_param("f.curve_family_role"); !raw.empty()) {
            if (!msg.filter)
                msg.filter = messaging::ir_curve_bootstrap_configs_filter{};
            msg.filter->curve_family_role =
                ir_curve_bootstrap_config_read_param<std::string>(raw, "f.curve_family_role");
        }
        if (const auto raw = req.get_query_param("f.funding_basis_code"); !raw.empty()) {
            if (!msg.filter)
                msg.filter = messaging::ir_curve_bootstrap_configs_filter{};
            msg.filter->funding_basis_code =
                ir_curve_bootstrap_config_read_param<std::string>(raw, "f.funding_basis_code");
        }
        if (const auto raw = req.get_query_param("f.discount_curve_config_id"); !raw.empty()) {
            if (!msg.filter)
                msg.filter = messaging::ir_curve_bootstrap_configs_filter{};
            msg.filter->discount_curve_config_id =
                ir_curve_bootstrap_config_read_param<boost::uuids::uuid>(
                    raw, "f.discount_curve_config_id");
        }
        if (const auto raw = req.get_query_param("f.foreign_anchor_config_id"); !raw.empty()) {
            if (!msg.filter)
                msg.filter = messaging::ir_curve_bootstrap_configs_filter{};
            msg.filter->foreign_anchor_config_id =
                ir_curve_bootstrap_config_read_param<boost::uuids::uuid>(
                    raw, "f.foreign_anchor_config_id");
        }
        if (const auto raw = req.get_query_param("f.index_curve_config_id"); !raw.empty()) {
            if (!msg.filter)
                msg.filter = messaging::ir_curve_bootstrap_configs_filter{};
            msg.filter->index_curve_config_id =
                ir_curve_bootstrap_config_read_param<boost::uuids::uuid>(raw,
                                                                         "f.index_curve_config_id");
        }
        if (const auto raw = req.get_query_param("f.id_one_of"); !raw.empty()) {
            if (!msg.filter)
                msg.filter = messaging::ir_curve_bootstrap_configs_filter{};
            msg.filter->id_one_of =
                ir_curve_bootstrap_config_read_list<boost::uuids::uuid>(raw, "f.id_one_of");
        }
        if (const auto raw = req.get_query_param("f.currency_code_one_of"); !raw.empty()) {
            if (!msg.filter)
                msg.filter = messaging::ir_curve_bootstrap_configs_filter{};
            msg.filter->currency_code_one_of =
                ir_curve_bootstrap_config_read_list<std::string>(raw, "f.currency_code_one_of");
        }
        if (const auto raw = req.get_query_param("f.curve_family_role_one_of"); !raw.empty()) {
            if (!msg.filter)
                msg.filter = messaging::ir_curve_bootstrap_configs_filter{};
            msg.filter->curve_family_role_one_of =
                ir_curve_bootstrap_config_read_list<std::string>(raw, "f.curve_family_role_one_of");
        }
        if (const auto raw = req.get_query_param("f.funding_basis_code_one_of"); !raw.empty()) {
            if (!msg.filter)
                msg.filter = messaging::ir_curve_bootstrap_configs_filter{};
            msg.filter->funding_basis_code_one_of =
                ir_curve_bootstrap_config_read_list<std::string>(raw,
                                                                 "f.funding_basis_code_one_of");
        }
        if (const auto raw = req.get_query_param("f.discount_curve_config_id_one_of");
            !raw.empty()) {
            if (!msg.filter)
                msg.filter = messaging::ir_curve_bootstrap_configs_filter{};
            msg.filter->discount_curve_config_id_one_of =
                ir_curve_bootstrap_config_read_list<boost::uuids::uuid>(
                    raw, "f.discount_curve_config_id_one_of");
        }
        if (const auto raw = req.get_query_param("f.foreign_anchor_config_id_one_of");
            !raw.empty()) {
            if (!msg.filter)
                msg.filter = messaging::ir_curve_bootstrap_configs_filter{};
            msg.filter->foreign_anchor_config_id_one_of =
                ir_curve_bootstrap_config_read_list<boost::uuids::uuid>(
                    raw, "f.foreign_anchor_config_id_one_of");
        }
        if (const auto raw = req.get_query_param("f.index_curve_config_id_one_of"); !raw.empty()) {
            if (!msg.filter)
                msg.filter = messaging::ir_curve_bootstrap_configs_filter{};
            msg.filter->index_curve_config_id_one_of =
                ir_curve_bootstrap_config_read_list<boost::uuids::uuid>(
                    raw, "f.index_curve_config_id_one_of");
        }
        co_return ores::http::forwarding::respond(req, session, msg);
    } catch (const std::exception& e) {
        co_return http_response::api_error(http_status::bad_request, "invalid-request", e.what());
    }
}

boost::asio::awaitable<http_response>
ir_curve_bootstrap_config_routes::handle_get(const http_request& req, nats_client& session) {
    using request_type = messaging::get_ir_curve_bootstrap_config_request;
    try {
        request_type msg;
        msg.key.id = ir_curve_bootstrap_config_read_param<boost::uuids::uuid>(
            req.get_path_param("id"), "id");
        co_return ores::http::forwarding::respond(req, session, msg);
    } catch (const std::exception& e) {
        co_return http_response::api_error(http_status::bad_request, "invalid-request", e.what());
    }
}

boost::asio::awaitable<http_response>
ir_curve_bootstrap_config_routes::handle_get_many(const http_request& req, nats_client& session) {
    using request_type = messaging::get_many_ir_curve_bootstrap_configs_request;
    try {
        const auto parsed = ir_curve_bootstrap_config_read_body<request_type>(req.body);
        if (!parsed) {
            co_return http_response::api_error(
                http_status::bad_request, "invalid-request", "Invalid request body");
        }
        co_return ores::http::forwarding::respond(req, session, *parsed);
    } catch (const std::exception& e) {
        co_return http_response::api_error(http_status::bad_request, "invalid-request", e.what());
    }
}

boost::asio::awaitable<http_response>
ir_curve_bootstrap_config_routes::handle_add(const http_request& req, nats_client& session) {
    using request_type = messaging::put_ir_curve_bootstrap_config_request;
    try {
        auto parsed = ir_curve_bootstrap_config_read_body<request_type>(req.body);
        if (!parsed) {
            co_return http_response::api_error(
                http_status::bad_request, "invalid-request", "Invalid request body");
        }
        // The route states whether the row may exist; the body states the rest.
        parsed->change.precondition.kind = ores::utility::domain::precondition_kind::must_not_exist;
        co_return ores::http::forwarding::respond(req, session, *parsed);
    } catch (const std::exception& e) {
        co_return http_response::api_error(http_status::bad_request, "invalid-request", e.what());
    }
}

boost::asio::awaitable<http_response>
ir_curve_bootstrap_config_routes::handle_set(const http_request& req, nats_client& session) {
    using request_type = messaging::put_ir_curve_bootstrap_config_request;
    try {
        auto parsed = ir_curve_bootstrap_config_read_body<request_type>(req.body);
        if (!parsed) {
            co_return http_response::api_error(
                http_status::bad_request, "invalid-request", "Invalid request body");
        }
        // The route states whether the row may exist; the body states the rest.
        parsed->change.precondition.kind = ores::utility::domain::precondition_kind::any;
        if (const auto raw = req.get_query_param("version"); !raw.empty()) {
            parsed->change.precondition.kind =
                ores::utility::domain::precondition_kind::must_match_version;
            parsed->change.precondition.version =
                ir_curve_bootstrap_config_read_param<std::uint32_t>(raw, "version");
        }
        co_return ores::http::forwarding::respond(req, session, *parsed);
    } catch (const std::exception& e) {
        co_return http_response::api_error(http_status::bad_request, "invalid-request", e.what());
    }
}

boost::asio::awaitable<http_response>
ir_curve_bootstrap_config_routes::handle_put_many(const http_request& req, nats_client& session) {
    using request_type = messaging::put_many_ir_curve_bootstrap_configs_request;
    try {
        const auto parsed = ir_curve_bootstrap_config_read_body<request_type>(req.body);
        if (!parsed) {
            co_return http_response::api_error(
                http_status::bad_request, "invalid-request", "Invalid request body");
        }
        co_return ores::http::forwarding::respond(req, session, *parsed);
    } catch (const std::exception& e) {
        co_return http_response::api_error(http_status::bad_request, "invalid-request", e.what());
    }
}

boost::asio::awaitable<http_response>
ir_curve_bootstrap_config_routes::handle_delete(const http_request& req, nats_client& session) {
    using request_type = messaging::delete_ir_curve_bootstrap_config_request;
    try {
        request_type msg;
        msg.removal.key.id = ir_curve_bootstrap_config_read_param<boost::uuids::uuid>(
            req.get_path_param("id"), "id");
        // A delete carries no body, so its intent arrives as query parameters.
        msg.intent.reason_code = req.get_query_param("reason");
        msg.intent.commentary = req.get_query_param("commentary");
        if (msg.intent.reason_code.empty()) {
            co_return http_response::api_error(
                http_status::bad_request, "invalid-request", "reason is required");
        }
        if (msg.intent.commentary.empty()) {
            co_return http_response::api_error(
                http_status::bad_request, "invalid-request", "commentary is required");
        }
        if (const auto raw = req.get_query_param("version"); !raw.empty()) {
            msg.removal.precondition.kind =
                ores::utility::domain::precondition_kind::must_match_version;
            msg.removal.precondition.version =
                ir_curve_bootstrap_config_read_param<std::uint32_t>(raw, "version");
        }
        co_return ores::http::forwarding::respond(req, session, msg);
    } catch (const std::exception& e) {
        co_return http_response::api_error(http_status::bad_request, "invalid-request", e.what());
    }
}

boost::asio::awaitable<http_response>
ir_curve_bootstrap_config_routes::handle_delete_many(const http_request& req,
                                                     nats_client& session) {
    using request_type = messaging::delete_many_ir_curve_bootstrap_configs_request;
    try {
        const auto parsed = ir_curve_bootstrap_config_read_body<request_type>(req.body);
        if (!parsed) {
            co_return http_response::api_error(
                http_status::bad_request, "invalid-request", "Invalid request body");
        }
        co_return ores::http::forwarding::respond(req, session, *parsed);
    } catch (const std::exception& e) {
        co_return http_response::api_error(http_status::bad_request, "invalid-request", e.what());
    }
}

boost::asio::awaitable<http_response>
ir_curve_bootstrap_config_routes::handle_versions(const http_request& req, nats_client& session) {
    using request_type = messaging::list_ir_curve_bootstrap_config_versions_request;
    try {
        request_type msg;
        msg.key.id = ir_curve_bootstrap_config_read_param<boost::uuids::uuid>(
            req.get_path_param("id"), "id");
        ir_curve_bootstrap_config_apply_page(msg, req);
        co_return ores::http::forwarding::respond(req, session, msg);
    } catch (const std::exception& e) {
        co_return http_response::api_error(http_status::bad_request, "invalid-request", e.what());
    }
}

boost::asio::awaitable<http_response>
ir_curve_bootstrap_config_routes::handle_version(const http_request& req, nats_client& session) {
    using request_type = messaging::get_ir_curve_bootstrap_config_version_request;
    try {
        request_type msg;
        msg.key.ir_curve_bootstrap_config.id =
            ir_curve_bootstrap_config_read_param<boost::uuids::uuid>(req.get_path_param("id"),
                                                                     "id");
        msg.key.version = ir_curve_bootstrap_config_read_param<std::uint32_t>(
            req.get_path_param("version"), "version");
        co_return ores::http::forwarding::respond(req, session, msg);
    } catch (const std::exception& e) {
        co_return http_response::api_error(http_status::bad_request, "invalid-request", e.what());
    }
}

void ir_curve_bootstrap_config_routes::register_routes(
    std::shared_ptr<ores::http::net::router> router,
    std::shared_ptr<ores::http::openapi::endpoint_registry> registry,
    nats_client& session) {
    ORES_LOG_SEV(lg(), info) << "Registering ir_curve_bootstrap_configs routes";

    auto list_route =
        router->get("/api/v1/reference-data/ir_curve_bootstrap_configs")
            .summary("List ir curve bootstrap configs")
            .description("Forwards to the refdata.v1.ir_curve_bootstrap_configs.list operation.")
            .tags({"refdata"})
            .entity_catalogue("refdata", "ir_curve_bootstrap_configs", "list")
            .auth_required()
            .query_param("offset", "integer", "", false, "Rows to skip")
            .query_param("limit", "integer", "", false, "Rows to return")
            .query_param("sort", "string", "", false, "Column to order")
            .query_param("descending", "boolean", "", false, "Descending")
            .query_param("search", "string", "", false, "Free text the rows must match")
            .query_param(
                "f.currency_code", "string", "", false, "Rows whose currency_code is this value")
            .query_param("f.curve_family_role",
                         "string",
                         "",
                         false,
                         "Rows whose curve_family_role is this value")
            .query_param("f.funding_basis_code",
                         "string",
                         "",
                         false,
                         "Rows whose funding_basis_code is this value")
            .query_param("f.discount_curve_config_id",
                         "string",
                         "",
                         false,
                         "Rows whose discount_curve_config_id is this value")
            .query_param("f.foreign_anchor_config_id",
                         "string",
                         "",
                         false,
                         "Rows whose foreign_anchor_config_id is this value")
            .query_param("f.index_curve_config_id",
                         "string",
                         "",
                         false,
                         "Rows whose index_curve_config_id is this value")
            .query_param("f.id_one_of",
                         "string",
                         "",
                         false,
                         "Rows whose id is one of these comma-separated values")
            .query_param("f.currency_code_one_of",
                         "string",
                         "",
                         false,
                         "Rows whose currency_code is one of these comma-separated values")
            .query_param("f.curve_family_role_one_of",
                         "string",
                         "",
                         false,
                         "Rows whose curve_family_role is one of these comma-separated values")
            .query_param("f.funding_basis_code_one_of",
                         "string",
                         "",
                         false,
                         "Rows whose funding_basis_code is one of these comma-separated values")
            .query_param(
                "f.discount_curve_config_id_one_of",
                "string",
                "",
                false,
                "Rows whose discount_curve_config_id is one of these comma-separated values")
            .query_param(
                "f.foreign_anchor_config_id_one_of",
                "string",
                "",
                false,
                "Rows whose foreign_anchor_config_id is one of these comma-separated values")
            .query_param("f.index_curve_config_id_one_of",
                         "string",
                         "",
                         false,
                         "Rows whose index_curve_config_id is one of these comma-separated values")
            .response<messaging::list_ir_curve_bootstrap_configs_response>()
            .handler([&session](const http_request& req) { return handle_list(req, session); });
    const auto list_built = list_route.build();
    router->add_route(list_built);
    registry->register_route(list_built);

    auto get_route =
        router->get("/api/v1/reference-data/ir_curve_bootstrap_configs/{id}")
            .summary("Get one ir curve bootstrap config")
            .description("Forwards to the refdata.v1.ir_curve_bootstrap_configs.get operation.")
            .tags({"refdata"})
            .entity_catalogue("refdata", "ir_curve_bootstrap_configs", "get")
            .auth_required()
            .response<messaging::get_ir_curve_bootstrap_config_response>()
            .handler([&session](const http_request& req) { return handle_get(req, session); });
    const auto get_built = get_route.build();
    router->add_route(get_built);
    registry->register_route(get_built);

    auto get_many_route =
        router->post("/api/v1/reference-data/ir_curve_bootstrap_configs/get-many")
            .summary("Get many ir curve bootstrap configs")
            .description(
                "Forwards to the refdata.v1.ir_curve_bootstrap_configs.get_many operation.")
            .tags({"refdata"})
            .entity_catalogue("refdata", "ir_curve_bootstrap_configs", "get_many")
            .auth_required()
            .body<messaging::get_many_ir_curve_bootstrap_configs_request>()
            .response<messaging::get_many_ir_curve_bootstrap_configs_response>()
            .handler([&session](const http_request& req) { return handle_get_many(req, session); });
    const auto get_many_built = get_many_route.build();
    router->add_route(get_many_built);
    registry->register_route(get_many_built);

    auto add_route =
        router->post("/api/v1/reference-data/ir_curve_bootstrap_configs")
            .summary("Create one ir curve bootstrap config")
            .description("Forwards to the refdata.v1.ir_curve_bootstrap_configs.put operation.")
            .tags({"refdata"})
            .entity_catalogue("refdata", "ir_curve_bootstrap_configs", "add")
            .auth_required()
            .body<messaging::put_ir_curve_bootstrap_config_request>()
            .response<messaging::put_ir_curve_bootstrap_config_response>()
            .handler([&session](const http_request& req) { return handle_add(req, session); });
    const auto add_built = add_route.build();
    router->add_route(add_built);
    registry->register_route(add_built);

    auto set_route =
        router->put("/api/v1/reference-data/ir_curve_bootstrap_configs")
            .summary("Replace one ir curve bootstrap config")
            .description("Forwards to the refdata.v1.ir_curve_bootstrap_configs.put operation.")
            .tags({"refdata"})
            .entity_catalogue("refdata", "ir_curve_bootstrap_configs", "set")
            .auth_required()
            .query_param("version", "integer", "", false, "Version")
            .body<messaging::put_ir_curve_bootstrap_config_request>()
            .response<messaging::put_ir_curve_bootstrap_config_response>()
            .handler([&session](const http_request& req) { return handle_set(req, session); });
    const auto set_built = set_route.build();
    router->add_route(set_built);
    registry->register_route(set_built);

    auto put_many_route =
        router->post("/api/v1/reference-data/ir_curve_bootstrap_configs/put-many")
            .summary("Write many ir curve bootstrap configs")
            .description(
                "Forwards to the refdata.v1.ir_curve_bootstrap_configs.put_many operation.")
            .tags({"refdata"})
            .entity_catalogue("refdata", "ir_curve_bootstrap_configs", "put_many")
            .auth_required()
            .body<messaging::put_many_ir_curve_bootstrap_configs_request>()
            .response<messaging::put_many_ir_curve_bootstrap_configs_response>()
            .handler([&session](const http_request& req) { return handle_put_many(req, session); });
    const auto put_many_built = put_many_route.build();
    router->add_route(put_many_built);
    registry->register_route(put_many_built);

    auto delete_route =
        router->delete_("/api/v1/reference-data/ir_curve_bootstrap_configs/{id}")
            .summary("Delete one ir curve bootstrap config")
            .description("Forwards to the refdata.v1.ir_curve_bootstrap_configs.delete operation.")
            .tags({"refdata"})
            .entity_catalogue("refdata", "ir_curve_bootstrap_configs", "delete")
            .auth_required()
            .query_param("reason", "string", "", true, "Change reason code")
            .query_param("commentary", "string", "", true, "Commentary")
            .query_param("version", "integer", "", false, "Version")
            .no_body()
            .response<messaging::delete_ir_curve_bootstrap_config_response>()
            .handler([&session](const http_request& req) { return handle_delete(req, session); });
    const auto delete_built = delete_route.build();
    router->add_route(delete_built);
    registry->register_route(delete_built);

    auto delete_many_route =
        router->post("/api/v1/reference-data/ir_curve_bootstrap_configs/delete-many")
            .summary("Delete many ir curve bootstrap configs")
            .description(
                "Forwards to the refdata.v1.ir_curve_bootstrap_configs.delete_many operation.")
            .tags({"refdata"})
            .entity_catalogue("refdata", "ir_curve_bootstrap_configs", "delete_many")
            .auth_required()
            .body<messaging::delete_many_ir_curve_bootstrap_configs_request>()
            .response<messaging::delete_many_ir_curve_bootstrap_configs_response>()
            .handler(
                [&session](const http_request& req) { return handle_delete_many(req, session); });
    const auto delete_many_built = delete_many_route.build();
    router->add_route(delete_many_built);
    registry->register_route(delete_many_built);

    auto versions_route =
        router->get("/api/v1/reference-data/ir_curve_bootstrap_configs/{id}/versions")
            .summary("List the recorded versions of one ir curve bootstrap config")
            .description(
                "Forwards to the refdata.v1.ir_curve_bootstrap_configs_versions.list operation.")
            .tags({"refdata"})
            .entity_catalogue("refdata", "ir_curve_bootstrap_configs", "versions")
            .auth_required()
            .query_param("offset", "integer", "", false, "Rows to skip")
            .query_param("limit", "integer", "", false, "Rows to return")
            .query_param("sort", "string", "", false, "Column to order")
            .query_param("descending", "boolean", "", false, "Descending")
            .response<messaging::list_ir_curve_bootstrap_config_versions_response>()
            .handler([&session](const http_request& req) { return handle_versions(req, session); });
    const auto versions_built = versions_route.build();
    router->add_route(versions_built);
    registry->register_route(versions_built);

    auto version_route =
        router->get("/api/v1/reference-data/ir_curve_bootstrap_configs/{id}/versions/{version}")
            .summary("Get one recorded version of one ir curve bootstrap config")
            .description(
                "Forwards to the refdata.v1.ir_curve_bootstrap_configs_versions.get operation.")
            .tags({"refdata"})
            .entity_catalogue("refdata", "ir_curve_bootstrap_configs", "version")
            .auth_required()
            .response<messaging::get_ir_curve_bootstrap_config_version_response>()
            .handler([&session](const http_request& req) { return handle_version(req, session); });
    const auto version_built = version_route.build();
    router->add_route(version_built);
    registry->register_route(version_built);

    ORES_LOG_SEV(lg(), info) << "ir_curve_bootstrap_configs routes registered: " << 10
                             << " endpoint(s)";
}

}
