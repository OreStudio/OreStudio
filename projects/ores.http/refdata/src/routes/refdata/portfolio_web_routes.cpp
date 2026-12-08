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
 * Template: cpp_http_route_web_records.cpp.mustache
 * To modify, update the template and regenerate.
 */
#include "ores.http/routes/refdata/portfolio_web_routes.hpp"
#include "ores.http.api/net/record_routes.hpp"
#include "ores.http.nats/forwarding.hpp"
#include "ores.refdata.api/domain/portfolio_codec.hpp"
#include "ores.refdata.api/messaging/portfolio_protocol.hpp"
#include "ores.utility/codec/json_codec.hpp"
#include "ores.utility/codec/member_count.hpp"
#include "ores.utility/codec/wire_fields.hpp"
#include <boost/lexical_cast.hpp>
#include <boost/uuid/uuid_io.hpp>
#include <algorithm>
#include <cstdint>
#include <exception>
#include <optional>
#include <string>
#include <string_view>
#include <tuple>
#include <utility>
#include <vector>

namespace ores::http::routes::refdata {

using namespace logging;
using ores::http::domain::http_request;
using ores::http::domain::http_response;
using ores::http::domain::http_status;
using ores::nats::service::nats_client;
namespace messaging = ores::refdata::messaging;
namespace rr = ores::http::net::record_routes;

namespace {

/// How many rows a whole read asks for at a time.
constexpr std::uint32_t portfolio_web_page_size = 1000;

/// One row as the service sends it, with the version the screens read on every row.
std::string portfolio_web_row(const ores::refdata::domain::portfolio& row) {
    auto text = ores::utility::codec::json::write(row);
    return text;
}

std::string portfolio_web_rows(const std::vector<ores::refdata::domain::portfolio>& rows) {
    std::string out = "[";
    for (std::size_t i = 0; i < rows.size(); ++i) {
        if (i != 0)
            out += ",";
        out += portfolio_web_row(rows[i]);
    }
    return out + "]";
}

/// A page request that states no order and no filter.
messaging::list_portfolios_request portfolio_web_page(std::uint32_t offset, std::uint32_t limit) {
    messaging::list_portfolios_request msg;
    msg.offset = offset;
    msg.limit = limit;
    msg.order.field = "";
    msg.order.descending = false;
    return msg;
}

using portfolio_web_write_body = rr::write_body<messaging::portfolio_write>;
using portfolio_web_removal_body = rr::removal_body<messaging::portfolio_key>;

/**
 * @brief Why this session may not write the resource, or nothing when it may.
 *
 * A catalogue every tenant shares is written only from the system tenant, so a
 * tenant's write would not change every tenant's rows.
 */
std::optional<std::string> portfolio_web_read_only_for([[maybe_unused]] const http_request& req) {
    return std::string("");
}

/// Refuse a write this session may not make.
void portfolio_web_require_writable(const http_request& req) {
    if (const auto because = portfolio_web_read_only_for(req))
        rr::refuse(http_status::forbidden,
                   "forbidden",
                   std::string("portfolios is read only here.") +
                       (because->empty() ? "" : " " + *because));
}

/// The body with the model's default for each write member it leaves out.
std::string portfolio_web_with_defaults(const std::string& body) {
    return rr::with_write_defaults(body,
                                   {
                                       rr::write_default{"purpose_type", R"json("Risk")json"},
                                       rr::write_default{"is_virtual", R"json(false)json"},
                                       rr::write_default{"status", R"json("Active")json"},
                                   });
}

}

std::string portfolio_web_routes::catalogue_entry(const http_request& req) {
    const auto because = portfolio_web_read_only_for(req);
    return std::string(
               R"json({"key":"portfolios","entityType":"ores.refdata.portfolio","keyFields":["id"],"versioned":true,"writable":)json") +
           (because ? "false" : "true") +
           R"json(,"search":true,"sortable":["name","status"],"events":{"component":"refdata","entity":"portfolios"},"writePermission":"refdata::portfolios:write","deletePermission":"refdata::portfolios:delete"})json";
}

/// The order, the search and the filters a query states, on a page request.
///
/// A whole read takes the same query a paged one takes: a screen that searches a
/// list it holds whole reads the rows that match, not the list.
messaging::list_portfolios_request portfolio_web_query(messaging::list_portfolios_request msg,
                                                       const http_request& req) {
    const std::string page_sentence = "A page names an offset and a limit of 1 to 1000.";
    const auto sort = req.get_query_param("sort");
    if (!sort.empty()) {
        constexpr std::string_view sortable[] = {"name", "status", ""};
        if (std::find(std::begin(sortable), std::end(sortable) - 1, sort) == std::end(sortable) - 1)
            rr::invalid("portfolios cannot be ordered by " + sort + ".");
        msg.order.field = sort;
    }
    const auto descending = req.get_query_param("descending");
    if (!descending.empty() && descending != "true" && descending != "false")
        rr::invalid(page_sentence);
    msg.order.descending = descending == "true";

    const auto search = req.get_query_param("search");
    if (!search.empty()) {
        msg.filter = messaging::portfolios_filter{};
        msg.filter->search = search;
    }

    for (const auto& [name, value] : req.query_params) {
        if (!name.starts_with("f."))
            continue;
        const auto member = name.substr(2);
        constexpr std::string_view filters[] = {"sandbox_id", "status", ""};
        if (std::find(std::begin(filters), std::end(filters) - 1, member) == std::end(filters) - 1)
            rr::invalid("portfolios cannot be filtered by " + member + ".");
    }
    if (const auto raw = req.get_query_param("f.sandbox_id"); !raw.empty()) {
        if (!msg.filter)
            msg.filter = messaging::portfolios_filter{};
        msg.filter->sandbox_id = rr::read<boost::uuids::uuid>(raw, "f.sandbox_id");
    }
    if (const auto raw = req.get_query_param("f.status"); !raw.empty()) {
        if (!msg.filter)
            msg.filter = messaging::portfolios_filter{};
        msg.filter->status = rr::read<std::string>(raw, "f.status");
    }
    return msg;
}

boost::asio::awaitable<http_response> portfolio_web_routes::handle_list(const http_request& req,
                                                                        nats_client& session) {
    try {
        if (req.query_params.find("limit") == req.query_params.end()) {
            std::vector<ores::refdata::domain::portfolio> rows;
            // A service may cap a page below the size asked for, so the read
            // advances by the rows that arrived and ends on an empty page, or on
            // a short one once it holds the total.
            for (std::uint32_t offset = 0;;) {
                const auto reply = ores::http::forwarding::forward(
                    req,
                    session,
                    portfolio_web_query(portfolio_web_page(offset, portfolio_web_page_size), req));
                rr::require_ok(reply.result);
                const auto& got = reply.portfolios;
                rows.insert(rows.end(), got.begin(), got.end());
                offset += static_cast<std::uint32_t>(got.size());
                if (got.empty() ||
                    (got.size() < portfolio_web_page_size && rows.size() >= reply.total))
                    break;
            }
            co_return http_response::json("{\"rows\":" + portfolio_web_rows(rows) + "}");
        }

        const std::string page_sentence = "A page names an offset and a limit of 1 to 1000.";
        const auto raw_offset = req.get_query_param("offset");
        std::uint32_t offset = 0;
        std::uint32_t limit = 0;
        try {
            offset = raw_offset.empty() ? 0 : boost::lexical_cast<std::uint32_t>(raw_offset);
            limit = boost::lexical_cast<std::uint32_t>(req.get_query_param("limit"));
        } catch (const std::exception&) {
            rr::invalid(page_sentence);
        }
        if (limit < 1 || limit > 1000)
            rr::invalid(page_sentence);

        const auto msg = portfolio_web_query(portfolio_web_page(offset, limit), req);

        const auto reply = ores::http::forwarding::forward(req, session, msg);
        rr::require_ok(reply.result);
        co_return http_response::json("{\"rows\":" + portfolio_web_rows(reply.portfolios) +
                                      ",\"total\":" + std::to_string(reply.total) + "}");
    } catch (const rr::refusal& refusal) {
        co_return rr::answer(refusal);
    } catch (const std::exception& e) {
        ORES_LOG_SEV(lg(), error) << e.what();
        co_return http_response::api_error(
            http_status::bad_gateway, "internal", std::string(rr::unanswered));
    }
}

boost::asio::awaitable<http_response> portfolio_web_routes::handle_key(const http_request& req,
                                                                       nats_client& session) {
    try {
        const auto key = rr::code(req.get_path_param("key"),
                                  "A record is named by a code of 1 to 100 characters.");
        auto msg = portfolio_web_page(0, 1);
        msg.filter = messaging::portfolios_filter{};
        msg.filter->id_one_of =
            std::vector<boost::uuids::uuid>{rr::read<boost::uuids::uuid>(key, "key")};
        const auto reply = ores::http::forwarding::forward(req, session, msg);
        rr::require_ok(reply.result);
        if (reply.portfolios.empty())
            rr::refuse(
                http_status::not_found, "not-found", "There is no portfolios record " + key + ".");
        co_return http_response::json("{\"row\":" + portfolio_web_row(reply.portfolios.front()) +
                                      "}");
    } catch (const rr::refusal& refusal) {
        co_return rr::answer(refusal);
    } catch (const std::exception& e) {
        ORES_LOG_SEV(lg(), error) << e.what();
        co_return http_response::api_error(
            http_status::bad_gateway, "internal", std::string(rr::unanswered));
    }
}

boost::asio::awaitable<http_response> portfolio_web_routes::handle_by(const http_request& req,
                                                                      nats_client& session) {
    try {
        const auto parent = rr::code(req.get_path_param("parent"),
                                     "A parent is named by a code of 1 to 100 characters.");
        std::vector<ores::refdata::domain::portfolio> rows;
        for (std::uint32_t offset = 0;;) {
            messaging::list_by_sandbox_id_portfolios_request msg;
            msg.sandbox_id = rr::read<boost::uuids::uuid>(parent, "parent");
            msg.scope = ores::utility::domain::scope::direct;
            msg.offset = offset;
            msg.limit = portfolio_web_page_size;
            msg.order.field = "";
            msg.order.descending = false;
            const auto reply = ores::http::forwarding::forward(req, session, msg);
            rr::require_ok(reply.result);
            const auto& got = reply.portfolios;
            rows.insert(rows.end(), got.begin(), got.end());
            offset += static_cast<std::uint32_t>(got.size());
            if (got.empty() || (got.size() < portfolio_web_page_size && rows.size() >= reply.total))
                break;
        }
        co_return http_response::json("{\"rows\":" + portfolio_web_rows(rows) + "}");
    } catch (const rr::refusal& refusal) {
        co_return rr::answer(refusal);
    } catch (const std::exception& e) {
        ORES_LOG_SEV(lg(), error) << e.what();
        co_return http_response::api_error(
            http_status::bad_gateway, "internal", std::string(rr::unanswered));
    }
}

boost::asio::awaitable<http_response> portfolio_web_routes::handle_put(const http_request& req,
                                                                       nats_client& session) {
    try {
        portfolio_web_require_writable(req);
        const auto body =
            rr::read_body<portfolio_web_write_body>(portfolio_web_with_defaults(req.body));
        if (!body || !rr::has_reason(body->reasonCode) || body->commentary.size() > 2000)
            rr::invalid("A write needs the row, the version it was read at, and a reason.");
        messaging::put_portfolio_request msg;
        msg.change.write = body->write;
        msg.change.precondition.kind =
            body->version ? ores::utility::domain::precondition_kind::must_match_version :
                            ores::utility::domain::precondition_kind::must_not_exist;
        msg.change.precondition.version = body->version;
        msg.intent.reason_code = body->reasonCode;
        msg.intent.commentary = body->commentary;
        const auto reply = ores::http::forwarding::forward(req, session, msg);
        rr::require_ok(reply.result);
        co_return rr::no_content();
    } catch (const rr::refusal& refusal) {
        co_return rr::answer(refusal);
    } catch (const std::exception& e) {
        ORES_LOG_SEV(lg(), error) << e.what();
        co_return http_response::api_error(
            http_status::bad_gateway, "internal", std::string(rr::unanswered));
    }
}

boost::asio::awaitable<http_response> portfolio_web_routes::handle_delete(const http_request& req,
                                                                          nats_client& session) {
    try {
        portfolio_web_require_writable(req);
        const auto body = rr::read_body<portfolio_web_removal_body>(req.body);
        if (!body || !rr::has_reason(body->reasonCode) || body->commentary.size() > 2000)
            rr::invalid("A removal names the row by id, and a reason.");
        messaging::delete_portfolio_request msg;
        msg.removal.key = body->key;
        msg.removal.precondition.kind =
            body->version ? ores::utility::domain::precondition_kind::must_match_version :
                            ores::utility::domain::precondition_kind::any;
        msg.removal.precondition.version = body->version;
        msg.intent.reason_code = body->reasonCode;
        msg.intent.commentary = body->commentary;
        const auto reply = ores::http::forwarding::forward(req, session, msg);
        rr::require_ok(reply.result);
        co_return rr::no_content();
    } catch (const rr::refusal& refusal) {
        co_return rr::answer(refusal);
    } catch (const std::exception& e) {
        ORES_LOG_SEV(lg(), error) << e.what();
        co_return http_response::api_error(
            http_status::bad_gateway, "internal", std::string(rr::unanswered));
    }
}

void portfolio_web_routes::register_routes(
    std::shared_ptr<ores::http::net::router> router,
    std::shared_ptr<ores::http::openapi::endpoint_registry> registry,
    nats_client& session) {
    ORES_LOG_SEV(lg(), info) << "Registering portfolios record routes";

    auto list_route =
        router->get("/api/refdata/portfolios")
            .summary("List portfolios for a screen")
            .description("One page with its total, or every row when no limit is named.")
            .tags({"refdata"})
            .entity_catalogue("refdata", "portfolio", "screen_list")
            .auth_required()
            .handler([&session](const http_request& req) { return handle_list(req, session); });
    const auto list_built = list_route.build();
    router->add_route(list_built);
    registry->register_route(list_built);

    auto key_route =
        router->get("/api/refdata/portfolios/key/{key}")
            .summary("Read one portfolios record for a screen")
            .description("One row, named by its key.")
            .tags({"refdata"})
            .entity_catalogue("refdata", "portfolio", "screen_get")
            .auth_required()
            .handler([&session](const http_request& req) { return handle_key(req, session); });
    const auto key_built = key_route.build();
    router->add_route(key_built);
    registry->register_route(key_built);

    auto by_route =
        router->get("/api/refdata/portfolios/by/{parent}")
            .summary("List one parent's portfolios for a screen")
            .description("Every row of one parent.")
            .tags({"refdata"})
            .entity_catalogue("refdata", "portfolio", "screen_list_by")
            .auth_required()
            .handler([&session](const http_request& req) { return handle_by(req, session); });
    const auto by_built = by_route.build();
    router->add_route(by_built);
    registry->register_route(by_built);

    auto put_route =
        router->put("/api/refdata/portfolios")
            .summary("Write one portfolios record for a screen")
            .description("A new row with no version, else a correction of the version read.")
            .tags({"refdata"})
            .entity_catalogue("refdata", "portfolio", "screen_put")
            .body<portfolio_web_write_body>()
            .auth_required()
            .handler([&session](const http_request& req) { return handle_put(req, session); });
    const auto put_built = put_route.build();
    router->add_route(put_built);
    registry->register_route(put_built);

    auto remove_route =
        router->delete_("/api/refdata/portfolios")
            .summary("Remove one portfolios record for a screen")
            .description("Removes the row the body's key names.")
            .tags({"refdata"})
            .entity_catalogue("refdata", "portfolio", "screen_delete")
            .body<portfolio_web_removal_body>()
            .auth_required()
            .handler([&session](const http_request& req) { return handle_delete(req, session); });
    const auto remove_built = remove_route.build();
    router->add_route(remove_built);
    registry->register_route(remove_built);
}

}
