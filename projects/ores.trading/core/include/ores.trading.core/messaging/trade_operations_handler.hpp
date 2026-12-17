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
#ifndef ORES_TRADING_CORE_MESSAGING_TRADE_OPERATIONS_HANDLER_HPP
#define ORES_TRADING_CORE_MESSAGING_TRADE_OPERATIONS_HANDLER_HPP

#include "ores.database/domain/context.hpp"
#include "ores.logging/logger.hpp"
#include "ores.nats/domain/headers.hpp"
#include "ores.nats/domain/message.hpp"
#include "ores.nats/service/client.hpp"
#include "ores.nats/service/nats_client.hpp"
#include "ores.security/jwt/jwt_authenticator.hpp"
#include "ores.service/messaging/handler_helpers.hpp"
#include "ores.service/service/request_context.hpp"
#include "ores.storage.core/net/storage_transfer.hpp"
#include "ores.trading.api/domain/origin.hpp"
#include "ores.trading.api/messaging/script_library_operation_protocol.hpp"
#include "ores.trading.api/messaging/trade_operations_protocol.hpp"
#include "ores.trading.core/repository/market_reference_repository.hpp"
#include "ores.trading.core/repository/script_library_version_repository.hpp"
#include "ores.trading.core/service/script_publish_service.hpp"
#include "ores.trading.core/service/script_validation_service.hpp"
#include "ores.trading.core/service/trade_export_service.hpp"
#include "ores.trading.core/service/trade_operations_service.hpp"
#include "ores.utility/codec/wire_traits_fwd.hpp"
#include <boost/uuid/uuid_io.hpp>
#include <cstdint>
#include <optional>
#include <set>
#include <string>

namespace ores::trading::messaging {

namespace {
inline auto& trade_operations_handler_lg() {
    static auto instance =
        ores::logging::make_logger("ores.trading.messaging.trade_operations_handler");
    return instance;
}
} // namespace

/**
 * @brief Hand-written NATS handler for the trade operations.
 *
 * Lives outside the generated handlers because booking a trade writes the
 * anchor and its components together, and an export reads them together,
 * which no entity verb does. The service decides the outcome; the handler
 * proves the request, checks the permission, and replies.
 */
class trade_operations_handler {
public:
    trade_operations_handler(ores::nats::service::client& nats,
                             const service::book_rules_port& books,
                             const ores::database::context& ctx,
                             std::optional<ores::security::jwt::jwt_authenticator> verifier,
                             std::string http_base_url = {})
        : nats_(nats)
        , books_(books)
        , ctx_(ctx)
        , verifier_(verifier)
        , http_base_url_(http_base_url) {}

    /**
     * @brief Serves trading.v1.ops.book_trade.
     */
    void book_trade(ores::nats::message msg) {
        using ores::service::messaging::decode;
        using ores::service::messaging::error_reply;
        using ores::service::messaging::has_permission;
        using ores::service::messaging::reply;
        using namespace ores::logging;

        ORES_LOG_SEV(trade_operations_handler_lg(), debug) << "Handling " << msg.subject;
        auto req_ctx_expected = ores::service::service::make_request_context(ctx_, msg, verifier_);
        if (!req_ctx_expected) {
            error_reply(nats_, msg, req_ctx_expected.error());
            return;
        }
        const auto& req_ctx = *req_ctx_expected;
        if (!has_permission(req_ctx, "trading::trades:write")) {
            error_reply(nats_, msg, ores::service::error_code::forbidden);
            return;
        }
        auto req = decode<book_trade_request>(msg);
        if (!req) {
            ORES_LOG_SEV(trade_operations_handler_lg(), warn)
                << "Failed to decode: " << msg.subject;
            error_reply(nats_, msg, ores::service::error_code::bad_request);
            return;
        }
        /*
         * A service origin is a claim that the generator or the import wrote
         * the trade, so it needs the permission only they hold. The ordinary
         * trade permission is not enough: anyone who books at all holds it.
         */
        if ((req->anchor.origin == ores::trading::domain::origin::synthetic ||
             req->anchor.origin == ores::trading::domain::origin::ore_import) &&
            !has_permission(req_ctx, "trading::trades:write_service_origin")) {
            error_reply(nats_, msg, ores::service::error_code::forbidden);
            return;
        }
        service::trade_operations_service svc(req_ctx, books_);
        try {
            reply(nats_, msg, svc.book_trade(*req, ores::nats::service::extract_bearer(msg)));
        } catch (const std::exception& e) {
            // The service reports a conflict in the response; an exception is
            // the store refusing the write, such as a check the trade fails.
            ORES_LOG_SEV(trade_operations_handler_lg(), error)
                << msg.subject << " failed: " << e.what();
            book_trade_response failure;
            failure.result.outcome = ores::utility::domain::outcome::failed;
            failure.result.code = "internal_error";
            failure.result.message = e.what();
            reply(nats_, msg, failure);
        }
    }

    /**
     * @brief Serves trading.v1.ops.book_product.
     */
    void book_product(ores::nats::message msg) {
        using ores::service::messaging::decode;
        using ores::service::messaging::error_reply;
        using ores::service::messaging::has_permission;
        using ores::service::messaging::reply;
        using namespace ores::logging;

        ORES_LOG_SEV(trade_operations_handler_lg(), debug) << "Handling " << msg.subject;
        auto req_ctx_expected = ores::service::service::make_request_context(ctx_, msg, verifier_);
        if (!req_ctx_expected) {
            error_reply(nats_, msg, req_ctx_expected.error());
            return;
        }
        const auto& req_ctx = *req_ctx_expected;
        if (!has_permission(req_ctx, "trading::trades:write")) {
            error_reply(nats_, msg, ores::service::error_code::forbidden);
            return;
        }
        auto req = decode<book_product_request>(msg);
        if (!req) {
            error_reply(nats_, msg, ores::service::error_code::bad_request);
            return;
        }
        if ((req->anchor.origin == ores::trading::domain::origin::synthetic ||
             req->anchor.origin == ores::trading::domain::origin::ore_import) &&
            !has_permission(req_ctx, "trading::trades:write_service_origin")) {
            error_reply(nats_, msg, ores::service::error_code::forbidden);
            return;
        }
        service::trade_operations_service svc(req_ctx, books_);
        try {
            reply(nats_, msg, svc.book_product(*req, ores::nats::service::extract_bearer(msg)));
        } catch (const std::exception& e) {
            ORES_LOG_SEV(trade_operations_handler_lg(), error)
                << msg.subject << " failed: " << e.what();
            book_product_response failure;
            failure.result.outcome = ores::utility::domain::outcome::failed;
            failure.result.code = "internal_error";
            failure.result.message = "The trading service could not book the product; it logged "
                                     "the reason.";
            reply(nats_, msg, failure);
        }
    }

    /**
     * @brief Serves trading.v1.ops.book_scripted.
     *
     * A library script is booked by whoever may book trades; an inline script
     * runs code the library never reviewed, so it also needs the permission to
     * write scripts.
     */
    void book_scripted(ores::nats::message msg) {
        using ores::service::messaging::decode;
        using ores::service::messaging::error_reply;
        using ores::service::messaging::has_permission;
        using ores::service::messaging::reply;
        using namespace ores::logging;

        ORES_LOG_SEV(trade_operations_handler_lg(), debug) << "Handling " << msg.subject;
        auto req_ctx_expected = ores::service::service::make_request_context(ctx_, msg, verifier_);
        if (!req_ctx_expected) {
            error_reply(nats_, msg, req_ctx_expected.error());
            return;
        }
        const auto& req_ctx = *req_ctx_expected;
        if (!has_permission(req_ctx, "trading::trades:write")) {
            error_reply(nats_, msg, ores::service::error_code::forbidden);
            return;
        }
        auto req = decode<book_scripted_request>(msg);
        if (!req) {
            error_reply(nats_, msg, ores::service::error_code::bad_request);
            return;
        }
        if (!req->code.empty() && !has_permission(req_ctx, "trading::scripts:write")) {
            error_reply(nats_, msg, ores::service::error_code::forbidden);
            return;
        }
        if ((req->anchor.origin == ores::trading::domain::origin::synthetic ||
             req->anchor.origin == ores::trading::domain::origin::ore_import) &&
            !has_permission(req_ctx, "trading::trades:write_service_origin")) {
            error_reply(nats_, msg, ores::service::error_code::forbidden);
            return;
        }
        service::trade_operations_service svc(req_ctx, books_);
        try {
            reply(nats_, msg, svc.book_scripted(*req, ores::nats::service::extract_bearer(msg)));
        } catch (const std::exception& e) {
            ORES_LOG_SEV(trade_operations_handler_lg(), error)
                << msg.subject << " failed: " << e.what();
            book_scripted_response failure;
            failure.result.outcome = ores::utility::domain::outcome::failed;
            failure.result.code = "internal_error";
            failure.result.message = "The trading service could not book the scripted trade; "
                                     "it logged the reason.";
            reply(nats_, msg, failure);
        }
    }

    /**
     * @brief Serves trading.v1.ops.execute_trade.
     */
    void execute_trade(ores::nats::message msg) {
        using ores::service::messaging::decode;
        using ores::service::messaging::error_reply;
        using ores::service::messaging::has_permission;
        using ores::service::messaging::reply;
        using namespace ores::logging;

        ORES_LOG_SEV(trade_operations_handler_lg(), debug) << "Handling " << msg.subject;
        auto req_ctx_expected = ores::service::service::make_request_context(ctx_, msg, verifier_);
        if (!req_ctx_expected) {
            error_reply(nats_, msg, req_ctx_expected.error());
            return;
        }
        const auto& req_ctx = *req_ctx_expected;
        if (!has_permission(req_ctx, "trading::trades:write")) {
            error_reply(nats_, msg, ores::service::error_code::forbidden);
            return;
        }
        auto req = decode<execute_trade_request>(msg);
        if (!req) {
            ORES_LOG_SEV(trade_operations_handler_lg(), warn)
                << "Failed to decode: " << msg.subject;
            error_reply(nats_, msg, ores::service::error_code::bad_request);
            return;
        }
        service::trade_operations_service svc(req_ctx, books_);
        try {
            reply(nats_, msg, svc.execute_trade(*req));
        } catch (const std::exception& e) {
            // A transition the store refuses is the exception here: the machine
            // checks the activity against the state it finds.
            ORES_LOG_SEV(trade_operations_handler_lg(), error)
                << msg.subject << " failed: " << e.what();
            execute_trade_response failure;
            failure.result.outcome = ores::utility::domain::outcome::failed;
            failure.result.code = "internal_error";
            failure.result.message = e.what();
            reply(nats_, msg, failure);
        }
    }

    /**
     * @brief Serves trading.v1.ops.complete_structure.
     */
    void complete_structure(ores::nats::message msg) {
        using ores::service::messaging::decode;
        using ores::service::messaging::error_reply;
        using ores::service::messaging::has_permission;
        using ores::service::messaging::reply;
        using namespace ores::logging;

        ORES_LOG_SEV(trade_operations_handler_lg(), debug) << "Handling " << msg.subject;
        auto req_ctx_expected = ores::service::service::make_request_context(ctx_, msg, verifier_);
        if (!req_ctx_expected) {
            error_reply(nats_, msg, req_ctx_expected.error());
            return;
        }
        const auto& req_ctx = *req_ctx_expected;
        // Grouping trades and taking them live are both writes to the trade.
        if (!has_permission(req_ctx, "trading::trades:write")) {
            error_reply(nats_, msg, ores::service::error_code::forbidden);
            return;
        }
        auto req = decode<complete_structure_request>(msg);
        if (!req) {
            ORES_LOG_SEV(trade_operations_handler_lg(), warn)
                << "Failed to decode: " << msg.subject;
            error_reply(nats_, msg, ores::service::error_code::bad_request);
            return;
        }
        service::trade_operations_service svc(req_ctx, books_);
        try {
            reply(nats_, msg, svc.complete_structure(*req));
        } catch (const std::exception& e) {
            ORES_LOG_SEV(trade_operations_handler_lg(), error)
                << msg.subject << " failed: " << e.what();
            complete_structure_response failure;
            failure.result.outcome = ores::utility::domain::outcome::failed;
            failure.result.code = "internal_error";
            failure.result.message = e.what();
            reply(nats_, msg, failure);
        }
    }

    /**
     * @brief Serves trading.v1.ops.put_bond_issue_composite.
     */
    void put_bond_issue_composite(ores::nats::message msg) {
        using ores::service::messaging::decode;
        using ores::service::messaging::error_reply;
        using ores::service::messaging::has_permission;
        using ores::service::messaging::reply;
        using namespace ores::logging;

        ORES_LOG_SEV(trade_operations_handler_lg(), debug) << "Handling " << msg.subject;
        auto req_ctx_expected = ores::service::service::make_request_context(ctx_, msg, verifier_);
        if (!req_ctx_expected) {
            error_reply(nats_, msg, req_ctx_expected.error());
            return;
        }
        const auto& req_ctx = *req_ctx_expected;
        if (!has_permission(req_ctx, "trading::bond_issues:write")) {
            error_reply(nats_, msg, ores::service::error_code::forbidden);
            return;
        }
        auto req = decode<put_bond_issue_composite_request>(msg);
        if (!req) {
            ORES_LOG_SEV(trade_operations_handler_lg(), warn)
                << "Failed to decode: " << msg.subject;
            error_reply(nats_, msg, ores::service::error_code::bad_request);
            return;
        }
        service::trade_operations_service svc(req_ctx, books_);
        try {
            reply(nats_, msg, svc.put_bond_issue_composite(*req));
        } catch (const std::exception& e) {
            ORES_LOG_SEV(trade_operations_handler_lg(), error)
                << msg.subject << " failed: " << e.what();
            put_bond_issue_composite_response failure;
            failure.result.outcome = ores::utility::domain::outcome::failed;
            failure.result.code = "internal_error";
            failure.result.message = e.what();
            reply(nats_, msg, failure);
        }
    }

    /**
     * @brief Serves trading.v1.ops.resolve_market_data_requirements.
     */
    void resolve_market_data_requirements(ores::nats::message msg) {
        using ores::service::messaging::decode;
        using ores::service::messaging::error_reply;
        using ores::service::messaging::reply;
        using namespace ores::logging;

        ORES_LOG_SEV(trade_operations_handler_lg(), debug) << "Handling " << msg.subject;
        auto ctx_expected = ores::service::service::make_request_context(ctx_, msg, verifier_);
        if (!ctx_expected) {
            error_reply(nats_, msg, ctx_expected.error());
            return;
        }
        if (!ores::service::messaging::has_permission(*ctx_expected, "trading::trades:read")) {
            error_reply(nats_, msg, ores::service::error_code::forbidden);
            return;
        }
        resolve_market_data_requirements_response resp;
        try {
            if (auto req = decode<resolve_market_data_requirements_request>(msg)) {
                const auto per_trade = repository::market_reference_repository{}.read_by_trade(
                    *ctx_expected, req->trade_ids, req->as_of);
                /*
                 * The union is stated from the per-trade answer, so the two cannot disagree
                 * about which addresses the set needs.
                 */
                std::set<std::string> union_addresses;
                for (const auto& trade : per_trade) {
                    for (const auto& uri : trade.oresmd_uris)
                        union_addresses.insert(uri);
                    resp.trade_requirements.push_back(
                        {.trade_id = trade.trade_id, .oresmd_uris = trade.oresmd_uris});
                }
                resp.requirements.assign(union_addresses.begin(), union_addresses.end());
                resp.success = true;
                resp.message = "Resolved " + std::to_string(resp.requirements.size()) +
                               " requirement(s) from " +
                               std::to_string(resp.trade_requirements.size()) + " trade(s).";
            } else {
                resp.message = "Invalid resolve_market_data_requirements_request.";
            }
        } catch (const std::exception& e) {
            ORES_LOG_SEV(trade_operations_handler_lg(), error)
                << msg.subject << " failed: " << e.what();
            resp.success = false;
            resp.message = e.what();
        }
        reply(nats_, msg, resp);
    }

    /**
     * @brief Serves trading.v1.ops.export_script_library.
     */
    void export_script_library(ores::nats::message msg) {
        using ores::service::messaging::decode;
        using ores::service::messaging::error_reply;
        using ores::service::messaging::reply;
        using namespace ores::logging;

        ORES_LOG_SEV(trade_operations_handler_lg(), debug) << "Handling " << msg.subject;
        auto ctx_expected = ores::service::service::make_request_context(ctx_, msg, verifier_);
        if (!ctx_expected) {
            error_reply(nats_, msg, ctx_expected.error());
            return;
        }
        // The script a trade runs is part of the trade, so a reader of trades
        // reads the versions its trades name.
        if (!ores::service::messaging::has_permission(*ctx_expected, "trading::trades:read")) {
            error_reply(nats_, msg, ores::service::error_code::forbidden);
            return;
        }
        export_script_library_response resp;
        try {
            if (auto req = decode<export_script_library_request>(msg)) {
                repository::script_library_version_repository{}.read(
                    *ctx_expected, req->pins, resp);
                resp.success = true;
                resp.message = "Read " + std::to_string(resp.scripts.size()) +
                               " script version(s); " + std::to_string(resp.missing.size()) +
                               " not held.";
            } else {
                resp.message = "Invalid export_script_library_request.";
            }
        } catch (const std::exception& e) {
            ORES_LOG_SEV(trade_operations_handler_lg(), error)
                << msg.subject << " failed: " << e.what();
            resp.success = false;
            resp.message = e.what();
        }
        reply(nats_, msg, resp);
    }

    /**
     * @brief Serves trading.v1.ops.publish_script.
     */
    void publish_script(ores::nats::message msg) {
        using ores::service::messaging::decode;
        using ores::service::messaging::error_reply;
        using ores::service::messaging::reply;
        using namespace ores::logging;

        ORES_LOG_SEV(trade_operations_handler_lg(), debug) << "Handling " << msg.subject;
        auto ctx_expected = ores::service::service::make_request_context(ctx_, msg, verifier_);
        if (!ctx_expected) {
            error_reply(nats_, msg, ctx_expected.error());
            return;
        }
        if (!ores::service::messaging::has_permission(*ctx_expected, "trading::scripts:write")) {
            error_reply(nats_, msg, ores::service::error_code::forbidden);
            return;
        }
        publish_script_response resp;
        try {
            if (auto req = decode<publish_script_request>(msg))
                resp = service::script_publish_service(*ctx_expected).publish(*req);
            else
                resp.message = "Invalid publish_script_request.";
        } catch (const std::exception& e) {
            ORES_LOG_SEV(trade_operations_handler_lg(), error)
                << msg.subject << " failed: " << e.what();
            resp.success = false;
            resp.message = e.what();
        }
        reply(nats_, msg, resp);
    }

    /**
     * @brief Serves trading.v1.ops.validate_script.
     *
     * Validates a library script by name and version, as the caller's tenant
     * resolves the name, or an inline script, against the variables a trade
     * states, and books nothing.
     */
    void validate_script(ores::nats::message msg) {
        using ores::service::messaging::decode;
        using ores::service::messaging::error_reply;
        using ores::service::messaging::reply;
        using namespace ores::logging;

        ORES_LOG_SEV(trade_operations_handler_lg(), debug) << "Handling " << msg.subject;
        auto ctx_expected = ores::service::service::make_request_context(ctx_, msg, verifier_);
        if (!ctx_expected) {
            error_reply(nats_, msg, ctx_expected.error());
            return;
        }
        if (!ores::service::messaging::has_permission(*ctx_expected, "trading::scripts:read")) {
            error_reply(nats_, msg, ores::service::error_code::forbidden);
            return;
        }
        validate_script_response resp;
        try {
            if (auto req = decode<validate_script_request>(msg)) {
                const auto& variables = req->variables;
                if (req->script_name.empty()) {
                    const std::vector<service::script_text> inline_script{
                        {.purpose = "default", .code = req->code}};
                    resp = service::validate_script(inline_script, variables);
                } else if (const auto variants = service::library_variants(
                               *ctx_expected, req->script_name, req->script_version)) {
                    resp = service::validate_script(*variants, variables);
                } else {
                    resp.code = "script_not_found";
                    resp.message = "No library script " + req->script_name +
                                   (req->script_version == 0 ?
                                        std::string{} :
                                        " at version " + std::to_string(req->script_version)) +
                                   " is held.";
                }
            } else {
                resp.code = "request_invalid";
                resp.message = "Invalid validate_script_request.";
            }
        } catch (const std::exception& e) {
            ORES_LOG_SEV(trade_operations_handler_lg(), error)
                << msg.subject << " failed: " << e.what();
            resp.success = false;
            resp.code = "internal";
            resp.message =
                "The trading service could not validate the script; it logged the reason.";
        }
        reply(nats_, msg, resp);
    }

    /**
     * @brief Serves trading.v1.ops.export_portfolio.
     */
    void export_portfolio(ores::nats::message msg) {
        using ores::service::messaging::decode;
        using ores::service::messaging::error_reply;
        using ores::service::messaging::reply;
        using namespace ores::logging;

        ORES_LOG_SEV(trade_operations_handler_lg(), debug) << "Handling " << msg.subject;
        auto ctx_expected = ores::service::service::make_request_context(ctx_, msg, verifier_);
        if (!ctx_expected) {
            error_reply(nats_, msg, ctx_expected.error());
            return;
        }
        if (!ores::service::messaging::has_permission(*ctx_expected, "trading::trades:read")) {
            error_reply(nats_, msg, ores::service::error_code::forbidden);
            return;
        }
        export_portfolio_response resp;
        try {
            if (auto req = decode<export_portfolio_request>(msg)) {
                service::trade_export_service svc(*ctx_expected);
                resp.items = svc.export_node(req->node_id,
                                             static_cast<std::uint32_t>(req->offset),
                                             static_cast<std::uint32_t>(req->limit),
                                             resp.instruments);
                resp.success = true;
            } else {
                resp.message = "Invalid export_portfolio_request.";
            }
        } catch (const std::exception& e) {
            ORES_LOG_SEV(trade_operations_handler_lg(), error)
                << msg.subject << " failed: " << e.what();
            resp.success = false;
            resp.message = e.what();
        }
        reply(nats_, msg, resp);
    }

    /**
     * @brief Serves trading.v1.ops.get_trade_instruments.
     */
    void get_trade_instruments(ores::nats::message msg) {
        using ores::service::messaging::decode;
        using ores::service::messaging::error_reply;
        using ores::service::messaging::reply;
        using namespace ores::logging;

        ORES_LOG_SEV(trade_operations_handler_lg(), debug) << "Handling " << msg.subject;
        auto ctx_expected = ores::service::service::make_request_context(ctx_, msg, verifier_);
        if (!ctx_expected) {
            error_reply(nats_, msg, ctx_expected.error());
            return;
        }
        if (!ores::service::messaging::has_permission(*ctx_expected, "trading::trades:read")) {
            error_reply(nats_, msg, ores::service::error_code::forbidden);
            return;
        }
        get_trade_instruments_response resp;
        try {
            if (auto req = decode<get_trade_instruments_request>(msg)) {
                service::trade_export_service svc(*ctx_expected);
                resp.instruments = svc.instruments_of(req->trade_ids);
                resp.success = true;
            } else {
                resp.message = "Invalid get_trade_instruments_request.";
            }
        } catch (const std::exception& e) {
            ORES_LOG_SEV(trade_operations_handler_lg(), error)
                << msg.subject << " failed: " << e.what();
            resp.success = false;
            resp.message = e.what();
        }
        reply(nats_, msg, resp);
    }

    /**
     * @brief Serves trading.v1.ops.export_trades_to_storage.
     */
    void export_trades_to_storage(ores::nats::message msg) {
        using ores::service::messaging::decode;
        using ores::service::messaging::error_reply;
        using ores::service::messaging::reply;
        using namespace ores::logging;

        ORES_LOG_SEV(trade_operations_handler_lg(), debug) << "Handling " << msg.subject;
        auto ctx_expected = ores::service::service::make_request_context(ctx_, msg, verifier_);
        if (!ctx_expected) {
            error_reply(nats_, msg, ctx_expected.error());
            return;
        }
        if (!ores::service::messaging::has_permission(*ctx_expected, "trading::trades:read")) {
            error_reply(nats_, msg, ores::service::error_code::forbidden);
            return;
        }
        export_trades_to_storage_response resp;
        try {
            auto req = decode<export_trades_to_storage_request>(msg);
            if (!req || req->book_ids.empty()) {
                resp.message = "Invalid request or empty book_ids.";
                reply(nats_, msg, resp);
                return;
            }

            service::trade_export_service svc(*ctx_expected);
            // The stored blob is the export response itself: the trades and
            // their instruments travel together, so a reader of the blob has
            // the same two arrays a live caller of the operation receives.
            export_portfolio_response payload;
            payload.success = true;
            constexpr std::uint32_t page_size = 1000;
            for (std::uint32_t offset = 0;; offset += page_size) {
                auto page = svc.export_books(
                    req->book_ids, offset, page_size, payload.instruments, req->trade_ids);
                const auto n = page.size();
                payload.items.insert(payload.items.end(),
                                     std::make_move_iterator(page.begin()),
                                     std::make_move_iterator(page.end()));
                if (n < page_size)
                    break;
            }
            const auto trade_count = static_cast<int>(payload.items.size());
            payload.message = "Exported " + std::to_string(trade_count) + " trades.";

            const auto blob =
                ores::utility::codec::wire_traits<export_portfolio_response>::write_msgpack(
                    payload);
            ores::storage::net::storage_transfer transfer(http_base_url_, extract_bearer(msg));
            transfer.upload_blob(req->storage_bucket, req->storage_key, blob);

            resp.success = true;
            resp.trade_count = trade_count;
            resp.storage_key = req->storage_key;
            // The caller writes an error for each trade its engine failed on, and
            // the version the engine was handed is the only version that error is
            // about, so the answer names each trade it wrote.
            for (const auto& item : payload.items)
                resp.trade_versions[boost::uuids::to_string(item.anchor.id)] = item.anchor.version;
            resp.message = "Exported " + std::to_string(trade_count) + " trades to storage.";
            ORES_LOG_SEV(trade_operations_handler_lg(), info)
                << "export_trades_to_storage: exported " << trade_count << " trades, "
                << blob.size() << " bytes (pre-compression) to " << req->storage_bucket << "/"
                << req->storage_key;
        } catch (const std::exception& e) {
            ORES_LOG_SEV(trade_operations_handler_lg(), error)
                << msg.subject << " failed: " << e.what();
            resp.message = e.what();
        }
        reply(nats_, msg, resp);
    }

    /**
     * @brief Serves trading.v1.ops.list_book_trade_ids.
     *
     * A run asks which trades its scope holds before it exports any, because it
     * decides which of them its market can answer and exports only those. The
     * ids alone are the answer, so that the decision costs no blob.
     */
    void list_book_trade_ids(ores::nats::message msg) {
        using ores::service::messaging::decode;
        using ores::service::messaging::error_reply;
        using ores::service::messaging::reply;
        using namespace ores::logging;

        ORES_LOG_SEV(trade_operations_handler_lg(), debug) << "Handling " << msg.subject;
        auto ctx_expected = ores::service::service::make_request_context(ctx_, msg, verifier_);
        if (!ctx_expected) {
            error_reply(nats_, msg, ctx_expected.error());
            return;
        }
        if (!ores::service::messaging::has_permission(*ctx_expected, "trading::trades:read")) {
            error_reply(nats_, msg, ores::service::error_code::forbidden);
            return;
        }
        list_book_trade_ids_response resp;
        try {
            auto req = decode<list_book_trade_ids_request>(msg);
            if (!req || req->book_ids.empty()) {
                resp.message = "Invalid request or empty book_ids.";
                reply(nats_, msg, resp);
                return;
            }
            service::trade_export_service svc(*ctx_expected);
            resp.books = svc.book_trade_ids_of_books(req->book_ids);
            std::size_t trades = 0;
            for (const auto& book : resp.books)
                trades += book.trade_ids.size();
            resp.success = true;
            resp.message = "The books hold " + std::to_string(trades) + " trade(s) in " +
                           std::to_string(resp.books.size()) + " book(s).";
        } catch (const std::exception& e) {
            ORES_LOG_SEV(trade_operations_handler_lg(), error)
                << msg.subject << " failed: " << e.what();
            resp.message = e.what();
        }
        reply(nats_, msg, resp);
    }

private:
    // The end user's token, preferring the delegated header, so the storage
    // service sees the caller's identity rather than the trading service's.
    static std::string extract_bearer(const ores::nats::message& msg) {
        using namespace ores::nats::headers;
        for (auto hdr : {delegated_authorization, authorization}) {
            const auto it = msg.headers.find(std::string(hdr));
            if (it != msg.headers.end() && it->second.starts_with(bearer_prefix))
                return std::string(it->second.substr(bearer_prefix.size()));
        }
        return {};
    }

    ores::nats::service::client& nats_;
    const service::book_rules_port& books_;
    ores::database::context ctx_;
    std::optional<ores::security::jwt::jwt_authenticator> verifier_;
    std::string http_base_url_;
};

} // namespace ores::trading::messaging

#endif
