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
#ifndef ORES_MARKETDATA_SERVICE_MESSAGING_PUBLISHED_CURVES_HANDLER_HPP
#define ORES_MARKETDATA_SERVICE_MESSAGING_PUBLISHED_CURVES_HANDLER_HPP

#include "ores.database/domain/context.hpp"
#include "ores.logging/logger.hpp"
#include "ores.marketdata.api/messaging/curve_family_operations_protocol.hpp"
#include "ores.marketdata.api/messaging/published_curves_operations_protocol.hpp"
#include "ores.marketdata.service/app/curve_family_builder.hpp"
#include "ores.marketdata.service/app/curve_family_member_service.hpp"
#include "ores.marketdata.service/app/curve_family_reader.hpp"
#include "ores.marketdata.service/app/curve_withdrawal.hpp"
#include "ores.marketdata.service/app/publication_kind_codes.hpp"
#include "ores.marketdata.service/app/publication_lifecycle.hpp"
#include "ores.marketdata.service/app/published_curve_reader.hpp"
#include "ores.nats/domain/headers.hpp"
#include "ores.nats/domain/message.hpp"
#include "ores.nats/domain/wire_codec.hpp"
#include "ores.nats/service/client.hpp"
#include "ores.nats/service/nats_client.hpp"
#include "ores.security/jwt/jwt_authenticator.hpp"
#include "ores.service/messaging/handler_helpers.hpp"
#include "ores.service/service/request_context.hpp"
#include "ores.utility/codec/struct_codec.hpp"
#include "ores.workflow.api/messaging/workflow_protocol.hpp"
#include <boost/uuid/random_generator.hpp>
#include <boost/uuid/uuid_io.hpp>
#include <chrono>
#include <exception>
#include <optional>

namespace ores::marketdata::messaging {

inline auto& published_curves_handler_lg() {
    static auto instance =
        ores::logging::make_logger("ores.marketdata.messaging.published_curves_handler");
    return instance;
}

using ores::service::messaging::decode;
using ores::service::messaging::error_reply;
using ores::service::messaging::has_permission;
using ores::service::messaging::log_handler_entry;
using ores::service::messaging::reply;
using namespace ores::logging;

/**
 * @brief The published curve screens' reads, and the act that ends a set.
 *
 * The two reads answer the caller's tenant, which is what the list screen is:
 * every set the tenant holds, with the state each is in. They read publish
 * records, so they ask for the permission the publish records name:
 * `marketdata::curve_publishes:read`. That is also the permission the decider of
 * a publish holds, which is what lets a queue row and a request page name the
 * subject the decision is about.
 *
 * The family read serves the builder screen: a currency's families, their
 * members, and what each member's last build and publish left. The family
 * build solves those members now and stores candidates, publishing nothing, so
 * it asks for the permission that computes a candidate:
 * `marketdata::curve_bootstrap:compute`.
 *
 * The withdrawal is the maker's act and not the decider's: the account that may
 * publish a curve may take one out of use, as the journey states, so it asks for
 * the publish permission. A request that stands behind the act is read and
 * checked here, so a refusal names the reason rather than leaving the caller to
 * guess.
 */
class published_curves_handler {
public:
    published_curves_handler(ores::nats::service::client& nats,
                             const ores::database::context& ctx,
                             std::optional<ores::security::jwt::jwt_authenticator> verifier)
        : nats_(nats)
        , ctx_(ctx)
        , verifier_(verifier) {}

    void list(ores::nats::message msg) {
        [[maybe_unused]] const auto correlation_id =
            log_handler_entry(published_curves_handler_lg(), msg);
        const auto req_ctx = context_of(msg, "marketdata::curve_publishes:read");
        if (!req_ctx)
            return;
        auto req = decode<list_published_curves_request>(msg);
        if (!req) {
            ORES_LOG_SEV(published_curves_handler_lg(), warn)
                << "Failed to decode: " << msg.subject;
            error_reply(nats_, msg, ores::service::error_code::bad_request);
            return;
        }
        list_published_curves_response resp;
        try {
            resp = service::app::list_published_curves(*req_ctx, *req);
        } catch (const std::exception& e) {
            ORES_LOG_SEV(published_curves_handler_lg(), error)
                << msg.subject << " failed: " << e.what();
            resp.success = false;
            resp.message = e.what();
        }
        reply(nats_, msg, resp);
    }

    void sets(ores::nats::message msg) {
        [[maybe_unused]] const auto correlation_id =
            log_handler_entry(published_curves_handler_lg(), msg);
        const auto req_ctx = context_of(msg, "marketdata::curve_publishes:read");
        if (!req_ctx)
            return;
        auto req = decode<get_published_curve_sets_request>(msg);
        if (!req) {
            ORES_LOG_SEV(published_curves_handler_lg(), warn)
                << "Failed to decode: " << msg.subject;
            error_reply(nats_, msg, ores::service::error_code::bad_request);
            return;
        }
        get_published_curve_sets_response resp;
        try {
            resp = service::app::get_published_curve_sets(*req_ctx, *req);
        } catch (const std::exception& e) {
            ORES_LOG_SEV(published_curves_handler_lg(), error)
                << msg.subject << " failed: " << e.what();
            resp.success = false;
            resp.message = e.what();
        }
        reply(nats_, msg, resp);
    }

    /**
     * @brief The families of one currency, for the builder screen.
     *
     * A family's state is its members' builds and publishes, so the read asks
     * for the permission the publish records name, as the other reads here do.
     */
    void families(ores::nats::message msg) {
        [[maybe_unused]] const auto correlation_id =
            log_handler_entry(published_curves_handler_lg(), msg);
        const auto req_ctx = context_of(msg, "marketdata::curve_publishes:read");
        if (!req_ctx)
            return;
        auto req = decode<get_currency_curve_families_request>(msg);
        if (!req) {
            ORES_LOG_SEV(published_curves_handler_lg(), warn)
                << "Failed to decode: " << msg.subject;
            error_reply(nats_, msg, ores::service::error_code::bad_request);
            return;
        }
        get_currency_curve_families_response resp;
        try {
            resp = service::app::curve_family_reader::read(*req_ctx, *req);
        } catch (const std::exception& e) {
            ORES_LOG_SEV(published_curves_handler_lg(), error)
                << msg.subject << " failed: " << e.what();
            resp.success = false;
            resp.message = e.what();
        }
        reply(nats_, msg, resp);
    }

    void build_family(ores::nats::message msg) {
        [[maybe_unused]] const auto correlation_id =
            log_handler_entry(published_curves_handler_lg(), msg);
        const auto req_ctx = context_of(msg, "marketdata::curve_bootstrap:compute");
        if (!req_ctx)
            return;
        auto req = decode<build_curve_family_request>(msg);
        if (!req) {
            ORES_LOG_SEV(published_curves_handler_lg(), warn)
                << "Failed to decode: " << msg.subject;
            error_reply(nats_, msg, ores::service::error_code::bad_request);
            return;
        }
        build_curve_family_response resp;
        try {
            resp = service::app::curve_family_builder::build(
                *req_ctx, *req, std::chrono::system_clock::now());
        } catch (const std::exception& e) {
            ORES_LOG_SEV(published_curves_handler_lg(), error)
                << msg.subject << " failed: " << e.what();
            resp.success = false;
            resp.message = e.what();
        }
        reply(nats_, msg, resp);
    }

    void check_member(ores::nats::message msg) {
        [[maybe_unused]] const auto correlation_id =
            log_handler_entry(published_curves_handler_lg(), msg);
        const auto req_ctx = context_of(msg, "marketdata::curve_bootstrap:compute");
        if (!req_ctx)
            return;
        auto req = decode<check_curve_family_member_request>(msg);
        if (!req) {
            error_reply(nats_, msg, ores::service::error_code::bad_request);
            return;
        }
        check_curve_family_member_response resp;
        try {
            resp = service::app::curve_family_member_service::check(
                *req_ctx, *req, std::chrono::system_clock::now());
        } catch (const std::exception& e) {
            ORES_LOG_SEV(published_curves_handler_lg(), error)
                << msg.subject << " failed: " << e.what();
            resp.success = false;
            resp.message = e.what();
        }
        reply(nats_, msg, resp);
    }

    void add_member(ores::nats::message msg) {
        const auto correlation_id = log_handler_entry(published_curves_handler_lg(), msg);
        const auto req_ctx = context_of(msg, "refdata::ir_curve_bootstrap_configs:write");
        if (!req_ctx)
            return;
        auto req = decode<add_curve_family_member_request>(msg);
        if (!req) {
            error_reply(nats_, msg, ores::service::error_code::bad_request);
            return;
        }
        add_curve_family_member_response resp;
        try {
            const auto prepared = service::app::curve_family_member_service::prepare_add(
                *req_ctx, *req, req_ctx->actor(), std::chrono::system_clock::now());
            if (const auto* why = std::get_if<std::string>(&prepared)) {
                resp.message = *why;
                reply(nats_, msg, resp);
                return;
            }
            const auto& add =
                std::get<ores::refdata::workflow::curve_family_member_add_request>(prepared);
            ores::workflow::messaging::start_workflow_message start;
            start.type =
                std::string(ores::refdata::workflow::curve_family_member_add_workflow_type);
            start.tenant_id = add.tenant_id;
            start.request_json = ores::utility::codec::object::write_json(add);
            start.correlation_id = correlation_id;
            start.instance_id = boost::uuids::to_string(boost::uuids::random_generator()());
            nats_.js_publish(
                ores::workflow::messaging::start_workflow_message::nats_subject,
                ores::nats::default_wire_codec().encode(start),
                ores::nats::headers::with_publish_identity(
                    ores::nats::service::forwarded_caller_headers(msg), start.instance_id));
            resp.config_id = add.config_id;
            resp.workflow_instance_id = start.instance_id;
            resp.success = true;
        } catch (const std::exception& e) {
            ORES_LOG_SEV(published_curves_handler_lg(), error)
                << msg.subject << " failed: " << e.what();
            resp.success = false;
            resp.message = std::string("The member was not added: ") + e.what();
        }
        reply(nats_, msg, resp);
    }

    void withdraw(ores::nats::message msg) {
        [[maybe_unused]] const auto correlation_id =
            log_handler_entry(published_curves_handler_lg(), msg);
        // The withdrawal is the maker's act, and the maker is the permission the
        // withdrawal kind names.
        const auto req_ctx = context_of(
            msg, service::app::raise_permission_of(ctx_, service::app::curve_withdrawal_kind_code));
        if (!req_ctx)
            return;
        auto req = decode<withdraw_curve_request>(msg);
        if (!req) {
            ORES_LOG_SEV(published_curves_handler_lg(), warn)
                << "Failed to decode: " << msg.subject;
            error_reply(nats_, msg, ores::service::error_code::bad_request);
            return;
        }
        withdraw_curve_response resp;
        try {
            resp = service::app::withdraw_curve(*req_ctx, *req);
        } catch (const std::exception& e) {
            ORES_LOG_SEV(published_curves_handler_lg(), error)
                << msg.subject << " failed: " << e.what();
            resp.success = false;
            resp.message = e.what();
        }
        reply(nats_, msg, resp);
    }

private:
    /**
     * @brief The caller's context, or nothing after a refusal has been sent.
     *
     * Every message of this handler asks the same two questions -- is the caller
     * established, and does it hold the permission the act needs -- so they are
     * asked once and answered the same way.
     */
    std::optional<ores::database::context> context_of(ores::nats::message& msg,
                                                      std::string_view permission) {
        auto req_ctx_expected = ores::service::service::make_request_context(ctx_, msg, verifier_);
        if (!req_ctx_expected) {
            error_reply(nats_, msg, req_ctx_expected.error());
            return std::nullopt;
        }
        if (!permission.empty() && !has_permission(*req_ctx_expected, permission)) {
            error_reply(nats_, msg, ores::service::error_code::forbidden);
            return std::nullopt;
        }
        return std::optional<ores::database::context>{*req_ctx_expected};
    }

    ores::nats::service::client& nats_;
    ores::database::context ctx_;
    std::optional<ores::security::jwt::jwt_authenticator> verifier_;
};

}

#endif
