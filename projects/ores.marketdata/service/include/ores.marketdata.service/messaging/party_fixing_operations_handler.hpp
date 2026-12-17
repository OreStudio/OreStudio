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
#ifndef ORES_MARKETDATA_SERVICE_MESSAGING_PARTY_FIXING_OPERATIONS_HANDLER_HPP
#define ORES_MARKETDATA_SERVICE_MESSAGING_PARTY_FIXING_OPERATIONS_HANDLER_HPP

#include "ores.database/domain/context.hpp"
#include "ores.logging/logger.hpp"
#include "ores.marketdata.api/messaging/party_fixing_operation_protocol.hpp"
#include "ores.marketdata.service/app/party_fixing_list.hpp"
#include "ores.marketdata.service/app/party_fixing_statement.hpp"
#include "ores.marketdata.service/app/party_fixing_withdrawal.hpp"
#include "ores.marketdata.service/app/publication_lifecycle.hpp"
#include "ores.nats/domain/message.hpp"
#include "ores.nats/service/client.hpp"
#include "ores.security/jwt/jwt_authenticator.hpp"
#include "ores.service/messaging/handler_helpers.hpp"
#include "ores.service/service/request_context.hpp"
#include <exception>
#include <optional>
#include <string>
#include <string_view>

namespace ores::marketdata::messaging {

inline auto& party_fixing_operations_handler_lg() {
    static auto instance =
        ores::logging::make_logger("ores.marketdata.messaging.party_fixing_operations");
    return instance;
}

using ores::service::messaging::decode;
using ores::service::messaging::error_reply;
using ores::service::messaging::has_permission;
using ores::service::messaging::log_handler_entry;
using ores::service::messaging::reply;
using namespace ores::logging;

/**
 * @brief The acts that state a party's fixing and take an authorised one out of force.
 *
 * The maker's half of each pair is the kind's: the handler asks the permission
 * the act's kind names for a raise, as the withdrawal handler
 * does for its kinds, so a change to who may state a fixing is a change to the
 * kind and not to this code. The checker's half is the inbox's.
 */
class party_fixing_operations_handler {
public:
    party_fixing_operations_handler(ores::nats::service::client& nats,
                                    const ores::database::context& ctx,
                                    std::optional<ores::security::jwt::jwt_authenticator> verifier)
        : nats_(nats)
        , ctx_(ctx)
        , verifier_(verifier) {}

    void state(ores::nats::message msg) {
        [[maybe_unused]] const auto correlation_id =
            log_handler_entry(party_fixing_operations_handler_lg(), msg);
        auto req = decode<state_party_fixing_request>(msg);
        if (!req) {
            ORES_LOG_SEV(party_fixing_operations_handler_lg(), warn)
                << "Failed to decode: " << msg.subject;
            error_reply(nats_, msg, ores::service::error_code::bad_request);
            return;
        }

        auto req_ctx_expected = ores::service::service::make_request_context(ctx_, msg, verifier_);
        if (!req_ctx_expected) {
            error_reply(nats_, msg, req_ctx_expected.error());
            return;
        }
        auto& req_ctx = *req_ctx_expected;

        if (!may_raise(req_ctx, service::app::party_fixing_kind_code, msg)) {
            error_reply(nats_, msg, ores::service::error_code::forbidden);
            return;
        }

        state_party_fixing_response resp;
        try {
            const auto result = service::app::state_party_fixing(
                req_ctx,
                service::app::party_fixing_statement{.party_id = req->party_id,
                                                     .oresmd_uri = req->oresmd_uri,
                                                     .fixing_date = req->fixing_date,
                                                     .value = req->value,
                                                     .reason_code = req->reason_code,
                                                     .explanation = req->explanation});
            resp.success = result.success;
            resp.message = result.message;
            resp.request_id = result.request_id;
            resp.state_code = result.state_code;
        } catch (const std::exception& e) {
            ORES_LOG_SEV(party_fixing_operations_handler_lg(), error)
                << msg.subject << " failed: " << e.what();
            resp.success = false;
            resp.message = e.what();
        }
        reply(nats_, msg, resp);
    }

    /**
     * @brief Lists a party's fixings to a caller who may read them.
     */
    void list(ores::nats::message msg) {
        [[maybe_unused]] const auto correlation_id =
            log_handler_entry(party_fixing_operations_handler_lg(), msg);
        auto req = decode<list_party_fixing_states_request>(msg);
        if (!req) {
            ORES_LOG_SEV(party_fixing_operations_handler_lg(), warn)
                << "Failed to decode: " << msg.subject;
            error_reply(nats_, msg, ores::service::error_code::bad_request);
            return;
        }

        auto req_ctx_expected = ores::service::service::make_request_context(ctx_, msg, verifier_);
        if (!req_ctx_expected) {
            error_reply(nats_, msg, req_ctx_expected.error());
            return;
        }
        auto& req_ctx = *req_ctx_expected;

        if (!has_permission(req_ctx, "marketdata::party_fixings:read")) {
            error_reply(nats_, msg, ores::service::error_code::forbidden);
            return;
        }

        list_party_fixing_states_response resp;
        try {
            resp = service::app::list_party_fixing_states(req_ctx, *req);
        } catch (const std::exception& e) {
            ORES_LOG_SEV(party_fixing_operations_handler_lg(), error)
                << msg.subject << " failed: " << e.what();
            resp = {};
            resp.message = e.what();
        }
        reply(nats_, msg, resp);
    }

    /**
     * @brief Reads the fixing each request of a page is about, for a caller who may read fixings.
     */
    void subjects(ores::nats::message msg) {
        [[maybe_unused]] const auto correlation_id =
            log_handler_entry(party_fixing_operations_handler_lg(), msg);
        auto req = decode<list_party_fixing_subjects_request>(msg);
        if (!req) {
            ORES_LOG_SEV(party_fixing_operations_handler_lg(), warn)
                << "Failed to decode: " << msg.subject;
            error_reply(nats_, msg, ores::service::error_code::bad_request);
            return;
        }

        auto req_ctx_expected = ores::service::service::make_request_context(ctx_, msg, verifier_);
        if (!req_ctx_expected) {
            error_reply(nats_, msg, req_ctx_expected.error());
            return;
        }
        auto& req_ctx = *req_ctx_expected;

        if (!has_permission(req_ctx, "marketdata::party_fixings:read")) {
            error_reply(nats_, msg, ores::service::error_code::forbidden);
            return;
        }

        list_party_fixing_subjects_response resp;
        try {
            resp = service::app::list_party_fixing_subjects(req_ctx, *req);
        } catch (const std::exception& e) {
            ORES_LOG_SEV(party_fixing_operations_handler_lg(), error)
                << msg.subject << " failed: " << e.what();
            resp = {};
            resp.message = e.what();
        }
        reply(nats_, msg, resp);
    }

    void withdraw(ores::nats::message msg) {
        [[maybe_unused]] const auto correlation_id =
            log_handler_entry(party_fixing_operations_handler_lg(), msg);
        auto req = decode<withdraw_party_fixing_request>(msg);
        if (!req) {
            ORES_LOG_SEV(party_fixing_operations_handler_lg(), warn)
                << "Failed to decode: " << msg.subject;
            error_reply(nats_, msg, ores::service::error_code::bad_request);
            return;
        }

        auto req_ctx_expected = ores::service::service::make_request_context(ctx_, msg, verifier_);
        if (!req_ctx_expected) {
            error_reply(nats_, msg, req_ctx_expected.error());
            return;
        }
        auto& req_ctx = *req_ctx_expected;

        if (!may_raise(req_ctx, service::app::party_fixing_withdrawal_kind_code, msg)) {
            error_reply(nats_, msg, ores::service::error_code::forbidden);
            return;
        }

        withdraw_party_fixing_response resp;
        try {
            const auto result =
                service::app::withdraw_party_fixing(req_ctx,
                                                    service::app::party_fixing_withdrawal_ask{
                                                        .fixing_request_id = req->fixing_request_id,
                                                        .reason_code = req->reason_code,
                                                        .explanation = req->explanation});
            resp.success = result.success;
            resp.message = result.message;
            resp.request_id = result.request_id;
            resp.state_code = result.state_code;
        } catch (const std::exception& e) {
            ORES_LOG_SEV(party_fixing_operations_handler_lg(), error)
                << msg.subject << " failed: " << e.what();
            resp.success = false;
            resp.message = e.what();
        }
        reply(nats_, msg, resp);
    }

private:
    /**
     * @brief Whether the caller holds the permission the kind names for a raise.
     *
     * A kind that names none permits nobody here, so a seed that loses its raise
     * permission closes the act instead of opening it.
     */
    [[nodiscard]] bool may_raise(const ores::database::context& req_ctx,
                                 std::string_view kind_code,
                                 const ores::nats::message& msg) {
        std::string maker_permission;
        try {
            maker_permission = service::app::raise_permission_of(req_ctx, kind_code);
        } catch (const std::exception& e) {
            ORES_LOG_SEV(party_fixing_operations_handler_lg(), error)
                << msg.subject << " refused: " << e.what();
            return false;
        }
        return !maker_permission.empty() && has_permission(req_ctx, maker_permission);
    }

    ores::nats::service::client& nats_;
    ores::database::context ctx_;
    std::optional<ores::security::jwt::jwt_authenticator> verifier_;
};

}

#endif
