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
#include "ores.iam.core/service/signup_approval.hpp"
#include "ores.database/service/tenant_context.hpp"
#include "ores.iam.api/domain/account_signup_request.hpp"
#include "ores.iam.core/repository/account_repository.hpp"
#include "ores.iam.core/repository/account_signup_request_repository.hpp"
#include "ores.inbox.api/domain/approval_request.hpp"
#include "ores.inbox.api/messaging/approval_operations_protocol.hpp"
#include "ores.logging/logger.hpp"
#include "ores.nats/domain/headers.hpp"
#include "ores.nats/domain/wire_codec.hpp"
#include "ores.security/jwt/jwt_claims.hpp"
#include <boost/uuid/uuid_io.hpp>
#include <chrono>
#include <span>
#include <stdexcept>
#include <unordered_map>

namespace ores::iam::service {

namespace {

inline auto& lg() {
    static auto instance = ores::logging::make_logger("ores.iam.service.signup_approval");
    return instance;
}

/**
 * @brief The mode the inbox answers when the installation approves on its own.
 *
 * The inbox states the mode in words, one of "enforced" and "auto_approved",
 * and answers the enforcing one for a mode it does not know, so anything that
 * is not this word keeps the pair.
 */
constexpr std::string_view auto_approved_mode = "auto_approved";

/**
 * @brief The state a decision reaches, so a repeat of that decision closes
 * nothing twice.
 */
std::string_view state_of(const std::string& decision) {
    if (decision == "approve")
        return "approved";
    if (decision == "refuse")
        return "refused";
    return {};
}

/**
 * @brief Sends @p req with @p headers and reads the answer.
 *
 * A refusal at the protocol level is thrown rather than returned: the inbox
 * answers a request it could not serve with an error header, not with a
 * response whose result says so.
 */
template <typename Request>
typename Request::response_type
send(ores::nats::service::client& nats,
     const std::unordered_map<std::string, std::string>& headers,
     const Request& req) {
    const auto& codec = ores::nats::default_wire_codec();
    const auto bytes = codec.encode(req);
    const auto answer =
        nats.request_sync(Request::nats_subject, std::span<const std::byte>(bytes), headers);
    if (const auto it = answer.headers.find(std::string(ores::nats::headers::x_error));
        it != answer.headers.end())
        throw std::runtime_error("The inbox refused " + std::string(Request::nats_subject) + ": " +
                                 it->second);
    auto decoded = codec.decode<typename Request::response_type>(answer.data);
    if (!decoded)
        throw std::runtime_error("The inbox's answer to " + std::string(Request::nats_subject) +
                                 " could not be read.");
    return *decoded;
}

/// Asks as the deployment's service account, with @p token.
template <typename Request>
typename Request::response_type
ask_as(ores::nats::service::client& nats, const std::string& token, const Request& req) {
    std::unordered_map<std::string, std::string> headers;
    headers.emplace(std::string(ores::nats::headers::authorization),
                    std::string(ores::nats::headers::bearer_prefix) + token);
    return send(nats, headers, req);
}

/// Asks as the person who called, passing on their token.
template <typename Request>
typename Request::response_type
ask_as_caller(ores::nats::service::client& nats,
              const ores::nats::message& msg,
              const Request& req) {
    std::unordered_map<std::string, std::string> headers;
    const auto auth = msg.headers.find(std::string(ores::nats::headers::authorization));
    if (auth != msg.headers.end())
        headers.emplace(auth->first, auth->second);
    return send(nats, headers, req);
}

}

signup_approval::signup_approval(ores::nats::service::client& nats,
                                 const context& ctx,
                                 ores::security::jwt::jwt_authenticator signer)
    : nats_(nats)
    , ctx_(ctx)
    , signer_(std::move(signer)) {}

std::string signup_approval::service_token(const context& tenant_ctx) {
    const auto system_ctx = ores::database::service::tenant_context::with_system_tenant(ctx_);
    repository::account_repository accounts;
    const auto self = accounts.read_latest_by_username(system_ctx, ctx_.service_account());
    if (self.empty())
        throw std::runtime_error("The deployment's service account " + ctx_.service_account() +
                                 " is missing, so no approval can be asked for in tenant " +
                                 tenant_ctx.tenant_id().to_string() + ".");

    ores::security::jwt::jwt_claims claims;
    claims.subject = boost::uuids::to_string(self.front().id);
    claims.username = ctx_.service_account();
    claims.tenant_id = tenant_ctx.tenant_id().to_string();
    const auto stamped = ores::security::jwt::jwt_claims::with_ttl(std::chrono::seconds{60});
    claims.issued_at = stamped.issued_at;
    claims.expires_at = stamped.expires_at;

    auto token = signer_.create_token(claims);
    if (!token)
        throw std::runtime_error("The service token for the sign-up approval could not be signed.");
    return *token;
}

bool signup_approval::approvals_enforced(const context& tenant_ctx) {
    try {
        const auto answer =
            ask_as(nats_, service_token(tenant_ctx), ores::inbox::messaging::get_approvals_mode_request{});
        if (answer.result.outcome != ores::utility::domain::outcome::ok) {
            ORES_LOG_SEV(lg(), warn) << "The approvals mode could not be read ("
                                     << answer.result.message
                                     << "); the installation is taken to enforce approvals.";
            return true;
        }
        return answer.mode != auto_approved_mode;
    } catch (const std::exception& e) {
        ORES_LOG_SEV(lg(), warn) << "The approvals mode could not be read (" << e.what()
                                 << "); the installation is taken to enforce approvals.";
        return true;
    }
}

std::optional<boost::uuids::uuid>
signup_approval::request_of(const context& tenant_ctx, const boost::uuids::uuid& account_id) {
    repository::account_signup_request_repository rows;
    const auto found = rows.read_latest_by_account_id(
        tenant_ctx, boost::uuids::to_string(account_id), 0, 1);
    if (found.empty())
        return std::nullopt;
    return found.front().request_id;
}

void signup_approval::write_detail(const context& tenant_ctx,
                                   const boost::uuids::uuid& request_id,
                                   const boost::uuids::uuid& account_id) {
    domain::account_signup_request row;
    row.tenant_id = tenant_ctx.tenant_id();
    row.request_id = request_id;
    row.account_id = account_id;
    row.modified_by = ctx_.service_account();
    row.performed_by = ctx_.service_account();
    row.change_reason_code = "system.new_record";

    repository::account_signup_request_repository rows;
    rows.write(tenant_ctx, row, ores::utility::domain::precondition{});
}

void signup_approval::withdraw(const std::string& token,
                               const boost::uuids::uuid& request_id,
                               int version,
                               const std::string& comment) {
    const auto id = boost::uuids::to_string(request_id);
    try {
        const auto answer =
            ask_as(nats_,
                   token,
                   ores::inbox::messaging::withdraw_approval_request_request{
                       .request_id = id, .version = version, .comment = comment});
        if (answer.result.outcome != ores::utility::domain::outcome::ok)
            ORES_LOG_SEV(lg(), error) << "Withdrawing request " << id
                                      << " was refused: " << answer.result.message;
    } catch (const std::exception& e) {
        ORES_LOG_SEV(lg(), error) << "Withdrawing request " << id << " failed: " << e.what();
    }
}

void signup_approval::raise(const context& tenant_ctx,
                            const boost::uuids::uuid& account_id,
                            const std::string& reason) {
    /*
     * A sign-in that retries after a failed raise finds the account still
     * waiting. Asking again would queue a second request for one account, so
     * the ask is for an account that has none.
     */
    if (request_of(tenant_ctx, account_id))
        return;

    const auto token = service_token(tenant_ctx);
    const auto raised =
        ask_as(nats_,
               token,
               ores::inbox::messaging::raise_approval_request_request{
                   .kind_code = std::string(kind_code), .reason = reason});
    if (raised.result.outcome != ores::utility::domain::outcome::ok)
        throw std::runtime_error("The sign-up approval was not raised: " +
                                 raised.result.message);

    try {
        write_detail(tenant_ctx, raised.request.id, account_id);
    } catch (...) {
        /*
         * A request whose detail row is missing names nothing, so it waits for
         * something no decider can read. It goes back rather than waits.
         */
        ORES_LOG_SEV(lg(), error) << "The detail row for request "
                                  << boost::uuids::to_string(raised.request.id)
                                  << " was not written; withdrawing it.";
        withdraw(token,
                 raised.request.id,
                 raised.request.version,
                 "The waiting account could not be recorded beside the request.");
        throw;
    }
}

std::optional<ores::utility::domain::result>
signup_approval::close(const ores::nats::message& msg,
                       const context& tenant_ctx,
                       const boost::uuids::uuid& account_id,
                       const std::string& decision,
                       const std::string& comment) {
    const auto request_id = request_of(tenant_ctx, account_id);
    if (!request_id)
        return std::nullopt;

    const auto id = boost::uuids::to_string(*request_id);
    const auto got =
        ask_as_caller(nats_, msg, ores::inbox::messaging::get_approval_request{.request_id = id});
    if (got.result.outcome != ores::utility::domain::outcome::ok || !got.request)
        return got.result;

    const auto& state = got.request->state_code;
    /*
     * A request the same decision already closed is the one the last attempt
     * closed, and the account may still be waiting on the write that followed.
     * Answering again therefore closes nothing and lets the write happen.
     */
    if (state == state_of(decision))
        return std::nullopt;
    /*
     * A person decided this request the other way and the account outlived
     * that decision. The two cannot both stand, so the decider is told rather
     * than the record contradicted.
     */
    if (state == "approved" || state == "refused")
        return ores::utility::domain::result{.outcome = ores::utility::domain::outcome::conflict,
                                             .code = "already_decided",
                                             .message = "An approval request for this account was "
                                                        "already " +
                                                        state + ".",
                                             .fields = {}};
    /*
     * An ask that lapsed unanswered, or whose approval could not be applied,
     * is no decision anybody took. The account decision stands on its own and
     * the request keeps the history it reached.
     */
    if (state != "waiting" && state != "held")
        return std::nullopt;

    const auto decided =
        ask_as_caller(nats_,
                      msg,
                      ores::inbox::messaging::decide_approval_request_request{
                          .request_id = id,
                          .version = got.request->version,
                          .decision_code = decision,
                          .comment = comment});
    if (decided.result.outcome != ores::utility::domain::outcome::ok)
        return decided.result;
    return std::nullopt;
}

}
