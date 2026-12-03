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
#include "ores.iam.core/repository/account_repository.hpp"
#include "ores.iam.core/repository/account_signup_request_repository.hpp"
#include "ores.logging/logger.hpp"
#include "ores.security/jwt/jwt_claims.hpp"
#include <boost/uuid/uuid_io.hpp>
#include <algorithm>
#include <chrono>
#include <stdexcept>

namespace ores::iam::service {

namespace {

inline auto& lg() {
    static auto instance = ores::logging::make_logger("ores.iam.service.signup_approval");
    return instance;
}

/// The state a decision reaches, so a repeat of that decision closes nothing twice.
std::string_view state_of(const std::string& decision) {
    if (decision == "approve")
        return "approved";
    if (decision == "refuse")
        return "refused";
    return {};
}

/// Whether a request still waits for an answer.
bool is_open(const std::string& state_code) {
    return state_code == "waiting" || state_code == "held";
}

}

signup_approval::signup_approval(signup_request_channel& channel,
                                 const context& ctx,
                                 ores::security::jwt::jwt_authenticator signer)
    : channel_(channel)
    , ctx_(ctx)
    , signer_(std::move(signer)) {}

std::string signup_approval::service_authorization(const context& tenant_ctx) {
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
    return bearer_authorization(*token);
}

bool signup_approval::approvals_enforced(const context& tenant_ctx) {
    try {
        return channel_.approvals_enforced(service_authorization(tenant_ctx));
    } catch (const std::exception& e) {
        ORES_LOG_SEV(lg(), warn) << "The approvals mode could not be read (" << e.what()
                                 << "); the installation is taken to enforce approvals.";
        return true;
    }
}

std::vector<domain::account_signup_request>
signup_approval::details(const context& tenant_ctx, const boost::uuids::uuid& account_id) {
    repository::account_signup_request_repository rows;
    auto found = rows.read_latest_by_account_id(
        tenant_ctx, boost::uuids::to_string(account_id), 0, 1000);
    /*
     * An account that raised more than one request is served by the newest, so
     * they are ordered by when each was written rather than by whatever order
     * the store answered in.
     */
    std::ranges::sort(found, [](const auto& a, const auto& b) {
        return a.recorded_at > b.recorded_at;
    });
    return found;
}

std::vector<signup_approval::standing_request>
signup_approval::resolve(const std::vector<domain::account_signup_request>& rows,
                         const std::string& authorization) {
    std::vector<standing_request> all;
    for (const auto& row : rows) {
        const auto s = channel_.state(authorization, row.request_id);
        if (!s)
            continue;
        all.push_back(standing_request{.id = row.request_id,
                                       .version = s->version,
                                       .state_code = s->state_code,
                                       .asked_at = row.recorded_at});
    }
    return all;
}

void signup_approval::retire(const std::string& authorization,
                             const standing_request& request) {
    const auto id = boost::uuids::to_string(request.id);
    try {
        channel_.withdraw(authorization,
                          request.id,
                          request.version,
                          "A later sign-in asked again for this account.");
        ORES_LOG_SEV(lg(), info) << "Withdrew request " << id
                                 << " because a later one for the account stands.";
    } catch (const std::exception& e) {
        /*
         * A request that could not be taken back still stands, and the next
         * sign-in for the account tries again. It must not fail the ask being
         * made now, which is the one a decider will act on.
         */
        ORES_LOG_SEV(lg(), error) << "The superseded request " << id
                                  << " was not withdrawn: " << e.what();
    }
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

void signup_approval::raise(const context& tenant_ctx,
                            const boost::uuids::uuid& account_id,
                            const std::string& reason) {
    /*
     * A first sign-in has no rows, and asking the inbox about a request that
     * does not exist costs a credential and a round trip, so the states are
     * read only when there is something to read them for.
     */
    const auto asked = details(tenant_ctx, account_id);
    std::string deployment;
    std::vector<standing_request> open;
    if (!asked.empty()) {
        deployment = service_authorization(tenant_ctx);
        for (const auto& r : resolve(asked, deployment))
            if (is_open(r.state_code))
                open.push_back(r);
    }

    if (open.size() > 1) {
        /*
         * Two sign-ins raced and both asked. The inbox is the arbiter and IAM
         * cannot lock it, so this converges instead of excluding: the newest
         * ask stands and the rest go back.
         */
        ORES_LOG_SEV(lg(), warn) << "The account " << boost::uuids::to_string(account_id) << " has "
                                 << open.size()
                                 << " open sign-up requests; the newest stands and the older ones "
                                    "are withdrawn.";
        for (std::size_t i = 1; i < open.size(); ++i)
            retire(deployment, open[i]);
        open.resize(1);
    }
    /*
     * A sign-in that retries after a failed raise finds the account still
     * waiting. Asking again would queue a second request for one account, so
     * the ask is only made for an account that has none standing.
     */
    if (!open.empty())
        return;

    if (deployment.empty())
        deployment = service_authorization(tenant_ctx);
    const auto raised = channel_.raise(deployment, reason);
    try {
        write_detail(tenant_ctx, raised.id, account_id);
    } catch (...) {
        /*
         * A request whose detail row is missing names nothing, so it waits for
         * something no decider can read. It goes back rather than waits.
         */
        ORES_LOG_SEV(lg(), error) << "The detail row for request "
                                  << boost::uuids::to_string(raised.id)
                                  << " was not written; withdrawing it.";
        try {
            channel_.withdraw(deployment,
                              raised.id,
                              raised.version,
                              "The waiting account could not be recorded beside the request.");
        } catch (const std::exception& e) {
            ORES_LOG_SEV(lg(), error) << "The half-raised request was not withdrawn: " << e.what();
        }
        throw;
    }
}

account_operations_service::sign_up_decision
signup_approval::decide(const context& tenant_ctx,
                        const std::string& caller_authorization,
                        const boost::uuids::uuid& account_id,
                        const std::string& decision,
                        const std::vector<std::string>& party_ids,
                        const std::vector<std::string>& role_ids,
                        const std::string& change_reason_code,
                        const std::string& change_commentary) {
    /*
     * A request is not closed for a decision that will not apply, so the rule
     * the write applies is asked first. It is the same rule: a caller reads
     * the refusal the write would have given.
     */
    const auto id = boost::uuids::to_string(account_id);
    repository::account_repository accounts;
    const auto rows = accounts.read_latest(tenant_ctx, id);
    if (rows.empty())
        return {.outcome = ores::utility::domain::outcome::missing,
                .code = "no_account",
                .message = "There is no such account."};
    if (const auto refusal = sign_up_decision_refusal(
            rows.front().account_status, decision, party_ids.size())) {
        ORES_LOG_SEV(lg(), warn) << "The decision on " << id << " is refused: " << refusal->first;
        return {.outcome = refusal->first == "already_decided" ?
                               ores::utility::domain::outcome::conflict :
                               ores::utility::domain::outcome::invalid,
                .code = refusal->first,
                .message = refusal->second,
                .account_status = rows.front().account_status};
    }

    const auto asked = details(tenant_ctx, account_id);
    std::string deployment;
    std::vector<standing_request> all;
    std::vector<standing_request> open;
    if (!asked.empty()) {
        deployment = service_authorization(tenant_ctx);
        all = resolve(asked, deployment);
        for (const auto& r : all)
            if (is_open(r.state_code))
                open.push_back(r);
    }

    if (open.size() > 1) {
        ORES_LOG_SEV(lg(), warn) << "The account " << id << " has " << open.size()
                                 << " open sign-up requests; the newest is answered and the older "
                                    "ones are withdrawn.";
        for (std::size_t i = 1; i < open.size(); ++i)
            retire(deployment, open[i]);
        open.resize(1);
    }

    if (!open.empty()) {
        if (const auto refused = channel_.decide(
                caller_authorization, open.front().id, open.front().version, decision,
                change_commentary))
            return {.outcome = refused->outcome, .code = refused->code, .message = refused->message};
    } else if (!all.empty() && all.front().state_code != state_of(decision)) {
        /*
         * No ask stands, so the newest one is closed. A person closed it the
         * other way and the account outlived that decision: the two cannot
         * both stand, so the decider is told rather than the record
         * contradicted.
         */
        if (all.front().state_code == "approved" || all.front().state_code == "refused")
            return {.outcome = ores::utility::domain::outcome::conflict,
                    .code = "already_decided",
                    .message = "An approval request for this account was already " +
                               all.front().state_code + "."};
        /*
         * A request that lapsed unanswered, or was withdrawn, is no decision
         * anybody took. The account decision stands on its own and the request
         * keeps the history it reached.
         */
        ORES_LOG_SEV(lg(), info) << "The newest ask for " << id << " closed as "
                                 << all.front().state_code
                                 << "; the account decision stands on its own.";
    }

    account_operations_service writes(tenant_ctx);
    return writes.decide_sign_up(account_id,
                                 decision,
                                 party_ids,
                                 role_ids,
                                 change_reason_code,
                                 change_commentary);
}

}
