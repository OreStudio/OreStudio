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

auto& signup_approval_lg() {
    static auto instance = ores::logging::make_logger("ores.iam.service.signup_approval");
    return instance;
}

/// The state a decision reaches, so a repeat of that decision closes nothing twice.
std::string_view state_of(const std::string& decision) {
    if (decision == "approve")
        return request_approved;
    if (decision == "refuse")
        return request_refused;
    return {};
}

/// Whether a request still waits for an answer.
bool is_open(const std::string& state_code) {
    return state_code == request_waiting || state_code == request_held;
}

/// Why a request that no longer stands was taken back.
constexpr std::string_view superseded = "A later sign-in asked again for this account.";
constexpr std::string_view withdrawn_with_ask = "This account was answered in another request.";

}

signup_approval::signup_approval(signup_request_channel& channel,
                                 const context& ctx,
                                 ores::security::jwt::jwt_authenticator signer)
    : channel_(channel)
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
        return channel_.approvals_enforced(service_token(tenant_ctx));
    } catch (const std::exception& e) {
        ORES_LOG_SEV(signup_approval_lg(), warn)
            << "The approvals mode could not be read (" << e.what()
            << "); the installation is taken to enforce approvals.";
        return true;
    }
}

std::vector<domain::account_signup_request>
signup_approval::details(const context& tenant_ctx, const boost::uuids::uuid& account_id) {
    repository::account_signup_request_repository rows;
    const auto id = boost::uuids::to_string(account_id);
    /*
     * The read states its total and pages to it, rather than taking a cap for
     * the whole history: the convergence rule below is only as good as the rows
     * it sees, and a request it does not read is one it cannot withdraw.
     */
    std::vector<domain::account_signup_request> found;
    const auto total = rows.get_total_account_signup_request_count_by_account_id(tenant_ctx, id);
    constexpr std::uint32_t page = 100;
    while (found.size() < total) {
        auto read = rows.read_latest_by_account_id(
            tenant_ctx, id, static_cast<std::uint32_t>(found.size()), page);
        if (read.empty())
            break;
        found.insert(found.end(), read.begin(), read.end());
    }
    /*
     * An account that raised more than one request is served by the newest, so
     * they are ordered by when each was written. The request id breaks a tie,
     * because two rows written in one instant would otherwise be ordered by
     * nothing and the request that survives would vary between runs.
     */
    std::ranges::sort(found, [](const auto& a, const auto& b) {
        if (a.recorded_at != b.recorded_at)
            return a.recorded_at > b.recorded_at;
        return a.request_id > b.request_id;
    });
    return found;
}

std::vector<signup_approval::standing_request>
signup_approval::resolve(const std::vector<domain::account_signup_request>& rows,
                         const std::string& token) {
    std::vector<standing_request> all;
    for (const auto& row : rows) {
        const auto s = channel_.state(token, row.request_id);
        if (!s) {
            ORES_LOG_SEV(signup_approval_lg(), warn)
                << "The request " << boost::uuids::to_string(row.request_id)
                << " that names the account " << boost::uuids::to_string(row.account_id)
                << " could not be read, so it is taken to be gone.";
            continue;
        }
        all.push_back(standing_request{
            .id = row.request_id, .version = s->version, .state_code = s->state_code});
    }
    return all;
}

void signup_approval::retire(const std::string& token,
                             const standing_request& request,
                             const std::string& reason) {
    const auto id = boost::uuids::to_string(request.id);
    try {
        channel_.withdraw(token, request.id, request.version, reason);
        ORES_LOG_SEV(signup_approval_lg(), info) << "Withdrew request " << id << ": " << reason;
    } catch (const std::exception& e) {
        /*
         * A request that could not be taken back still stands, and the next
         * sign-in for the account tries again. It must not fail the ask being
         * made now, which is the one a decider will act on.
         */
        ORES_LOG_SEV(signup_approval_lg(), error)
            << "The superseded request " << id << " was not withdrawn: " << e.what();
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
    std::string token;
    std::vector<standing_request> open;
    if (!asked.empty()) {
        token = service_token(tenant_ctx);
        for (const auto& r : resolve(asked, token))
            if (is_open(r.state_code))
                open.push_back(r);
    }

    if (open.size() > 1) {
        /*
         * Two sign-ins raced and both asked. The inbox is the arbiter and IAM
         * cannot lock it, so this converges instead of excluding: the newest
         * ask stands and the rest go back.
         */
        ORES_LOG_SEV(signup_approval_lg(), warn)
            << "The account " << boost::uuids::to_string(account_id) << " has " << open.size()
            << " open sign-up requests; the newest stands and the older ones are withdrawn.";
        for (std::size_t i = 1; i < open.size(); ++i)
            retire(token, open[i], std::string(superseded));
        open.resize(1);
    }
    /*
     * A sign-in that retries after a failed raise finds the account still
     * waiting. Asking again would queue a second request for one account, so
     * the ask is only made for an account that has none standing.
     */
    if (!open.empty())
        return;

    if (token.empty())
        token = service_token(tenant_ctx);
    const auto raised = channel_.raise(token, reason);
    try {
        write_detail(tenant_ctx, raised.id, account_id);
    } catch (...) {
        /*
         * A request whose detail row is missing names nothing, so it waits for
         * something no decider can read. It goes back rather than waits.
         */
        ORES_LOG_SEV(signup_approval_lg(), error)
            << "The detail row for request " << boost::uuids::to_string(raised.id)
            << " was not written; withdrawing it.";
        try {
            channel_.withdraw(token,
                              raised.id,
                              raised.version,
                              "The waiting account could not be recorded beside the request.");
        } catch (const std::exception& e) {
            ORES_LOG_SEV(signup_approval_lg(), error)
                << "The half-raised request was not withdrawn: " << e.what();
        }
        throw;
    }
}

std::optional<signup_approval::waiting_facts>
signup_approval::read_waiting_facts(const context& tenant_ctx,
                                    const boost::uuids::uuid& account_id) {
    repository::account_repository accounts;
    const auto rows = accounts.read_latest(tenant_ctx, boost::uuids::to_string(account_id));
    if (rows.empty())
        return std::nullopt;

    /*
     * The request that asks the question is the one the person is told about.
     * An open one is that request; where none is open the newest is the record
     * of what was asked, and a decision that closed it is what the person is
     * owed in place of a wait.
     */
    const auto asked = details(tenant_ctx, account_id);
    if (asked.empty())
        return std::nullopt;

    const auto token = service_token(tenant_ctx);
    std::optional<request_state> standing;
    for (const auto& row : asked) {
        const auto state = channel_.state(token, row.request_id);
        if (!state) {
            ORES_LOG_SEV(signup_approval_lg(), warn)
                << "The request " << boost::uuids::to_string(row.request_id)
                << " that names the account " << boost::uuids::to_string(account_id)
                << " could not be read, so the wait is stated without it.";
            continue;
        }
        standing = state;
        if (is_open(state->state_code))
            break;
    }
    if (!standing)
        return std::nullopt;

    return waiting_facts{.account_status = rows.front().account_status,
                         .state_code = standing->state_code,
                         .version = standing->version,
                         .requested_at = standing->requested_at,
                         .expires_at = standing->expires_at};
}

account_operations_service::sign_up_decision
signup_approval::decide(const context& tenant_ctx,
                        const std::string& caller_token,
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
    if (const auto refusal =
            sign_up_decision_refusal(rows.front().account_status, decision, party_ids.size())) {
        ORES_LOG_SEV(signup_approval_lg(), warn)
            << "The decision on " << id << " is refused: " << refusal->first;
        return {.outcome = refusal->first == "already_decided" ?
                               ores::utility::domain::outcome::conflict :
                               ores::utility::domain::outcome::invalid,
                .code = refusal->first,
                .message = refusal->second,
                .account_status = rows.front().account_status};
    }

    const auto asked = details(tenant_ctx, account_id);
    std::string token;
    std::vector<standing_request> all;
    std::vector<standing_request> open;
    if (!asked.empty()) {
        token = service_token(tenant_ctx);
        all = resolve(asked, token);
        for (const auto& r : all)
            if (is_open(r.state_code))
                open.push_back(r);
    }

    if (open.size() > 1) {
        ORES_LOG_SEV(signup_approval_lg(), warn)
            << "The account " << id << " has " << open.size()
            << " open sign-up requests; the newest is answered and the older ones are withdrawn.";
        for (std::size_t i = 1; i < open.size(); ++i)
            retire(token, open[i], std::string(withdrawn_with_ask));
        open.resize(1);
    }

    const auto reached = state_of(decision);
    if (!open.empty()) {
        if (const auto refused = channel_.decide(
                caller_token, open.front().id, open.front().version, decision, change_commentary))
            return {
                .outcome = refused->outcome, .code = refused->code, .message = refused->message};
    } else if (!all.empty() && (reached.empty() || all.front().state_code != reached)) {
        /*
         * No ask stands, so the newest one is closed. A person closed it the
         * other way and the account outlived that decision: the two cannot
         * both stand, so the decider is told rather than the record
         * contradicted.
         */
        if (all.front().state_code == request_approved || all.front().state_code == request_refused)
            return {.outcome = ores::utility::domain::outcome::conflict,
                    .code = "already_decided",
                    .message = "An approval request for this account was already " +
                               all.front().state_code + "."};
        /*
         * A request that lapsed unanswered, or was withdrawn, is no decision
         * anybody took. The account decision stands on its own and the request
         * keeps the history it reached.
         */
        ORES_LOG_SEV(signup_approval_lg(), info)
            << "The newest ask for " << id << " closed as " << all.front().state_code
            << "; the account decision stands on its own.";
    }

    account_operations_service writes(tenant_ctx);
    return writes.decide_sign_up(
        account_id, decision, party_ids, role_ids, change_reason_code, change_commentary);
}

}
