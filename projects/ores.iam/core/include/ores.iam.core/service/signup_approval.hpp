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
#ifndef ORES_IAM_CORE_SERVICE_SIGNUP_APPROVAL_HPP
#define ORES_IAM_CORE_SERVICE_SIGNUP_APPROVAL_HPP

#include "ores.database/domain/context.hpp"
#include "ores.iam.api/domain/account_signup_request.hpp"
#include "ores.iam.core/export.hpp"
#include "ores.iam.core/service/account_operations_service.hpp"
#include "ores.iam.core/service/signup_request_channel.hpp"
#include "ores.security/jwt/jwt_authenticator.hpp"
#include <boost/uuid/uuid.hpp>
#include <optional>
#include <string>
#include <string_view>
#include <vector>

namespace ores::iam::service {

/**
 * @brief Asks the inbox for the decision a waiting sign-up needs, and answers it.
 *
 * An approval cannot be written in IAM's transaction. The inbox already links
 * IAM's core to answer which account a name belongs to, so the link back is a
 * cycle, and the request lives in the inbox's schema in any case. IAM asks over
 * the seam in signup_request_channel and keeps the detail row that names the
 * waiting account.
 *
 * The cost is that a sign-up is three writes in two transactions: the account
 * commits, the request is asked for, and the detail row follows. A detail row
 * that cannot be written withdraws the request, so no request waits naming
 * nothing. A decision closes the request first and applies the account after,
 * so a decision that closes and then fails to write leaves a request that says
 * what was decided beside an account that still waits.
 *
 * One account asks one question. The detail rows are a history and not a
 * constraint, so two sign-ins racing can raise two requests; when the rows say
 * that more than one stands, the newest is kept and the rest are taken back, in
 * that order, and the fact is logged. The inbox is the arbiter and IAM cannot
 * lock it, so the invariant is convergence rather than exclusion.
 */
class ORES_IAM_CORE_EXPORT signup_approval {
public:
    using context = ores::database::context;

    /**
     * @brief A waiting account's own situation, as the person is told it.
     *
     * The account's status is stated beside the request's, because the two can
     * disagree for as long as a decision takes to reach the account: a request
     * closed as approved beside an account that still waits is a person who
     * should sign in again, not one who is still waiting.
     */
    struct waiting_facts {
        std::string account_status;
        std::string state_code;
        int version = 0;
        std::chrono::system_clock::time_point requested_at;
        std::optional<std::chrono::system_clock::time_point> expires_at;
    };

    signup_approval(signup_request_channel& channel,
                    const context& ctx,
                    ores::security::jwt::jwt_authenticator signer);

    /**
     * @brief What the person waiting is owed: the question asked about them,
     * when it was asked, and when it lapses.
     *
     * A person who holds no permission must still learn their own situation,
     * and this is the whole of it: the account's state, the state of the
     * request that asks for a decision, and the two instants that give the wait
     * a length and an end (Authorisation of an externally identified person).
     * The read is not a decision and touches nothing.
     *
     * It is answered as the deployment, because the request belongs to the
     * inbox and the person who is the subject of one is not the person who
     * asked: the asker is the service account that registered them.
     *
     * @param tenant_ctx The tenant the waiting account belongs to.
     * @param account_id The waiting account, which the caller has already
     *                   established is the session's own.
     * @return The facts, or nothing when no request about the account stands.
     */
    [[nodiscard]] std::optional<waiting_facts>
    read_waiting_facts(const context& tenant_ctx, const boost::uuids::uuid& account_id);

    /**
     * @brief Whether the installation enforces approvals, asked of the inbox.
     *
     * The inbox owns the answer: its tenant's setting, falling back to the
     * installation's, and the enforcing answer when the mode cannot be read.
     * A mode that cannot be read is therefore the enforcing one here too, so a
     * deployment that cannot say keeps the pair it has.
     */
    [[nodiscard]] bool approvals_enforced(const context& tenant_ctx);

    /**
     * @brief Raises the request that asks for a decision on a waiting account.
     *
     * Does nothing when one request for the account already stands, so a
     * sign-in that retries cannot ask twice. Where more than one stands, the
     * newest is kept and the rest are withdrawn. On failure the new request is
     * withdrawn, so an ask whose detail row could not be written never waits.
     *
     * @param tenant_ctx The tenant the waiting account belongs to, which is the
     *                   tenant the request is raised in.
     * @param reason Why the person waits, in words a decider reads.
     */
    void raise(const context& tenant_ctx,
               const boost::uuids::uuid& account_id,
               const std::string& reason);

    /**
     * @brief Answers the waiting account, closing the request before it writes.
     *
     * The rule the write applies is asked first, so a decision that cannot
     * apply closes nothing. The request then closes as the person deciding,
     * and the account is written after it. A decision the request already
     * holds is not a conflict: the account may be waiting on the write that
     * followed, and answering again lets it happen.
     *
     * @param caller_token The decider's own token, which states who decides and
     *                     whether they may.
     */
    account_operations_service::sign_up_decision decide(const context& tenant_ctx,
                                                        const std::string& caller_token,
                                                        const boost::uuids::uuid& account_id,
                                                        const std::string& decision,
                                                        const std::vector<std::string>& party_ids,
                                                        const std::vector<std::string>& role_ids,
                                                        const std::string& change_reason_code,
                                                        const std::string& change_commentary);

private:
    /// One request for the account, and where it stands.
    struct standing_request {
        boost::uuids::uuid id;
        int version = 0;
        std::string state_code;
    };

    /**
     * @brief A short-lived token for the deployment's service account, in
     * @p tenant_ctx's tenant.
     *
     * The service account is the deployment's, so it belongs to the system
     * tenant and can only work inside a tenant with a token scoped to it. It
     * carries no permission: raising and withdrawing this kind needs none, and
     * the least one can carry is what it gets.
     */
    std::string service_token(const context& tenant_ctx);

    /// The detail rows for @p account_id, newest first.
    std::vector<domain::account_signup_request> details(const context& tenant_ctx,
                                                        const boost::uuids::uuid& account_id);

    /**
     * @brief The requests @p rows name, with where each stands, newest first.
     *
     * A row whose request cannot be read is left out and logged: the caller is
     * the asker, who may always open their own request, so an absent answer is
     * a request that is no longer there.
     */
    std::vector<standing_request> resolve(const std::vector<domain::account_signup_request>& rows,
                                          const std::string& token);

    /// Takes a request back, saying why it no longer stands.
    void
    retire(const std::string& token, const standing_request& request, const std::string& reason);

    /// Writes the detail row that names the account beside its request.
    void write_detail(const context& tenant_ctx,
                      const boost::uuids::uuid& request_id,
                      const boost::uuids::uuid& account_id);

    signup_request_channel& channel_;
    context ctx_;
    ores::security::jwt::jwt_authenticator signer_;
};

}

#endif
