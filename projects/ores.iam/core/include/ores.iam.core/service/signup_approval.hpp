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
#include "ores.iam.core/export.hpp"
#include "ores.nats/domain/message.hpp"
#include "ores.nats/service/client.hpp"
#include "ores.security/jwt/jwt_authenticator.hpp"
#include "ores.utility/domain/protocol.hpp"
#include <boost/uuid/uuid.hpp>
#include <optional>
#include <string>
#include <string_view>

namespace ores::iam::service {

/**
 * @brief Asks the inbox for the decision a waiting sign-up needs, and closes it.
 *
 * An approval cannot be written in IAM's transaction. The inbox already links
 * IAM's core to answer which account a name belongs to, so the link back is a
 * cycle, and the request lives in the inbox's schema in any case. IAM asks over
 * NATS the way a role grant does, and keeps the detail row that names the
 * waiting account.
 *
 * The cost is that a sign-up is three writes in two transactions: the account
 * commits, the request is asked for, and the detail row follows. A detail row
 * that cannot be written withdraws the request, so no request waits naming
 * nothing. A decision closes the request first and applies the account after,
 * so a decision that cannot apply leaves a request that says what was decided
 * beside an account that still waits.
 */
class ORES_IAM_CORE_EXPORT signup_approval {
public:
    using context = ores::database::context;

    /// The kind a waiting sign-up raises.
    static constexpr std::string_view kind_code = "iam.account_signup";

    signup_approval(ores::nats::service::client& nats,
                    const context& ctx,
                    ores::security::jwt::jwt_authenticator signer);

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
     * Does nothing when the account already has a request, so a retried sign-in
     * cannot ask twice for one waiting account. On failure the request is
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
     * @brief Closes the request that names the account, as the person deciding.
     *
     * @param msg The decider's own message, whose token the inbox reads to know
     *            who decides and whether they may.
     * @param decision @c approve or @c refuse, the same answer the account
     *                 decision takes.
     * @return Why the request could not be closed, or nothing when it is closed
     *         or when the account was never asked about. A decision the request
     *         already holds is closed already, so a decider answering again
     *         closes nothing twice.
     */
    std::optional<ores::utility::domain::result> close(const ores::nats::message& msg,
                                                       const context& tenant_ctx,
                                                       const boost::uuids::uuid& account_id,
                                                       const std::string& decision,
                                                       const std::string& comment);

private:
    /**
     * @brief A short-lived token for the deployment's service account, in
     * @p tenant_ctx's tenant.
     *
     * The service account is the deployment's, so it belongs to the system
     * tenant and can only work inside a tenant with a token scoped to it. It
     * carries no permission: raising and withdrawing this kind needs none, and
     * the least a token can carry is what it gets.
     */
    std::string service_token(const context& tenant_ctx);

    /// The request the detail row names for @p account_id, or nothing.
    std::optional<boost::uuids::uuid> request_of(const context& tenant_ctx,
                                                 const boost::uuids::uuid& account_id);

    /// Writes the detail row that names the account beside its request.
    void write_detail(const context& tenant_ctx,
                      const boost::uuids::uuid& request_id,
                      const boost::uuids::uuid& account_id);

    /// Takes a request back. Never throws: this is the compensation for another
    /// failure, and it must not hide it.
    void withdraw(const std::string& token,
                  const boost::uuids::uuid& request_id,
                  int version,
                  const std::string& comment);

    ores::nats::service::client& nats_;
    context ctx_;
    ores::security::jwt::jwt_authenticator signer_;
};

}

#endif
