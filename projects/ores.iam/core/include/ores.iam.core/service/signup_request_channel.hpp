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
#ifndef ORES_IAM_CORE_SERVICE_SIGNUP_REQUEST_CHANNEL_HPP
#define ORES_IAM_CORE_SERVICE_SIGNUP_REQUEST_CHANNEL_HPP

#include "ores.iam.core/export.hpp"
#include "ores.utility/domain/protocol.hpp"
#include <boost/uuid/uuid.hpp>
#include <optional>
#include <string>

namespace ores::iam::service {

/**
 * @brief A request the inbox has just written, as the asker reads it back.
 *
 * The version is the one the write left, which a withdraw needs: a request is
 * taken back at the version the asker was shown, so a request somebody has
 * already answered is never taken back over their answer.
 */
struct raised_request {
    boost::uuids::uuid id;
    int version = 0;
};

/**
 * @brief Where a request stands, as the inbox states it.
 */
struct request_state {
    std::string state_code;
    int version = 0;
};

/**
 * @brief The identity this channel states its calls as, from @p token.
 *
 * The channel states an identity the way the inbox reads one, so a caller that
 * holds a token rather than a header says so here instead of spelling the
 * prefix itself.
 */
[[nodiscard]] ORES_IAM_CORE_EXPORT std::string bearer_authorization(const std::string& token);

/**
 * @brief The approval request that names what IAM cannot write itself.
 *
 * The request belongs to the inbox: it lives in the inbox's schema, its
 * lifecycle is the inbox's to decide, and IAM cannot hold it in a transaction
 * of its own -- the inbox already links IAM's core, so the link back would be a
 * cycle. This is the one seam between the two, and it is an interface rather
 * than a client call so that the rules about when a request is raised, retired
 * and answered can be exercised without a broker.
 *
 * Every call states the identity it is made as. The deployment asks for a
 * sign-up as its own service account, and a person answers it as themselves, so
 * one channel serves both and no caller has to build a second one.
 *
 * A transport or protocol failure is thrown. An answer the inbox refused is
 * returned, because a refusal is one of the things the caller decides with.
 */
class ORES_IAM_CORE_EXPORT signup_request_channel {
public:
    virtual ~signup_request_channel() = default;

    /**
     * @brief Whether the installation enforces approvals, as the inbox states it.
     *
     * The inbox owns the answer: its tenant's setting, falling back to the
     * installation's, and the enforcing answer for a mode it cannot read.
     */
    [[nodiscard]] virtual bool approvals_enforced(const std::string& authorization) = 0;

    /**
     * @brief Raises the kind a sign-up asks for, as @p authorization names it.
     *
     * @param reason Why the person waits, in words a decider reads.
     */
    [[nodiscard]] virtual raised_request raise(const std::string& authorization,
                                               const std::string& reason) = 0;

    /**
     * @brief Takes a request back, as the identity that asked for it.
     *
     * Only an open request can go back, and only the asker may take it back, so
     * a request somebody has answered cannot be withdrawn over their answer.
     */
    virtual void withdraw(const std::string& authorization,
                          const boost::uuids::uuid& request_id,
                          int version,
                          const std::string& comment) = 0;

    /**
     * @brief Where @p request_id stands, or nothing when it cannot be read.
     *
     * Absent means one of two things to the caller and it cannot tell them
     * apart: no such request, or a request this identity may not open.
     */
    [[nodiscard]] virtual std::optional<request_state> state(const std::string& authorization,
                                                             const boost::uuids::uuid& request_id) = 0;

    /**
     * @brief Answers @p request_id as the identity the caller named.
     *
     * @param decision @c approve or @c refuse, the inbox's own words.
     * @return Why the inbox refused, or nothing when the request moved.
     */
    [[nodiscard]] virtual std::optional<ores::utility::domain::result>
    decide(const std::string& authorization,
           const boost::uuids::uuid& request_id,
           int version,
           const std::string& decision,
           const std::string& comment) = 0;
};

}

#endif
