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
#ifndef ORES_MARKETDATA_SERVICE_APP_PARTY_FIXING_WITHDRAWAL_HPP
#define ORES_MARKETDATA_SERVICE_APP_PARTY_FIXING_WITHDRAWAL_HPP

#include "ores.database/domain/context_fwd.hpp"
#include <string>
#include <string_view>

namespace ores::marketdata::service::app {

/**
 * @brief The approval kind an authorised party fixing is withdrawn under.
 *
 * The kind is seeded in
 * projects/ores.sql/populate/inbox/inbox_approval_kinds_populate.sql. It names
 * the same maker and decider as the fixing's own kind.
 */
inline constexpr std::string_view party_fixing_withdrawal_kind_code =
    "marketdata.party_fixing_withdrawal";

/**
 * @brief The fixing a party's operations ask to take out of force.
 */
struct party_fixing_withdrawal_ask {
    /// The approval request of the fixing.
    std::string fixing_request_id;
    /// A change reason of the fixing category.
    std::string reason_code;
    /// Why the fixing leaves force, in the person's own words.
    std::string explanation;
};

/**
 * @brief What a withdrawal came to, in the words a screen shows.
 */
struct party_fixing_withdrawal_result {
    bool success = false;
    std::string message;
    std::string request_id;
    std::string state_code;
};

/**
 * @brief Asks for an authorised party fixing to be taken out of force.
 *
 * The act raises a marketdata.party_fixing_withdrawal request and writes the
 * withdrawal the request details in one transaction. Nothing else is written:
 * the fixing is out of force while that request is approved, and the fixing's
 * own row and request stay as they were.
 *
 * Refused, with the words a person reads: an id no fixing has, a fixing of a
 * party other than the one the caller works in, a fixing whose request is not
 * approved, a fixing an approved withdrawal already ended, a fixing a
 * withdrawal already waits on, a reason outside the fixing category, and an
 * empty explanation.
 */
party_fixing_withdrawal_result withdraw_party_fixing(const ores::database::context& ctx,
                                                     const party_fixing_withdrawal_ask& ask);

}

#endif
