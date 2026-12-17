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
#ifndef ORES_MARKETDATA_SERVICE_APP_PARTY_FIXING_STATEMENT_HPP
#define ORES_MARKETDATA_SERVICE_APP_PARTY_FIXING_STATEMENT_HPP

#include "ores.database/domain/context_fwd.hpp"
#include <chrono>
#include <string>
#include <string_view>

namespace ores::marketdata::service::app {

/**
 * @brief The approval kind a party's fixing is stated under.
 *
 * The kind is seeded in
 * projects/ores.sql/populate/inbox/inbox_approval_kinds_populate.sql. It names
 * the maker who may state a fixing and the decider who may authorise one, and
 * the inbox keeps the two apart.
 */
inline constexpr std::string_view party_fixing_kind_code = "marketdata.party_fixing";

/**
 * @brief The fixing a party's operations state for one day.
 */
struct party_fixing_statement {
    /// The party the fixing is for, or empty for the party the caller works in.
    std::string party_id;
    /// The fixing, as the oresmd address a floating leg names.
    std::string oresmd_uri;
    std::chrono::year_month_day fixing_date;
    /// The value, as a decimal string.
    std::string value;
    /// A change reason of the fixing category.
    std::string reason_code;
    /// Where the value came from, in the person's own words.
    std::string explanation;
};

/**
 * @brief What a statement came to, in the words a screen shows.
 */
struct party_fixing_statement_result {
    bool success = false;
    std::string message;
    std::string request_id;
    std::string state_code;
};

/**
 * @brief States a party's fixing, for a second person to authorise.
 *
 * The statement raises a marketdata.party_fixing request and writes the fixing
 * the request details in one transaction. The fixing is in force only while
 * that request is approved, so this writes nothing a trade reads yet, and it
 * never writes the platform's fixings.
 *
 * Refused, with the words a person reads: a statement that names no party, a
 * party other than the one the caller works in, an address that is not a
 * fixing's, a value that is not a decimal number, a reason outside the fixing
 * category, an empty explanation, and a day that already has a statement
 * waiting on a decider.
 */
party_fixing_statement_result state_party_fixing(const ores::database::context& ctx,
                                                 const party_fixing_statement& statement);

}

#endif
