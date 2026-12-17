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
#ifndef ORES_MARKETDATA_SERVICE_APP_PARTY_FIXING_LIST_HPP
#define ORES_MARKETDATA_SERVICE_APP_PARTY_FIXING_LIST_HPP

#include "ores.database/domain/context_fwd.hpp"
#include "ores.marketdata.api/messaging/party_fixing_operation_protocol.hpp"

namespace ores::marketdata::service::app {

/**
 * @brief Every fixing a party stated, with the state each stands in.
 *
 * The rows and their states are the database's, read from the function the
 * day's own read asks, so the list never says in force for a statement a
 * valuation would not read.
 *
 * The party is the one the request names, or the session's when it names none.
 * A session that works in parties is answered for those parties alone: the
 * function scopes the read, so a request that names another party lists
 * nothing. Refused, with the words a person reads: a request that names no
 * party from a session that works in none, an id that is not one, and an asset
 * class that is not a word an address could name.
 *
 * The list is narrowed to one asset class when the request names one, because
 * an FX desk and a rates desk each work their own fixings. The class is the
 * address's own, and each row states it. Each row also states the platform's
 * value of its day, or nothing where the platform holds none.
 */
[[nodiscard]] ::ores::marketdata::messaging::list_party_fixing_states_response
list_party_fixing_states(
    const ores::database::context& ctx,
    const ::ores::marketdata::messaging::list_party_fixing_states_request& request);

/**
 * @brief The fixing each approval request of a page is about.
 *
 * A decider reads what a request authorises before answering it. A statement's
 * request is about the fixing it states, and a withdrawal's is about the fixing
 * it names. Each subject states the fixing as the list states it, the
 * platform's value of the day, and what the day reads for the party now.
 *
 * The read is the list's, so its scope is the list's: a request about a fixing
 * of a party the session does not work in is answered no row, as is a request
 * of another kind and an id that is not one.
 */
[[nodiscard]] ::ores::marketdata::messaging::list_party_fixing_subjects_response
list_party_fixing_subjects(
    const ores::database::context& ctx,
    const ::ores::marketdata::messaging::list_party_fixing_subjects_request& request);

}

#endif
