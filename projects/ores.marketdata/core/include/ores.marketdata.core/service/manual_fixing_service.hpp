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
#ifndef ORES_MARKETDATA_CORE_SERVICE_MANUAL_FIXING_SERVICE_HPP
#define ORES_MARKETDATA_CORE_SERVICE_MANUAL_FIXING_SERVICE_HPP

#include "ores.database/domain/context_fwd.hpp"
#include "ores.marketdata.api/messaging/operations_protocol.hpp"
#include "ores.marketdata.core/export.hpp"
#include <string_view>

namespace ores::marketdata::service {

/**
 * @brief States the day of a fixing item the platform did not, and releases it
 * again.
 *
 * A fixing is a fact about a date, so the act names a day rather than an
 * instant: the day is the row's fixing_date, and the value, the reason and who
 * stated it travel with it. The value is written to the table every fixing read
 * reads, so the day is answered beside the days the source published and the
 * days a derivation computed, under a source of its own. The provenance — the
 * author, the reason code and the commentary — is written to the annex that
 * already records the points an operator keyed by hand, keyed by the day at the
 * instant its date maps to.
 *
 * Only a day the item does not hold is stated: a day the source published, or a
 * day the party stated before, is refused and says which. Releasing a day
 * removes the statement so the source's value shows again, and a day the party
 * did not state is refused rather than removed.
 *
 * A caller writes only to its own party: the fixing takes the context's party,
 * and a series of another party is refused.
 *
 * A request the service cannot act on — an item no series of the party carries,
 * an item that is no fixing item, a day already held, a value that is no number,
 * a missing reason — is answered with success false and a message.
 */
class ORES_MARKETDATA_CORE_EXPORT manual_fixing_service final {
public:
    /// The source a fixing the party stated carries, as a manual quote point does.
    static constexpr std::string_view stated_source = "manual.operator";

    /**
     * @brief States one day of a fixing item for the caller's party.
     */
    [[nodiscard]] static messaging::state_fixing_response
    state(const ores::database::context& ctx, const messaging::state_fixing_request& request);

    /**
     * @brief Releases a day the caller's party stated.
     */
    [[nodiscard]] static messaging::clear_stated_fixing_response
    clear(const ores::database::context& ctx,
          const messaging::clear_stated_fixing_request& request);
};

}

#endif
