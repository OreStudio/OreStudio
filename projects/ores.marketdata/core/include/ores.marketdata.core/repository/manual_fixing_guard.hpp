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
#ifndef ORES_MARKETDATA_CORE_REPOSITORY_MANUAL_FIXING_GUARD_HPP
#define ORES_MARKETDATA_CORE_REPOSITORY_MANUAL_FIXING_GUARD_HPP

#include "ores.database/domain/context_fwd.hpp"
#include "ores.marketdata.api/domain/market_fixing.hpp"
#include "ores.marketdata.core/export.hpp"
#include <boost/uuid/uuid.hpp>
#include <vector>

namespace ores::marketdata::repository {

/**
 * @brief Keeps a feed from replacing a day a party stated.
 *
 * The precedence rule is the one a manual point already states for a quote: a
 * day a party stated is the party's until it is cleared. The feed writes the
 * same table, and its insert closes the current row and writes a new version,
 * so without this rule the next fetch would replace the party's value with the
 * platform's and nothing would say so.
 *
 * A stated day is named by the annex row of kind manual that records who stated
 * it, at the instant its date maps to. The annex is cold and holds the few days
 * a person stated, so the guard costs one narrow read per series of the batch.
 * The observation side keeps the same rule in manual_point_guard, for the same
 * reason and with the same limit: the read and the insert are separate
 * statements, so a day stated between them can still be replaced.
 */
class ORES_MARKETDATA_CORE_EXPORT manual_fixing_guard final {
public:
    /**
     * @brief The fixings of @p rows that land on no day the party stated, in
     * their original order.
     *
     * The result is the whole batch when no day of it is stated, which is the
     * case for every batch of a series no party stated. A dropped fixing is
     * logged once per batch at info, with the count.
     */
    static std::vector<domain::market_fixing> unstated(const ores::database::context& ctx,
                                                       const boost::uuids::uuid& series_id,
                                                       std::vector<domain::market_fixing> rows);
};

}

#endif
