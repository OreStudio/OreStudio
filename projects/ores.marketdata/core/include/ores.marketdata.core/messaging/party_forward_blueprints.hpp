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
#ifndef ORES_MARKETDATA_CORE_MESSAGING_PARTY_FORWARD_BLUEPRINTS_HPP
#define ORES_MARKETDATA_CORE_MESSAGING_PARTY_FORWARD_BLUEPRINTS_HPP

#include "ores.marketdata.core/messaging/party_curve_blueprints.hpp"
#include "ores.refdata.api/domain/fx_forward_blueprint.hpp"
#include <algorithm>
#include <set>
#include <string>
#include <vector>

namespace ores::marketdata::messaging {

/// The pair a forward blueprint names, as a forward set names it.
[[nodiscard]] inline std::string
pair_code_of(const ores::refdata::domain::fx_forward_blueprint& blueprint) {
    return blueprint.base_currency_code + "/" + blueprint.quote_currency_code;
}

/**
 * @brief The rows that give one party its own copy of the system's forward blueprints.
 *
 * Only blueprints of pairs the party does not hold yet are written, so a second run writes
 * nothing, and a blueprint the party made for a pair is kept as the party made it. The
 * catalogue is the default of a party: a blueprint the party removed is written again by the
 * next run, because nothing records that the party removed it.
 */
struct party_forward_plan {
    std::vector<ores::refdata::domain::fx_forward_blueprint> blueprints_to_write;
    /// The pairs the party holds a blueprint of once the rows above are written, in order.
    std::vector<std::string> pairs;
};

/**
 * @brief Plans one party's copy of the system's forward blueprints.
 *
 * A forward set is derived data, so each party builds its own from its own spot and funding
 * curves. A blueprint is the party's statement that it holds the forward set of a pair: the
 * party's forward sets are the pairs its blueprints name, and no other pair is built for it.
 *
 * @param system The system's forward blueprints.
 * @param party_id The party the copy is for.
 * @param held The forward blueprints the party holds now.
 */
[[nodiscard]] inline party_forward_plan
plan_party_forwards(const std::vector<ores::refdata::domain::fx_forward_blueprint>& system,
                    const boost::uuids::uuid& party_id,
                    const std::vector<ores::refdata::domain::fx_forward_blueprint>& held) {
    std::set<std::string> pairs;
    for (const auto& blueprint : held)
        if (blueprint.party_id == party_id)
            pairs.insert(pair_code_of(blueprint));

    party_forward_plan plan;
    for (const auto& blueprint : system) {
        if (!pairs.insert(pair_code_of(blueprint)).second)
            continue;
        auto copy = blueprint;
        copy.version = 0;
        copy.id = party_copy_id(party_id, "fx_forward_blueprint", blueprint.id);
        copy.party_id = party_id;
        plan.blueprints_to_write.push_back(std::move(copy));
    }
    plan.pairs.assign(pairs.begin(), pairs.end());
    return plan;
}

}

#endif
