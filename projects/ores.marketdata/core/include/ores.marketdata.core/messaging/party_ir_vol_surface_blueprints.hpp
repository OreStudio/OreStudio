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
 * FOR A PARTICULAR PURPOSE. See the GNU General Public License for more details.
 *
 * You should have received a copy of the GNU General Public License along with
 * this program; if not, write to the Free Software Foundation, Inc., 51
 * Franklin Street, Fifth Floor, Boston, MA 02110-1301, USA.
 *
 */
#ifndef ORES_MARKETDATA_CORE_MESSAGING_PARTY_IR_VOL_SURFACE_BLUEPRINTS_HPP
#define ORES_MARKETDATA_CORE_MESSAGING_PARTY_IR_VOL_SURFACE_BLUEPRINTS_HPP

#include "ores.marketdata.api/domain/market_series.hpp"
#include "ores.marketdata.core/messaging/party_curve_blueprints.hpp"
#include "ores.refdata.api/domain/ir_vol_surface_blueprint.hpp"
#include <boost/uuid/uuid.hpp>
#include <boost/uuid/uuid_io.hpp>
#include <array>
#include <map>
#include <set>
#include <string>
#include <string_view>
#include <utility>
#include <vector>

namespace ores::marketdata::messaging {

/// The system's interest rate volatility surface blueprints, with the series they name.
struct ir_surface_blueprints {
    std::vector<ores::refdata::domain::ir_vol_surface_blueprint> blueprints;
    /// The quote series each blueprint reads and the surface series it writes.
    std::vector<ores::marketdata::domain::market_series> series;
};

/// What one party already holds that a copy of the blueprints depends on.
struct party_ir_surface_holdings {
    boost::uuids::uuid party_id;
    std::vector<ores::marketdata::domain::market_series> series;
    std::set<boost::uuids::uuid> blueprint_ids;
};

/**
 * @brief The party's own series and identifier for one blueprint of the catalogue.
 *
 * The quote series is the party's, so the caller reads the quotes the blueprint calibrates
 * from without looking the series up again.
 */
struct party_ir_surface_blueprint {
    boost::uuids::uuid blueprint_id;
    boost::uuids::uuid quote_series_id;
    std::string name;
};

/**
 * @brief The rows that give one party its own copy of the system's interest rate blueprints.
 *
 * Only rows the party does not hold yet are written, so a second run writes nothing. A blueprint
 * whose quotes have not reached the party waits, with the series it lacks named.
 */
struct party_ir_surface_plan {
    std::vector<ores::marketdata::domain::market_series> series_to_write;
    std::vector<ores::refdata::domain::ir_vol_surface_blueprint> blueprints_to_write;
    /// The blueprints the party holds once the rows above are written, with the series of each
    /// that the calibration reads.
    std::vector<party_ir_surface_blueprint> ready;
    std::vector<std::string> waiting;
};

/**
 * @brief The vendors whose quotes a party's interest rate surface calibrates from, the first
 * the party holds a series of winning. A party that holds none reads the provider the system's
 * blueprint names, the derived source, which stays a second source it may switch to.
 *
 * The order is the house's, the same for every party and every interest rate surface kind,
 * swaption or cap and floor: a desk's own priority belongs on its subscriptions, which state
 * none yet. A vendor not listed is never chosen.
 */
inline constexpr std::array<std::string_view, 3> ir_surface_vendor_preference{
    "bloomberg", "ice", "tradeweb"};

/**
 * @brief Plans one party's copy of the system's interest rate blueprints.
 *
 * A surface is derived data, so each party calibrates its own from the quotes its
 * subscriptions deliver into its own series. The copy keeps the system's smile model, its
 * interpolation rule and its output grid, reads the party's own series of the same item from
 * the first vendor of ir_surface_vendor_preference it holds one of, or else from the provider
 * the system's blueprint names, and writes its own output series under the party.
 */
[[nodiscard]] inline party_ir_surface_plan
plan_party_ir_vol_surfaces(const ir_surface_blueprints& system,
                           const party_ir_surface_holdings& party) {
    std::map<boost::uuids::uuid, const ores::marketdata::domain::market_series*> system_series;
    for (const auto& s : system.series)
        system_series.emplace(s.id, &s);

    std::map<std::pair<std::string, std::string>, boost::uuids::uuid> own_series;
    std::set<boost::uuids::uuid> own_ids;
    for (const auto& s : party.series) {
        if (s.party_id != party.party_id)
            continue;
        own_series.emplace(std::pair{s.oresmd_uri, s.provider_code}, s.id);
        own_ids.insert(s.id);
    }

    party_ir_surface_plan plan;
    for (const auto& blueprint : system.blueprints) {
        const auto blueprint_id =
            party_copy_id(party.party_id, "ir_vol_surface_blueprint", blueprint.id);

        const auto quotes = system_series.find(blueprint.source_series_id);
        if (quotes == system_series.end()) {
            plan.waiting.push_back(blueprint.name + ": the system holds no source series " +
                                   boost::uuids::to_string(blueprint.source_series_id));
            continue;
        }
        auto own = own_series.end();
        for (const auto vendor : ir_surface_vendor_preference) {
            own = own_series.find({quotes->second->oresmd_uri, std::string(vendor)});
            if (own != own_series.end())
                break;
        }
        if (own == own_series.end())
            own = own_series.find({quotes->second->oresmd_uri, quotes->second->provider_code});
        if (own == own_series.end()) {
            plan.waiting.push_back(blueprint.name + ": no vendor or " +
                                   quotes->second->provider_code + " series of " +
                                   quotes->second->oresmd_uri);
            continue;
        }
        if (party.blueprint_ids.contains(blueprint_id)) {
            plan.ready.push_back({blueprint_id, own->second, blueprint.name});
            continue;
        }

        const auto output = system_series.find(blueprint.output_series_id);
        if (output == system_series.end()) {
            plan.waiting.push_back(blueprint.name + ": the system holds no output series " +
                                   boost::uuids::to_string(blueprint.output_series_id));
            continue;
        }

        const auto output_id = party_copy_id(party.party_id, "market_series", output->second->id);
        if (!own_ids.contains(output_id)) {
            auto series = *output->second;
            series.version = 0;
            series.id = output_id;
            series.party_id = party.party_id;
            series.derivation_kind = "OBSERVED";
            series.derivation_config_id = boost::uuids::nil_uuid();
            series.derivation_config_version = 0;
            plan.series_to_write.push_back(std::move(series));
        }

        auto copy = blueprint;
        copy.version = 0;
        copy.id = blueprint_id;
        copy.party_id = party.party_id;
        copy.output_series_id = output_id;
        copy.source_series_id = own->second;
        plan.blueprints_to_write.push_back(std::move(copy));
        plan.ready.push_back({blueprint_id, own->second, blueprint.name});
    }
    return plan;
}

}

#endif
