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
#ifndef ORES_MARKETDATA_CORE_MESSAGING_PARTY_CURVE_BLUEPRINTS_HPP
#define ORES_MARKETDATA_CORE_MESSAGING_PARTY_CURVE_BLUEPRINTS_HPP

#include "ores.marketdata.api/domain/market_series.hpp"
#include "ores.marketdata.core/service/published_curve_set.hpp"
#include "ores.refdata.api/domain/ir_curve_bootstrap_config.hpp"
#include "ores.refdata.api/domain/ir_curve_bootstrap_pillar.hpp"
#include <boost/uuid/name_generator_sha1.hpp>
#include <boost/uuid/uuid.hpp>
#include <boost/uuid/uuid_io.hpp>
#include <algorithm>
#include <map>
#include <optional>
#include <set>
#include <string>
#include <utility>
#include <vector>

namespace ores::marketdata::messaging {

/// The blueprints a blueprint reads: the curve it discounts off, the curve it is placed
/// against and the curve that projects its basis leg. A blueprint is written, and built, only
/// after every one of them.
inline std::vector<boost::uuids::uuid>
curve_inputs_of(const ores::refdata::domain::ir_curve_bootstrap_config& config) {
    std::vector<boost::uuids::uuid> out;
    for (const auto& input : {config.discount_curve_config_id,
                              config.foreign_anchor_config_id,
                              config.index_curve_config_id})
        if (input)
            out.push_back(*input);
    return out;
}

/// The system's curve blueprints, as the party step reads them from the system tenant.
struct curve_blueprints {
    std::vector<ores::refdata::domain::ir_curve_bootstrap_config> configs;
    std::vector<ores::refdata::domain::ir_curve_bootstrap_pillar> pillars;
    /// Every series a config or a pillar names: the outputs and the quotes.
    std::vector<ores::marketdata::domain::market_series> series;
};

/// What one party already holds that a copy of the blueprints depends on.
struct party_curve_holdings {
    boost::uuids::uuid party_id;
    /// The party's own series. A pillar reads the series of the same item and provider.
    std::vector<ores::marketdata::domain::market_series> series;
    /// The ids of the curve configs the party already holds.
    std::set<boost::uuids::uuid> config_ids;
};

/// A curve the party can bootstrap, by its config id and name.
struct party_curve {
    boost::uuids::uuid config_id;
    std::string name;
};

/**
 * @brief The rows that give one party its own copy of the system's curve blueprints.
 *
 * Only rows the party does not hold yet are written, so a second run writes nothing. A config
 * whose quotes have not reached the party is waiting, with the series it lacks named, and none of
 * its rows are written.
 */
struct party_curve_plan {
    std::vector<ores::marketdata::domain::market_series> series_to_write;
    std::vector<ores::refdata::domain::ir_curve_bootstrap_config> configs_to_write;
    std::vector<ores::refdata::domain::ir_curve_bootstrap_pillar> pillars_to_write;
    /// The configs the party holds once the rows above are written, in the system's order.
    std::vector<party_curve> ready;
    /// One line for each config that waits, naming the curve and the series it lacks.
    std::vector<std::string> waiting;
};

/**
 * @brief The id of a party's copy of a system row.
 *
 * The id is derived from the party and the system row, so every run names the same copy.
 */
[[nodiscard]] inline boost::uuids::uuid party_copy_id(const boost::uuids::uuid& party_id,
                                                      std::string_view kind,
                                                      const boost::uuids::uuid& system_id) {
    return boost::uuids::name_generator_sha1{party_id}(std::string(kind) + ":" +
                                                       boost::uuids::to_string(system_id));
}

/**
 * @brief Plans one party's copy of the system's curve blueprints.
 *
 * A curve is derived data, so each party bootstraps its own from the raw quotes its
 * subscriptions deliver into its own series. The copy keeps the system's conventions and pillars.
 * Each pillar reads the party's series of the same item from the same provider, and each config
 * writes its own output series under the party.
 */
[[nodiscard]] inline party_curve_plan plan_party_curves(const curve_blueprints& system,
                                                        const party_curve_holdings& party) {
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

    std::map<boost::uuids::uuid,
             std::vector<const ores::refdata::domain::ir_curve_bootstrap_pillar*>>
        pillars_of;
    for (const auto& p : system.pillars)
        pillars_of[p.bootstrap_config_id].push_back(&p);

    party_curve_plan plan;
    for (const auto& config : system.configs) {
        const auto config_id =
            party_copy_id(party.party_id, "ir_curve_bootstrap_config", config.id);
        if (party.config_ids.contains(config_id)) {
            plan.ready.push_back({config_id, config.name});
            continue;
        }

        const auto output = system_series.find(config.output_series_id);
        if (output == system_series.end()) {
            plan.waiting.push_back(config.name + ": the system holds no output series " +
                                   boost::uuids::to_string(config.output_series_id));
            continue;
        }

        std::vector<ores::refdata::domain::ir_curve_bootstrap_pillar> pillars;
        std::vector<std::string> lacking;
        for (const auto* p : pillars_of[config.id]) {
            const auto quotes = system_series.find(p->market_series_id);
            if (quotes == system_series.end()) {
                lacking.push_back("system series " + boost::uuids::to_string(p->market_series_id));
                continue;
            }
            const auto own =
                own_series.find({quotes->second->oresmd_uri, quotes->second->provider_code});
            if (own == own_series.end()) {
                lacking.push_back(quotes->second->provider_code + " " + quotes->second->oresmd_uri);
                continue;
            }
            auto copy = *p;
            copy.version = 0;
            copy.id = party_copy_id(party.party_id, "ir_curve_bootstrap_pillar", p->id);
            copy.party_id = party.party_id;
            copy.bootstrap_config_id = config_id;
            copy.market_series_id = own->second;
            pillars.push_back(std::move(copy));
        }
        if (!lacking.empty()) {
            std::set<std::string> distinct(lacking.begin(), lacking.end());
            std::string named;
            for (const auto& l : distinct)
                named += (named.empty() ? "" : ", ") + l;
            plan.waiting.push_back(config.name + ": no series of " + named);
            continue;
        }

        // The party's output series is the party's own bootstrap of the curve, so it is
        // labelled as the curve republish stamps a system curve: a bootstrap of the
        // party's own copy of the config. The system's row cannot be copied, because the
        // seed writes it observed and only its first republish stamps it. The copy of the
        // config is new, so it is stored as version 1, and the series names that version.
        auto series = *output->second;
        series.version = 0;
        series.id = party_copy_id(party.party_id, "market_series", series.id);
        series.party_id = party.party_id;
        series.derivation_kind = std::string(service::published_curve_set::curve_bootstrap_kind);
        series.derivation_config_id = config_id;
        series.derivation_config_version = 1;
        if (!own_ids.contains(series.id))
            plan.series_to_write.push_back(std::move(series));

        auto copy = config;
        copy.version = 0;
        copy.id = config_id;
        copy.party_id = party.party_id;
        copy.output_series_id =
            party_copy_id(party.party_id, "market_series", config.output_series_id);
        const auto party_copy_of = [&](const std::optional<boost::uuids::uuid>& id) {
            return id ? std::optional(
                            party_copy_id(party.party_id, "ir_curve_bootstrap_config", *id)) :
                        std::nullopt;
        };
        copy.discount_curve_config_id = party_copy_of(config.discount_curve_config_id);
        copy.foreign_anchor_config_id = party_copy_of(config.foreign_anchor_config_id);
        copy.index_curve_config_id = party_copy_of(config.index_curve_config_id);
        plan.configs_to_write.push_back(std::move(copy));
        for (auto& p : pillars)
            plan.pillars_to_write.push_back(std::move(p));
        plan.ready.push_back({config_id, config.name});
    }

    // A curve discounted off another can be written only once that curve exists. Dropping one
    // config can strand another that discounts off it, so the pass repeats until nothing moves.
    for (bool dropped = true; dropped;) {
        dropped = false;
        std::set<boost::uuids::uuid> available(party.config_ids);
        for (const auto& c : plan.configs_to_write)
            available.insert(c.id);
        for (auto it = plan.configs_to_write.begin(); it != plan.configs_to_write.end();) {
            if (std::ranges::all_of(curve_inputs_of(*it),
                                    [&](const auto& id) { return available.contains(id); })) {
                ++it;
                continue;
            }
            const auto id = it->id;
            const auto output = it->output_series_id;
            std::erase_if(plan.pillars_to_write,
                          [&](const auto& p) { return p.bootstrap_config_id == id; });
            std::erase_if(plan.series_to_write, [&](const auto& s) { return s.id == output; });
            std::erase_if(plan.ready, [&](const auto& r) { return r.config_id == id; });
            plan.waiting.push_back(it->name + ": a curve it reads is not written yet");
            it = plan.configs_to_write.erase(it);
            dropped = true;
        }
    }

    // A config must land after the one it discounts off: as each row is written the store
    // checks that a projection names an active FUNDING config, and a batch that named the
    // projection first was refused. The system states its configs in name order, which is not
    // that order -- USD-LIBOR-1M comes before USD-SOFR-FOMC -- so the batch is sorted here.
    std::vector<ores::refdata::domain::ir_curve_bootstrap_config> ordered;
    ordered.reserve(plan.configs_to_write.size());
    std::set<boost::uuids::uuid> placed(party.config_ids.begin(), party.config_ids.end());
    for (bool moved = true; moved && !plan.configs_to_write.empty();) {
        moved = false;
        for (auto it = plan.configs_to_write.begin(); it != plan.configs_to_write.end();) {
            if (!std::ranges::all_of(curve_inputs_of(*it),
                                     [&](const auto& id) { return placed.contains(id); })) {
                ++it;
                continue;
            }
            placed.insert(it->id);
            ordered.push_back(std::move(*it));
            it = plan.configs_to_write.erase(it);
            moved = true;
        }
    }
    // The drop pass above removes every config whose funding curve the batch does not
    // hold and names it among the waiting ones, so nothing can be left over here. If
    // something ever were, writing it out of order would only make the store refuse
    // the batch, so the remainder is dropped rather than appended.
    plan.configs_to_write = std::move(ordered);
    return plan;
}

}

#endif
