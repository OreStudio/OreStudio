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
#include "ores.marketdata.service/app/curve_batch_service.hpp"
#include "../curve_pillar_reader.hpp"
#include "../published_curve.hpp"
#include "ores.database/domain/context.hpp"
#include "ores.logging/logger.hpp"
#include "ores.marketdata.core/service/published_curve_set.hpp"
#include "ores.refdata.core/mapping/quant_codes.hpp"
#include "ores.refdata.core/repository/ir_curve_bootstrap_config_repository.hpp"
#include "ores.refdata.core/repository/ir_curve_bootstrap_pillar_repository.hpp"
#include <boost/uuid/uuid_io.hpp>
#include <algorithm>
#include <map>
#include <optional>
#include <stdexcept>
#include <utility>

namespace ores::marketdata::service::app {

namespace {

using ores::analytics::quant::service::bootstrapped_point;
using ores::refdata::domain::ir_curve_bootstrap_config;
using ores::refdata::domain::ir_curve_bootstrap_pillar;

auto& curve_batch_lg() {
    using namespace ores::logging;
    static auto instance = make_logger("ores.marketdata.service.curve_batch_service");
    return instance;
}

/// The catalogue of a batch, and everything it read, so one curve is solved
/// without reaching the store behind the batch's own reads.
struct batch_state final {
    const ores::database::context& ctx;
    const curve_refdata_snapshot& refdata;
    const curve_market_snapshot& market;
    std::chrono::year_month_day horizon;
    /// The instant the batch reads its market at.
    std::chrono::system_clock::time_point as_of;
    const std::map<boost::uuids::uuid, const ir_curve_bootstrap_config*>& catalogue;
    /// The points of each curve solved before this one, by the config that solved them.
    const std::map<boost::uuids::uuid, std::vector<bootstrapped_point>>& solved;
};

/// A config the catalogue does not hold, read so a projection can still name
/// the set it discounts off.
ir_curve_bootstrap_config read_one_config(const ores::database::context& ctx,
                                          const boost::uuids::uuid& config_id) {
    ores::refdata::repository::ir_curve_bootstrap_config_repository repo;
    auto configs = repo.read_latest(ctx, boost::uuids::to_string(config_id));
    if (configs.empty())
        throw std::invalid_argument("curve_batch_service: bootstrap config not found: " +
                                    boost::uuids::to_string(config_id));
    return configs.front();
}

/// Solves one curve of the batch, out of the inputs the batch already read.
prepared_curve solve_curve(const ir_curve_bootstrap_config& config,
                           const std::vector<ir_curve_bootstrap_pillar>& pillars,
                           const batch_state& batch) {
    namespace quant = ores::analytics::quant::service;

    prepared_curve out;
    out.config = config;
    out.as_of = batch.as_of;

    if (pillars.empty()) {
        out.state = prepared_state::failed;
        out.reason = "curve '" + config.name + "' has no pillars, so there is no grid to bootstrap";
        return out;
    }

    std::string funding_name;
    try {
        const auto refctx =
            build_refdata_context(batch.refdata, batch.horizon, config.tenor_convention_code);
        const auto raw = read_pillar_rates(batch.market, pillars, refctx);

        // Readiness is a question about data, not about order: a pillar whose
        // series has published nothing at this instant keeps the curve out of this
        // pass, and says so, rather than failing the bootstrap on a grid it did not
        // read.
        for (const auto& pillar : pillars) {
            if (!raw.rates_by_point_id.contains(pillar.end_tenor_code)) {
                out.state = prepared_state::deferred;
                out.reason = "curve '" + config.name + "' has no quote for pillar '" +
                             pillar.end_tenor_code + "'";
                return out;
            }
        }

        const auto bootstrap_pillars =
            resolve_bootstrap_pillars(pillars, refctx, raw.rates_by_point_id);
        const auto day_count_convention =
            ores::refdata::mapping::parse_day_count_convention_code(config.day_count_convention);
        const auto interpolation_method =
            ores::refdata::mapping::parse_interpolation_method_code(config.interpolation_method);

        const bool is_projection = config.curve_family_role == "PROJECTION";
        std::vector<bootstrapped_point> discount_curve;
        std::vector<std::string> sources = raw.series_ids;

        if (is_projection) {
            // A projection discounts off a funding curve, so a projection naming none
            // is a config the schema refuses: say so rather than discount off nothing.
            if (!config.discount_curve_config_id)
                throw std::invalid_argument(
                    "curve_batch_service: PROJECTION bootstrap config names no discount "
                    "curve: " +
                    boost::uuids::to_string(config.id));

            const auto funding_id = *config.discount_curve_config_id;
            std::optional<ir_curve_bootstrap_config> unlisted;
            const ir_curve_bootstrap_config* funding = nullptr;
            if (const auto it = batch.catalogue.find(funding_id); it != batch.catalogue.end())
                funding = it->second;
            else {
                unlisted = read_one_config(batch.ctx, funding_id);
                funding = &*unlisted;
            }
            funding_name = funding->name;
            sources.push_back(boost::uuids::to_string(funding->output_series_id));

            if (const auto solved_funding = batch.solved.find(funding_id);
                solved_funding != batch.solved.end()) {
                // The funding curve built earlier in this batch, so its grid is in
                // memory and the projection reads the instant the batch states
                // rather than whatever an earlier firing published.
                discount_curve = anchor_curve(solved_funding->second, batch.horizon);
            } else if (batch.catalogue.contains(funding_id)) {
                // The funding curve is part of this firing and did not build, so the
                // pair cannot be published: the set this projection would read is the
                // one in use, which is not what the firing states.
                out.state = prepared_state::deferred;
                out.reason = "curve '" + config.name + "' discounts off '" + funding->name +
                             "', which this firing did not build";
                return out;
            } else {
                // A funding curve outside the firing is read as it was published:
                // the firing's snapshot holds every candidate's points as well.
                if (const auto published = ores::marketdata::service::published_curve_set::read(
                        batch.ctx, funding->output_series_id, batch.as_of))
                    discount_curve = discount_curve_of(published->points, refctx);
                if (discount_curve.empty()) {
                    out.state = prepared_state::deferred;
                    out.reason = "curve '" + config.name + "' discounts off '" + funding->name +
                                 "', which has published nothing yet";
                    return out;
                }
                // A stored set leaves out its own reference date, where the discount
                // factor is one by definition, so the curve is anchored before it is
                // judged: a projection may hold a pillar shorter than the funding
                // curve's first one, and that pillar lies between the reference date
                // and the first point.
                discount_curve = anchor_curve(std::move(discount_curve), batch.horizon);
            }
        }

        out.points =
            quant::curve_bootstrap_engine::bootstrap(batch.horizon,
                                                     bootstrap_pillars,
                                                     day_count_convention,
                                                     interpolation_method,
                                                     is_projection ? &discount_curve : nullptr);
        out.state = prepared_state::solved;
        out.health_pillars = curve_pillars_of(out.points,
                                              raw.observed_at_by_point_id,
                                              day_count_convention,
                                              batch.horizon,
                                              batch.as_of);

        // A pillar read from the grid names the same series as its neighbours, and a
        // provenance list that repeats one id says less than one that names it once.
        for (const auto& id : sources)
            if (std::ranges::find(out.source_series_ids, id) == out.source_series_ids.end())
                out.source_series_ids.push_back(id);
        return out;
    } catch (const quant::discount_curve_required_error& e) {
        // The funding curve has solved, and it still does not span a pillar's dates.
        // The next firing reads the same pair and refuses it the same way, so this is
        // a break in the pair, not an input that has not arrived: it is reported as
        // one.
        out.state = prepared_state::failed;
        out.reason = "curve '" + config.name + "' discounts off '" + funding_name +
                     "', which does not cover it: " + e.what();
        return out;
    } catch (const std::exception& e) {
        out.state = prepared_state::failed;
        out.reason = e.what();
        return out;
    }
}

}

curve_batch_result curve_batch_service::build(const ores::database::context& ctx,
                                              const std::vector<ir_curve_bootstrap_config>& configs,
                                              std::chrono::system_clock::time_point as_of) {
    curve_batch_result out;

    std::map<boost::uuids::uuid, const ir_curve_bootstrap_config*> catalogue;
    std::map<std::string, const ir_curve_bootstrap_config*> by_key;
    for (const auto& config : configs) {
        catalogue.emplace(config.id, &config);
        by_key.emplace(boost::uuids::to_string(config.id), &config);
    }

    // An edge is declared only to a curve this batch builds: a funding curve the
    // caller does not build is read from its published set, so it is an input the
    // projection depends on but not one the plan can order.
    std::vector<curve_build_node> nodes;
    nodes.reserve(configs.size());
    for (const auto& config : configs) {
        curve_build_node node;
        node.id = boost::uuids::to_string(config.id);
        if (config.discount_curve_config_id && catalogue.contains(*config.discount_curve_config_id))
            node.inputs.push_back(boost::uuids::to_string(*config.discount_curve_config_id));
        nodes.push_back(std::move(node));
    }

    const auto planned = plan_curve_builds(nodes);
    if (!planned) {
        out.refusal = planned.error();
        return out;
    }

    const auto horizon = std::chrono::floor<std::chrono::days>(as_of);
    const auto refdata = read_refdata_snapshot(ctx);
    const auto market = read_market_snapshot(ctx, as_of);

    // The tenant's pillars, kept to the curves this batch builds: one read for the
    // set, so the read stops growing with the curves.
    ores::refdata::repository::ir_curve_bootstrap_pillar_repository pillar_repo;
    std::map<boost::uuids::uuid, std::vector<ir_curve_bootstrap_pillar>> pillars;
    for (auto& pillar : pillar_repo.read_latest(ctx))
        if (const auto owner = catalogue.find(pillar.bootstrap_config_id); owner != catalogue.end())
            pillars[pillar.bootstrap_config_id].push_back(std::move(pillar));

    std::map<boost::uuids::uuid, std::vector<bootstrapped_point>> solved;
    batch_state state{.ctx = ctx,
                      .refdata = refdata,
                      .market = market,
                      .horizon = horizon,
                      .as_of = as_of,
                      .catalogue = catalogue,
                      .solved = solved};

    // Every edge the plan was given names a curve of this batch, so no node can be
    // left out of a level: a funding curve that is not in the catalogue is read
    // from its published set instead, and one the store does not hold either fails
    // the curve that names it.
    const std::vector<ir_curve_bootstrap_pillar> no_pillars;
    for (const auto& level : planned->levels) {
        // The level states which curves may be solved together, not the order they
        // are reported in, so the caller's own order is kept for the answer.
        for (const auto& config : configs) {
            const auto id = boost::uuids::to_string(config.id);
            if (std::ranges::find(level, id) == level.end())
                continue;

            const auto found = pillars.find(config.id);
            auto outcome =
                solve_curve(config, found == pillars.end() ? no_pillars : found->second, state);
            if (outcome.state == prepared_state::solved)
                solved.emplace(config.id, outcome.points);
            else
                ORES_LOG_SEV(curve_batch_lg(), info)
                    << "Curve '" << outcome.config.name << "' as of " << as_of
                    << " did not build: '" << outcome.reason << "'";
            out.outcomes.push_back(std::move(outcome));
        }
    }

    return out;
}

}
