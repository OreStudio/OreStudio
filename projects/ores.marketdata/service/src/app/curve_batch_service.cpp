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
#include "../fx_spot_reader.hpp"
#include "../published_curve.hpp"
#include "ores.database/domain/context.hpp"
#include "ores.logging/logger.hpp"
#include "ores.marketdata.core/messaging/party_curve_blueprints.hpp"
#include "ores.marketdata.core/service/published_curve_set.hpp"
#include "ores.refdata.core/mapping/quant_codes.hpp"
#include "ores.refdata.core/repository/currency_pair_convention_repository.hpp"
#include "ores.refdata.core/repository/ir_curve_bootstrap_config_repository.hpp"
#include "ores.refdata.core/repository/ir_curve_bootstrap_pillar_repository.hpp"
#include <boost/uuid/uuid_io.hpp>
#include <algorithm>
#include <map>
#include <optional>
#include <stdexcept>
#include <utility>
#include <variant>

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

/// A curve another curve of the batch reads, and the config that builds it.
struct input_curve final {
    ir_curve_bootstrap_config config;
    std::vector<bootstrapped_point> points;
};

/// The curve a config names as an input, built earlier in this batch or read as it was
/// published; or why it cannot be read at the instant the batch states.
std::variant<input_curve, std::string>
read_input_curve(const boost::uuids::uuid& id,
                 const std::string& reader,
                 const std::string& relation,
                 const batch_state& batch,
                 const curve_republish_refdata_context& refctx) {
    input_curve out;
    if (const auto it = batch.catalogue.find(id); it != batch.catalogue.end())
        out.config = *it->second;
    else
        out.config = read_one_config(batch.ctx, id);
    const auto said = "curve '" + reader + "' " + relation + " '" + out.config.name + "', ";

    if (const auto solved = batch.solved.find(id); solved != batch.solved.end()) {
        // Built earlier in this batch, so the reader reads the instant the batch
        // states rather than whatever an earlier firing published.
        out.points = anchor_curve(solved->second, batch.horizon);
        return out;
    }
    // Part of this firing and not built, so the pair cannot be published: the set
    // the reader would read is the one in use, which is not what the firing states.
    if (batch.catalogue.contains(id))
        return said + "which this firing did not build";

    // Outside the firing, the curve is read as it was published. A stored set leaves
    // out its own reference date, where the discount factor is one by definition, so
    // the curve is anchored before it is judged: the reader may hold a pillar shorter
    // than the input's first one.
    if (const auto published = ores::marketdata::service::published_curve_set::read(
            batch.ctx, out.config.output_series_id, batch.as_of))
        out.points = discount_curve_of(published->points, refctx);
    if (out.points.empty())
        return said + "which has published nothing yet";
    out.points = anchor_curve(std::move(out.points), batch.horizon);
    return out;
}

/// What a curve placed against another currency reads, and the series it read them from. The
/// engine's input points at the curves held here, so it is filled once this is in place.
struct cross_currency_inputs final {
    std::vector<bootstrapped_point> foreign;
    std::vector<bootstrapped_point> index;
    ores::analytics::quant::service::cross_currency_curves curves;
    std::vector<std::string> sources;
};

std::variant<cross_currency_inputs, std::string>
read_cross_currency_inputs(const ir_curve_bootstrap_config& config,
                           const batch_state& batch,
                           const curve_republish_refdata_context& refctx) {
    cross_currency_inputs out;
    auto foreign = read_input_curve(
        *config.foreign_anchor_config_id, config.name, "is placed against", batch, refctx);
    if (auto* why = std::get_if<std::string>(&foreign))
        return *why;
    auto& foreign_read = std::get<input_curve>(foreign);
    out.foreign = std::move(foreign_read.points);
    out.sources.push_back(boost::uuids::to_string(foreign_read.config.output_series_id));

    if (config.index_curve_config_id) {
        auto index = read_input_curve(*config.index_curve_config_id,
                                      config.name,
                                      "projects its basis leg off",
                                      batch,
                                      refctx);
        if (auto* why = std::get_if<std::string>(&index))
            return *why;
        auto& index_read = std::get<input_curve>(index);
        out.index = std::move(index_read.points);
        out.sources.push_back(boost::uuids::to_string(index_read.config.output_series_id));
    }

    // The market quotes a pair in one direction only, so the spot is looked up both
    // ways and the engine is told which currency is the base.
    const auto& domestic = config.currency_code;
    const auto& foreign_currency = foreign_read.config.currency_code;
    fx_pair_codes pair{.base = foreign_currency, .quote = domestic};
    auto spot = find_spot(batch.ctx, pair, batch.as_of, config.party_id);
    if (!spot) {
        pair = {.base = domestic, .quote = foreign_currency};
        spot = find_spot(batch.ctx, pair, batch.as_of, config.party_id);
        out.curves.domestic_is_base = true;
    }
    if (!spot)
        return "curve '" + config.name + "' has no spot of " + domestic + " against " +
               foreign_currency;

    ores::refdata::repository::currency_pair_convention_repository convention_repo;
    const auto conventions = convention_repo.read_latest(batch.ctx, pair.base + "/" + pair.quote);
    if (conventions.empty() || conventions.front().pip_factor <= 0.0)
        return "curve '" + config.name + "' has no pip factor for " + pair.base + "/" + pair.quote;

    out.curves.fx_spot = spot->value;
    // A pip is the price move one forward point stands for, so a quote of points is
    // divided by the number of pips in one unit of the price.
    out.curves.fx_points_scale = 1.0 / conventions.front().pip_factor;
    out.sources.push_back(spot->series_id);
    return out;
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

            auto funding = read_input_curve(
                *config.discount_curve_config_id, config.name, "discounts off", batch, refctx);
            if (auto* why = std::get_if<std::string>(&funding)) {
                out.state = prepared_state::deferred;
                out.reason = *why;
                return out;
            }
            auto& read = std::get<input_curve>(funding);
            funding_name = read.config.name;
            sources.push_back(boost::uuids::to_string(read.config.output_series_id));
            discount_curve = std::move(read.points);
        }

        std::optional<cross_currency_inputs> cross;
        if (config.foreign_anchor_config_id) {
            auto inputs = read_cross_currency_inputs(config, batch, refctx);
            if (auto* why = std::get_if<std::string>(&inputs)) {
                out.state = prepared_state::deferred;
                out.reason = *why;
                return out;
            }
            cross = std::move(std::get<cross_currency_inputs>(inputs));
            sources.insert(sources.end(), cross->sources.begin(), cross->sources.end());
            cross->curves.foreign_discount = &cross->foreign;
            if (!cross->index.empty())
                cross->curves.domestic_projection = &cross->index;
        }

        out.points =
            quant::curve_bootstrap_engine::bootstrap(batch.horizon,
                                                     bootstrap_pillars,
                                                     day_count_convention,
                                                     interpolation_method,
                                                     is_projection ? &discount_curve : nullptr,
                                                     cross ? &cross->curves : nullptr);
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
        out.reason =
            funding_name.empty() ?
                "curve '" + config.name + "' reads a curve that does not cover it: " + e.what() :
                "curve '" + config.name + "' discounts off '" + funding_name +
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
        for (const auto& input : ores::marketdata::messaging::curve_inputs_of(config))
            if (catalogue.contains(input))
                node.inputs.push_back(boost::uuids::to_string(input));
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
