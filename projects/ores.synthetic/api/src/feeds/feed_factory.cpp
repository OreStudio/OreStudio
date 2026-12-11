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
#include "ores.synthetic.api/feeds/feed_factory.hpp"
#include <stdexcept>

namespace ores::synthetic::feed {

void feed_factory::register_kind(std::string kind, builder b) {
    builders_[std::move(kind)] = std::move(b);
}

std::shared_ptr<ores::marketdata::domain::i_feed> feed_factory::make(
    const std::string& kind, const feed_build_context& ctx, const feed_build_input& input) const {
    const auto it = builders_.find(kind);
    if (it == builders_.end())
        throw std::invalid_argument("feed_factory: no builder registered for kind '" + kind + "'");
    try {
        return it->second(ctx, input);
    } catch (const std::bad_variant_access& e) {
        throw std::invalid_argument("feed_factory: input is not the build input for kind '" + kind +
                                    "': " + e.what());
    }
}

std::vector<std::string> feed_factory::kinds() const {
    std::vector<std::string> out;
    out.reserve(builders_.size());
    for (const auto& [kind, _] : builders_)
        out.push_back(kind);
    return out;
}

namespace {

std::shared_ptr<ores::marketdata::domain::i_feed> build_fx_spot(const feed_build_context& ctx,
                                                                const feed_build_input& input) {
    const auto& in = std::get<fx_spot_feed_build_input>(input);
    auto feed = make_fx_spot_feed(ctx.nats,
                                  ctx.auth_nats,
                                  in.config,
                                  in.components,
                                  in.fixing_items,
                                  in.policy,
                                  in.variance_calibration,
                                  ctx.market,
                                  in.adapter,
                                  ctx.clock.get());
    if (const auto spot = std::dynamic_pointer_cast<fx_spot_feed>(feed))
        spot->set_watch(ctx.watch);
    return feed;
}

std::shared_ptr<ores::marketdata::domain::i_feed>
build_derived_fixing(const feed_build_context& ctx, const derived_fixing_feed_build_input& in);

std::shared_ptr<ores::marketdata::domain::i_feed> build_ir_curve(const feed_build_context& ctx,
                                                                 const feed_build_input& input) {
    // One kind, two nodes: a curve feed that runs a process, or a derived index that
    // states the fixings of one index from its currency's overnight curve.
    if (const auto* derived = std::get_if<derived_fixing_feed_build_input>(&input))
        return build_derived_fixing(ctx, *derived);
    const auto& in = std::get<ir_curve_feed_build_input>(input);
    std::optional<ir_curve_start> start;
    if (in.config.price_source == "fixing")
        start = resolve_ir_start(ctx.auth_nats, in.config, in.policy, ctx.clock.get());
    auto feed = make_ir_curve_feed(ctx.nats,
                                   in.config,
                                   in.entries,
                                   in.values,
                                   in.definitions,
                                   in.refctx,
                                   ctx.market,
                                   in.adapter_targets,
                                   std::move(start));
    if (const auto curve = std::dynamic_pointer_cast<ir_curve_feed>(feed))
        curve->set_watch(ctx.watch);
    return feed;
}

std::shared_ptr<ores::marketdata::domain::i_feed>
build_derived_fixing(const feed_build_context& ctx, const derived_fixing_feed_build_input& in) {
    return std::make_shared<index_fixing_feed>(
        ctx.nats,
        index_fixing_feed_input{.source_name = in.source_name,
                                .target = in.target,
                                .item = in.item,
                                .level_codes = {},
                                .derived = in.rule,
                                .when = {},
                                .run_seed = ctx.market.loop().run_seed(),
                                .held = in.held,
                                .starved = in.starved},
        ctx.market);
}

std::shared_ptr<ores::marketdata::domain::i_feed>
build_fx_vol_surface(const feed_build_context& ctx, const feed_build_input& input) {
    const auto& in = std::get<fx_vol_surface_feed_build_input>(input);
    auto feed = std::make_shared<fx_vol_surface_feed>(ctx.nats,
                                                      in.config.source_name,
                                                      std::string("synthetic.v1.ops.tick.") +
                                                          in.config.source_name,
                                                      in,
                                                      ctx.market.loop().run_seed(),
                                                      ctx.market,
                                                      in.config.sensitivity,
                                                      to_arrival_spec(in.config));
    feed->set_journal(ctx.journal);
    feed->set_watch(ctx.watch);
    return feed;
}

std::shared_ptr<ores::marketdata::domain::i_feed>
build_swaption_vol_surface(const feed_build_context& ctx, const feed_build_input& input) {
    const auto& in = std::get<swaption_vol_surface_feed_build_input>(input);
    auto feed = std::make_shared<swaption_vol_surface_feed>(ctx.nats,
                                                            in.config.source_name,
                                                            std::string("synthetic.v1.ops.tick.") +
                                                                in.config.source_name,
                                                            in,
                                                            ctx.market.loop().run_seed(),
                                                            ctx.market,
                                                            in.config.sensitivity,
                                                            to_arrival_spec(in.config));
    feed->set_journal(ctx.journal);
    feed->set_watch(ctx.watch);
    return feed;
}

std::shared_ptr<ores::marketdata::domain::i_feed>
build_cap_floor_vol_surface(const feed_build_context& ctx, const feed_build_input& input) {
    const auto& in = std::get<cap_floor_vol_surface_feed_build_input>(input);
    auto feed = std::make_shared<cap_floor_vol_surface_feed>(ctx.nats,
                                                             in.config.source_name,
                                                             std::string("synthetic.v1.ops.tick.") +
                                                                 in.config.source_name,
                                                             in,
                                                             ctx.market.loop().run_seed(),
                                                             ctx.market,
                                                             in.config.sensitivity,
                                                             to_arrival_spec(in.config));
    feed->set_journal(ctx.journal);
    feed->set_watch(ctx.watch);
    return feed;
}

} // namespace


ores::analytics::quant::domain::arrival_spec
to_arrival_spec(const ores::synthetic::domain::fx_vol_surface_feed& config) {
    return {.mode = config.arrival_mode,
            .ticks_per_hour = static_cast<double>(config.ticks_per_hour),
            .branching_ratio = config.branching_ratio,
            .decay = config.decay};
}

ores::analytics::quant::domain::arrival_spec
to_arrival_spec(const ores::synthetic::domain::swaption_vol_surface_feed& config) {
    return {.mode = config.arrival_mode,
            .ticks_per_hour = static_cast<double>(config.ticks_per_hour),
            .branching_ratio = config.branching_ratio,
            .decay = config.decay};
}

ores::analytics::quant::domain::arrival_spec
to_arrival_spec(const ores::synthetic::domain::cap_floor_vol_surface_feed& config) {
    return {.mode = config.arrival_mode,
            .ticks_per_hour = static_cast<double>(config.ticks_per_hour),
            .branching_ratio = config.branching_ratio,
            .decay = config.decay};
}

ores::analytics::quant::domain::arrival_spec
to_arrival_spec(const ores::synthetic::domain::fx_spot_generation_config& config) {
    return {.mode = config.arrival_mode,
            .ticks_per_hour = static_cast<double>(config.ticks_per_hour),
            .branching_ratio = config.branching_ratio,
            .decay = config.decay};
}

ores::analytics::quant::domain::arrival_spec
to_arrival_spec(const ores::synthetic::domain::ir_curve_generation_config& config) {
    return {.mode = config.arrival_mode,
            .ticks_per_hour = static_cast<double>(config.ticks_per_hour),
            .branching_ratio = config.branching_ratio,
            .decay = config.decay};
}

feed_factory make_default_feed_factory() {
    feed_factory factory;
    factory.register_kind(std::string(fx_spot_feed_kind), build_fx_spot);
    factory.register_kind(std::string(ir_curve_feed_kind), build_ir_curve);
    factory.register_kind(std::string(fx_vol_surface_feed_kind), build_fx_vol_surface);
    factory.register_kind(std::string(swaption_vol_surface_feed_kind), build_swaption_vol_surface);
    factory.register_kind(std::string(cap_floor_vol_surface_feed_kind),
                          build_cap_floor_vol_surface);
    return factory;
}

const feed_factory& default_feed_factory() {
    static const feed_factory factory = make_default_feed_factory();
    return factory;
}

}
