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
#ifndef ORES_SYNTHETIC_API_FEEDS_FEED_FACTORY_HPP
#define ORES_SYNTHETIC_API_FEEDS_FEED_FACTORY_HPP

#include "fx_spot_feed.hpp"
#include "fx_vol_surface_feed.hpp"
#include "index_fixing_feed.hpp"
#include "ir_curve_feed.hpp"
#include "ores.analytics.quant/math/rng_stream.hpp"
#include "ores.marketdata.api/domain/i_feed.hpp"
#include "ores.marketdata.api/domain/market_clock.hpp"
#include "ores.nats/service/client.hpp"
#include "ores.nats/service/nats_client.hpp"
#include "ores.synthetic.api/export.hpp"
#include "ores.synthetic.api/feeds/cap_floor_vol_surface_feed.hpp"
#include "ores.synthetic.api/feeds/latent_checks.hpp"
#include "ores.synthetic.api/feeds/node_journal.hpp"
#include "ores.synthetic.api/feeds/swaption_vol_surface_feed.hpp"
#include <chrono>
#include <cstdint>
#include <expected>
#include <functional>
#include <map>
#include <memory>
#include <optional>
#include <set>
#include <string>
#include <string_view>
#include <variant>
#include <vector>

namespace ores::synthetic::feed {

// Kind strings (fx_spot_feed_kind, ir_curve_feed_kind) live in their producer headers and are
// registered by make_default_feed_factory(). A producer's kind is the asset-class discriminator
// of the factory seam: the control-plane passes it (or derives it from the config table) to
// select the builder, and i_feed::kind() exposes it.

/**
 * @brief The stream a feed's price process draws from: keyed by the run seed, the series
 * its source names, and the price purpose.
 *
 * A feed's prices are then a function of the run seed, as its arrivals are, and two runs
 * with one seed publish the same prices for a series.
 */
inline ores::analytics::quant::math::rng_stream price_stream_for(std::uint64_t run_seed,
                                                                 std::string_view source_name) {
    using namespace ores::analytics::quant::math;
    return rng_stream(stream_key{
        .run_seed = run_seed, .series = series_key(source_name), .purpose = draw_purpose::price});
}

/**
 * @brief The days the market already holds of an item, up to a date.
 *
 * A feed states a history only when the market holds none of the item, so every caller
 * that can build a fixing feed asks this first.
 */
using fixing_held_reader =
    std::function<std::expected<std::set<std::chrono::year_month_day>, std::string>(
        const std::string& item, std::chrono::year_month_day to)>;

/**
 * @brief Shared inputs every producer builder needs, gathered once by the caller (application
 * auto-start, control-plane handlers) and passed to every factory::make() call.
 */
struct feed_build_context final {
    ores::nats::service::client& nats;
    /// The service's own identity. A feed reads its fixings as the system tenant through it.
    ores::nats::service::nats_client& auth_nats;
    /// The clock every feed asks for the date it starts from, so no two feeds start from two days.
    std::shared_ptr<const ores::marketdata::domain::market_clock> clock =
        std::make_shared<ores::marketdata::domain::system_market_clock>();
    /// The run's one market: its loop decides when every feed ticks, and its values are
    /// what the feeds publish for each other.
    ores::analytics::quant::service::run_market& market;
    /// Where a feed says what happens to it and why; none by default.
    std::shared_ptr<node_journal> journal = {};
    /// Where a feed states its latent values as it ticks; none by default.
    std::shared_ptr<latent_watch> watch = {};
    /**
     * Whether the node of this name publishes nothing, because an operator stopped it or
     * one of its inputs did. None means every node is assumed to run, which is what a test
     * that drives one feed wants.
     */
    std::function<bool(const std::string& node_name)> node_halted = {};
    /**
     * The days the market already holds of an item, which a node built by hand asks before
     * it states a history. None means the feed cannot tell, and it states one.
     */
    fixing_held_reader held_by_item = {};
};

/**
 * @brief The adapter a feed publishes through: a source of the catalogue and its provider.
 *
 * A feed publishes as an adapter of its collection's provider, so the market data ingest maps,
 * stores and delivers its ticks. An empty id means the feed publishes as a producer with no
 * adapter, which only a feed built outside a catalogue collection does.
 */
struct feed_adapter final {
    /// The name of the source, which is the adapter id the ingest reads. Empty means none.
    std::string id;
    /// The provider whose notation writes the ids the feed quotes.
    std::string provider_code;

    [[nodiscard]] bool has_adapter() const {
        return !id.empty();
    }
};

/**
 * @brief Build inputs for the FX spot producer: its persisted config plus the gmm_component
 * rows that define the mixture process.
 */

/**
 * @brief The arrival spec a config row names.
 *
 * The four arrival columns travel together from the row to the factory. One
 * helper per entity keeps the mapping in a single place: a new column reaches
 * every feed by changing this function, not each builder.
 */
ORES_SYNTHETIC_API_EXPORT ores::analytics::quant::domain::arrival_spec
to_arrival_spec(const ores::synthetic::domain::fx_spot_generation_config& config);
ORES_SYNTHETIC_API_EXPORT ores::analytics::quant::domain::arrival_spec
to_arrival_spec(const ores::synthetic::domain::ir_curve_generation_config& config);
ORES_SYNTHETIC_API_EXPORT ores::analytics::quant::domain::arrival_spec
to_arrival_spec(const ores::synthetic::domain::fx_vol_surface_feed& config);
ORES_SYNTHETIC_API_EXPORT ores::analytics::quant::domain::arrival_spec
to_arrival_spec(const ores::synthetic::domain::swaption_vol_surface_feed& config);
ORES_SYNTHETIC_API_EXPORT ores::analytics::quant::domain::arrival_spec
to_arrival_spec(const ores::synthetic::domain::cap_floor_vol_surface_feed& config);

struct fx_spot_feed_build_input final {
    ores::synthetic::domain::fx_spot_generation_config config;
    std::vector<ores::synthetic::domain::gmm_component> components;
    /// Set when the generator serves an adapter: the vendor id it quotes and the subject it uses.
    std::optional<adapter_target> adapter;
    /// The fixings a config whose price source is "fixing" may start from, in any order.
    std::vector<ores::synthetic::domain::fx_spot_fixing_item> fixing_items;
    /// The policy the feed calibrates under: its class policy or the defaults, with its own window.
    feed::calibration_policy policy;
    /// The variance calibration the config names, as stored; absent when it names none.
    std::optional<ores::synthetic::domain::variance_calibration> variance_calibration;
};

/**
 * @brief Build inputs for the IR curve producer: its persisted config, the template-entry and
 * parameter-value rows grouped by the caller, the parameter-definitions catalogue, the refdata
 * context resolved for the config's tenor convention, and the adapter target of each pillar.
 */
struct ir_curve_feed_build_input final {
    ores::synthetic::domain::ir_curve_generation_config config;
    std::vector<ores::synthetic::domain::ir_curve_template_entry> entries;
    std::vector<ores::synthetic::domain::ir_curve_generation_config_process_parameter_value> values;
    std::vector<ores::synthetic::domain::yield_curve_process_parameter_definition> definitions;
    ir_curve_refdata_context refctx;
    /**
     * @brief The adapter id each pillar quotes, or empty when the generator runs without an
     * adapter.
     *
     * One curve is one generator for every pillar, so the targets travel as a set and each names
     * the pillar it belongs to. A set that leaves a pillar without a target is refused when the
     * generator is built, since a pillar with no id has nowhere to publish.
     */
    std::vector<ir_pillar_quote_target> adapter_targets;
    /// The IR class policy a curve of price source "fixing" starts under.
    feed::calibration_policy policy;
};

/**
 * @brief Build inputs for a derived index: the one fixing it states, and where it publishes.
 *
 * A derived index runs no curve and no process. Its node states the fixings of one
 * index from the currency's overnight curve, under the provider that owns the
 * computation, so the node is startable and stoppable like any other.
 */
struct derived_fixing_feed_build_input final {
    /// The node's name, and the source the fixing generator publishes as.
    std::string source_name;
    /// The fixing's oresmd address, which the generator states each day.
    std::string item;
    /// The fixing the node states, and the adapter id it publishes through.
    adapter_target target;
    /// The rule that states its rate from the overnight curve.
    derived_fixing rule;
    /// Whether the node is starved, so it states no fixing while its curve does not run.
    std::function<bool()> starved;
    /// The days the market already holds of the item up to a date, so a history restated
    /// after a restart leaves the days it stated before.
    fixing_held_reader held;
};

/**
 * @brief One of the per-kind build inputs, discriminated by the kind string passed to make().
 */
using feed_build_input = std::variant<fx_spot_feed_build_input,
                                      ir_curve_feed_build_input,
                                      fx_vol_surface_feed_build_input,
                                      swaption_vol_surface_feed_build_input,
                                      cap_floor_vol_surface_feed_build_input,
                                      derived_fixing_feed_build_input>;

/**
 * @brief Maps a feed kind to the producer builder that constructs that kind from its persisted
 * configuration -- the factory seam the original FX PoC architecture doc specified (open design
 * question 8): control-plane and lifecycle code request a producer by kind and never name a
 * concrete producer class. A new asset class is a config table, a producer behind i_feed, and
 * one registration.
 */
class ORES_SYNTHETIC_API_EXPORT feed_factory final {
public:
    using builder = std::function<std::shared_ptr<ores::marketdata::domain::i_feed>(
        const feed_build_context&, const feed_build_input&)>;

    /**
     * @brief Register a producer builder under its kind string. Registering an existing kind
     * replaces that kind's builder.
     */
    void register_kind(std::string kind, builder b);

    /**
     * @brief Construct a producer of @p kind from @p input under @p ctx.
     *
     * @throws std::invalid_argument if no builder is registered for @p kind, or @p input is not
     * the kind's own build-input variant member.
     */
    [[nodiscard]] std::shared_ptr<ores::marketdata::domain::i_feed>
    make(const std::string& kind,
         const feed_build_context& ctx,
         const feed_build_input& input) const;

    /**
     * @brief The registered kind strings, sorted alphabetically.
     */
    [[nodiscard]] std::vector<std::string> kinds() const;

private:
    std::map<std::string, builder> builders_;
};

/**
 * @brief The per-asset-class registrations as they stand today: FX spot and IR curves. A new
 * asset class registers its own builder here and its kind string alongside the constants above;
 * the lifecycle machinery never changes.
 */
ORES_SYNTHETIC_API_EXPORT feed_factory make_default_feed_factory();

/**
 * @brief The one default registry instance, built on first use and shared by every control-plane
 * handler and the auto-start walk. Callers register nothing into it, so a single instance is
 * enough and no call site rebuilds the map.
 */
ORES_SYNTHETIC_API_EXPORT const feed_factory& default_feed_factory();

}
#endif
