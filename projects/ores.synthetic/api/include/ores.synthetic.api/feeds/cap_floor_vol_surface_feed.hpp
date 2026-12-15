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
#ifndef ORES_SYNTHETIC_API_FEEDS_CAP_FLOOR_VOL_SURFACE_FEED_HPP
#define ORES_SYNTHETIC_API_FEEDS_CAP_FLOOR_VOL_SURFACE_FEED_HPP

#include "ores.analytics.quant/domain/arrival_spec.hpp"
#include "ores.analytics.quant/domain/market_board.hpp"
#include "ores.analytics.quant/service/latent_surface_generator.hpp"
#include "ores.analytics.quant/service/run_market.hpp"
#include "ores.marketdata.api/domain/i_feed.hpp"
#include "ores.nats/service/client.hpp"
#include "ores.synthetic.api/domain/cap_floor_vol_surface_feed.hpp"
#include "ores.synthetic.api/export.hpp"
#include "ores.synthetic.api/feeds/adapter_target.hpp"
#include "ores.synthetic.api/feeds/cap_floor_vol_surface_emitter.hpp"
#include "ores.synthetic.api/feeds/latent_checks.hpp"
#include "ores.synthetic.api/feeds/node_journal.hpp"
#include <atomic>
#include <chrono>
#include <cstddef>
#include <cstdint>
#include <expected>
#include <map>
#include <memory>
#include <mutex>
#include <optional>
#include <string>
#include <string_view>
#include <utility>
#include <vector>

namespace ores::synthetic::feed {

/// The kind string the cap_floor_vol_surface producer registers under.
inline constexpr std::string_view cap_floor_vol_surface_feed_kind = latent_cap_floor_surface_kind;

/**
 * @brief Everything a cap and floor surface feed reads, gathered by the caller.
 */
struct cap_floor_vol_surface_feed_build_input final {
    domain::cap_floor_vol_surface_feed config;
    /// Who observes the surface, one entry for each view.
    std::vector<std::string> contributors;
    /// Their noise profiles as their rows state them, in normal volatility. Empty means every
    /// contributor is the clean one.
    std::vector<ores::analytics::quant::service::contributor_noise_profile> contributor_profiles;
};

/// The grid a row lists: its maturities, each rising, its strikes, its caplet period, and how
/// its index sets a caplet's rate.
struct cap_floor_vol_grid final {
    std::vector<cap_maturity> maturities;
    std::vector<cap_strike> strikes;
    double index_years = 0.0;
    ores::analytics::quant::math::caplet_rate rate =
        ores::analytics::quant::math::caplet_rate::term;
};

/**
 * @brief The grid a row lists.
 *
 * Refuses an index tenor or a maturity that is not a count and a unit, an empty list, two
 * maturities of one length, and a strike that is neither ATM nor a finite rate.
 */
[[nodiscard]] ORES_SYNTHETIC_API_EXPORT std::expected<cap_floor_vol_grid, std::string>
cap_floor_vol_grid_of(const domain::cap_floor_vol_surface_feed& row);

/**
 * @brief The emitter a row describes.
 *
 * Refuses what cap_floor_vol_grid_of refuses, a noise profile list of the wrong length, and what
 * cap_floor_vol_surface_emitter::make refuses.
 */
[[nodiscard]] ORES_SYNTHETIC_API_EXPORT std::expected<cap_floor_vol_surface_emitter, std::string>
make_cap_floor_vol_surface_emitter(const cap_floor_vol_surface_feed_build_input& input,
                                   std::uint64_t run_seed);

/**
 * @brief The series of one point of a cap surface, as an ORE CAPFLOOR key names it.
 *
 * An ATM point states atm=1 and relative=1 at a zero strike; a point at an absolute rate states
 * atm=0 and relative=0 at that rate.
 */
[[nodiscard]] ORES_SYNTHETIC_API_EXPORT std::string
cap_floor_quote_uri(const domain::cap_floor_vol_surface_feed& row,
                    const cap_maturity& maturity,
                    const cap_strike& strike);

/**
 * @brief The source name of one vendor's quotes of a latent cap and floor surface:
 * synthetic.<provider>.ir.cap_floor.<index>, the index lower case with its dashes as dots.
 *
 * The SQL function ores_synthetic_cap_floor_view_name_fn spells the same name.
 */
[[nodiscard]] ORES_SYNTHETIC_API_EXPORT std::string
cap_floor_view_name(std::string_view provider_code, std::string_view index_name);

/**
 * @brief A synthetic cap and floor volatility surface, as a feed the run's loop ticks.
 *
 * The surface draws no normals: each tick it reads the latent swaption surface and the volatility
 * state of the curve its row names, and the index's curve, from the run's board, quotes every
 * point, and publishes every point each contributor observed to the adapters that serve it.
 */
class ORES_SYNTHETIC_API_EXPORT cap_floor_vol_surface_feed final
    : public ores::marketdata::domain::i_feed {
public:
    /**
     * @throws std::invalid_argument when the row's grid does not read, it names no contributor,
     * or the emitter refuses it.
     */
    cap_floor_vol_surface_feed(ores::nats::service::client& nats,
                               std::string source_name,
                               std::string nats_subject,
                               cap_floor_vol_surface_feed_build_input input,
                               std::uint64_t run_seed,
                               ores::analytics::quant::service::run_market& market,
                               double sensitivity,
                               const ores::analytics::quant::domain::arrival_spec& arrival);

    const std::string& source_name() const override {
        return source_name_;
    }
    const std::vector<std::string>& series_uris() const override {
        return series_uris_;
    }
    const std::string& role() const override {
        return role_;
    }
    const std::string& nats_subject() const override {
        return nats_subject_;
    }
    std::string_view kind() const override {
        return cap_floor_vol_surface_feed_kind;
    }

    void start() override;
    void stop() override;

    /**
     * @brief One tick, as the scheduler drives it.
     *
     * A surface publishes nothing, and says why once, while the latent swaption surface, the
     * curve's volatility state or the index's curve is not on the board, or while the emitter
     * refuses what it reads.
     */
    std::string tick(const ores::analytics::quant::service::tick_context& context);

    std::uint64_t publish_count() const override {
        return published_.load(std::memory_order_relaxed);
    }

    void set_journal(std::shared_ptr<node_journal> journal) {
        journal_ = std::move(journal);
    }

    void set_watch(std::shared_ptr<latent_watch> watch) {
        watch_ = std::move(watch);
    }

    /// The adapter target of each point a contributor quotes, by maturity and strike.
    using point_targets = std::map<std::pair<std::string, std::string>, adapter_target>;

    /// Sends one contributor's points to an adapter, under that contributor's vendor ids.
    void
    attach(const std::string& adapter_id, const std::string& contributor, point_targets targets);

    /// Stops sending to an adapter, and answers how many adapters remain attached.
    std::size_t detach(const std::string& adapter_id);

    [[nodiscard]] const cap_floor_vol_surface_emitter& emitter() const noexcept {
        return *emitter_;
    }

private:
    std::string refuse(std::string reason, std::chrono::system_clock::time_point at);

    struct board_members final {
        ores::analytics::quant::domain::market_board::member_id latent = 0;
        ores::analytics::quant::domain::market_board::member_id volatility = 0;
        ores::analytics::quant::domain::market_board::member_id index_curve = 0;
    };

    struct sink final {
        std::string contributor;
        point_targets targets;
    };
    using sink_map = std::map<std::string, sink>;
    static bool serves(const sink_map& sinks, const std::string& contributor);
    /// States what the surface quotes now to the watch, when a sample is due.
    void state_sample(std::chrono::system_clock::time_point at, const sink_map& sinks);

    ores::nats::service::client& nats_;
    std::string source_name_;
    std::string nats_subject_;
    std::string role_;
    std::vector<std::string> series_uris_;
    cap_floor_vol_surface_feed_build_input input_;
    board_members board_;
    std::optional<cap_floor_vol_surface_emitter> emitter_;
    ores::analytics::quant::domain::arrival_spec arrival_;
    double sensitivity_ = 1.0;
    ores::analytics::quant::service::run_market& market_;
    std::optional<std::size_t> handle_;
    std::atomic<std::uint64_t> published_{0};
    /// Why the last tick published nothing, or empty when it published.
    std::string refusal_;
    bool published_once_ = false;
    std::shared_ptr<node_journal> journal_;
    std::shared_ptr<latent_watch> watch_;
    /// Replaced, never changed, so a tick reads its sinks without holding the lock to publish.
    mutable std::mutex sinks_mu_;
    std::shared_ptr<const sink_map> sinks_ = std::make_shared<const sink_map>();
};

}

#endif
