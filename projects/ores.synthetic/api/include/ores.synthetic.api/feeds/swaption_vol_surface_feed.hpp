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
#ifndef ORES_SYNTHETIC_API_FEEDS_SWAPTION_VOL_SURFACE_FEED_HPP
#define ORES_SYNTHETIC_API_FEEDS_SWAPTION_VOL_SURFACE_FEED_HPP

#include "ores.analytics.quant/domain/arrival_spec.hpp"
#include "ores.analytics.quant/domain/market_board.hpp"
#include "ores.analytics.quant/domain/volatility_state.hpp"
#include "ores.analytics.quant/service/latent_surface_generator.hpp"
#include "ores.analytics.quant/service/run_market.hpp"
#include "ores.marketdata.api/domain/i_feed.hpp"
#include "ores.nats/service/client.hpp"
#include "ores.synthetic.api/domain/swaption_vol_surface_feed.hpp"
#include "ores.synthetic.api/export.hpp"
#include "ores.synthetic.api/feeds/adapter_target.hpp"
#include "ores.synthetic.api/feeds/latent_checks.hpp"
#include "ores.synthetic.api/feeds/node_journal.hpp"
#include "ores.synthetic.api/feeds/swaption_vol_surface_emitter.hpp"
#include <atomic>
#include <chrono>
#include <cstddef>
#include <cstdint>
#include <expected>
#include <map>
#include <memory>
#include <mutex>
#include <optional>
#include <span>
#include <string>
#include <string_view>
#include <tuple>
#include <vector>

namespace ores::synthetic::feed {

/// The kind string the swaption_vol_surface producer registers under.
inline constexpr std::string_view swaption_vol_surface_feed_kind = latent_swaption_surface_kind;

/**
 * @brief Everything a swaption surface feed reads, gathered by the caller.
 */
struct swaption_vol_surface_feed_build_input final {
    domain::swaption_vol_surface_feed config;
    /// Who observes the surface, one entry for each view.
    std::vector<std::string> contributors;
    /// Their noise profiles as their rows state them, in lognormal volatility; the feed scales
    /// them by the row's noise scale. Empty means every contributor is the clean one.
    std::vector<ores::analytics::quant::service::contributor_noise_profile> contributor_profiles;
};

/// The expiries every tenor quotes and the tenors, each rising, as a row lists them.
struct swaption_vol_grid final {
    std::vector<ores::analytics::quant::service::latent_surface_expiry> expiries;
    std::vector<swaption_term> terms;
};

/**
 * @brief The grid a row lists: its expiries and its swap tenors, each sorted by length.
 *
 * Refuses an empty list, a label that is not a count and a unit, and two labels of one length.
 */
[[nodiscard]] ORES_SYNTHETIC_API_EXPORT std::expected<swaption_vol_grid, std::string>
swaption_vol_grid_of(const domain::swaption_vol_surface_feed& row);

/**
 * @brief How many normals one step of the surface reads: each tenor's forward variances, its
 * skew and its curvature.
 */
[[nodiscard]] ORES_SYNTHETIC_API_EXPORT std::size_t
swaption_vol_driver_count(const swaption_vol_grid& grid);

/**
 * @brief A noise profile stated in lognormal volatility, carried into normal volatility.
 *
 * The levels the profile states in volatility (the noise, the quote step, the outlier and the
 * bias) are multiplied by the scale; its factors and probabilities are not.
 */
[[nodiscard]] ORES_SYNTHETIC_API_EXPORT ores::analytics::quant::service::contributor_noise_profile
scale_noise_profile(const ores::analytics::quant::service::contributor_noise_profile& profile,
                    double scale);

/**
 * @brief The forward swap rate of each tenor at each expiry, tenor by tenor, from the curve.
 *
 * Refuses what forward_swap_rate refuses. A swap that ends after the curve is priced on the curve
 * held flat past its last point.
 */
[[nodiscard]] ORES_SYNTHETIC_API_EXPORT std::expected<std::vector<double>, std::string>
swaption_forwards(std::span<const ores::analytics::quant::domain::curve_point> curve,
                  std::chrono::year_month_day spot_date,
                  const swaption_vol_grid& grid);

/**
 * @brief The emitter a row describes, where the curve's law puts each tenor now.
 *
 * Refuses what swaption_vol_grid_of refuses, a noise profile list of the wrong length, and what
 * swaption_vol_surface_emitter::make refuses.
 *
 * @param forwards The forward swap rates swaption_forwards gives; read only for a short rate
 *        whose backbone is not zero.
 */
[[nodiscard]] ORES_SYNTHETIC_API_EXPORT std::expected<swaption_vol_surface_emitter, std::string>
make_swaption_vol_surface_emitter(const swaption_vol_surface_feed_build_input& input,
                                  std::uint64_t run_seed,
                                  const ores::analytics::quant::domain::volatility_state& state,
                                  std::span<const double> forwards = {});

/**
 * @brief The source name of one vendor's quotes of a latent swaption surface:
 * synthetic.<provider>.ir.swaption.<currency>, by the naming scheme.
 *
 * The SQL function ores_synthetic_swaption_view_name_fn spells the same name.
 */
[[nodiscard]] ORES_SYNTHETIC_API_EXPORT std::string
swaption_view_name(std::string_view provider_code, std::string_view currency);

/**
 * @brief A synthetic swaption volatility surface, as a feed the run's loop ticks.
 *
 * The surface follows its curve: it starts when the curve's volatility state is on the run's
 * board, where the curve's law puts each tenor, and each tick it moves its levels to what that
 * law gives now, steps on the normals the latent market hands it, and publishes every point each
 * contributor observed to the adapters that serve the contributor.
 */
class ORES_SYNTHETIC_API_EXPORT swaption_vol_surface_feed final
    : public ores::marketdata::domain::i_feed {
public:
    /**
     * @throws std::invalid_argument when the row's grid does not read, or it names no
     * contributor.
     */
    swaption_vol_surface_feed(ores::nats::service::client& nats,
                              std::string source_name,
                              std::string nats_subject,
                              swaption_vol_surface_feed_build_input input,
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
        return swaption_vol_surface_feed_kind;
    }

    void start() override;
    void stop() override;

    /**
     * @brief One tick, as the scheduler drives it.
     *
     * A surface publishes nothing, and says why once, while the market hands it the wrong number
     * of normals, while its curve or the curve's volatility state is not on the board, or while
     * the curve's law refuses the state.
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

    /// The adapter target of each point a contributor quotes, by term, expiry and strike level.
    using point_targets =
        std::map<std::tuple<std::string, std::string, std::string>, adapter_target>;

    /// Sends one contributor's points to an adapter, under that contributor's vendor ids.
    void
    attach(const std::string& adapter_id, const std::string& contributor, point_targets targets);

    /// Stops sending to an adapter, and answers how many adapters remain attached.
    std::size_t detach(const std::string& adapter_id);

    /// The emitter, once the curve's state has started it.
    [[nodiscard]] const std::optional<swaption_vol_surface_emitter>& emitter() const noexcept {
        return emitter_;
    }

private:
    std::string refuse(std::string reason, std::chrono::system_clock::time_point at);
    /// Starts or moves the surface to the curve's law now.
    std::expected<void, std::string> follow_curve();

    struct board_members final {
        ores::analytics::quant::domain::market_board::member_id curve = 0;
        ores::analytics::quant::domain::market_board::member_id volatility = 0;
    };

    struct sink final {
        std::string contributor;
        point_targets targets;
    };
    using sink_map = std::map<std::string, sink>;
    static bool serves(const sink_map& sinks, const std::string& contributor);
    void state_sample(std::chrono::system_clock::time_point at, const sink_map& sinks);

    ores::nats::service::client& nats_;
    std::string source_name_;
    std::string nats_subject_;
    std::string role_;
    std::vector<std::string> series_uris_;
    swaption_vol_surface_feed_build_input input_;
    /// Each contributor's profile in normal volatility, as its emitter applies it.
    std::vector<ores::analytics::quant::service::contributor_noise_profile> scaled_profiles_;
    std::uint64_t run_seed_ = 0;
    swaption_vol_grid grid_;
    std::size_t driver_count_ = 0;
    board_members board_;
    std::optional<swaption_vol_surface_emitter> emitter_;
    std::vector<double> forwards_;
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
