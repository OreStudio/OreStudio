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
#ifndef ORES_SYNTHETIC_API_FEEDS_FX_VOL_SURFACE_FEED_HPP
#define ORES_SYNTHETIC_API_FEEDS_FX_VOL_SURFACE_FEED_HPP

#include "ores.analytics.quant/domain/date_convention.hpp"
#include "ores.analytics.quant/domain/volatility_state.hpp"
#include "ores.analytics.quant/service/fx_expiry_dates.hpp"
#include "ores.analytics.quant/service/run_market.hpp"
#include "ores.analytics.quant/service/tick_scheduler.hpp"
#include "ores.marketdata.api/domain/i_feed.hpp"
#include "ores.nats/service/client.hpp"
#include "ores.refdata.api/domain/fx_option_convention.hpp"
#include "ores.synthetic.api/domain/fx_vol_surface_feed.hpp"
#include "ores.synthetic.api/domain/fx_vol_surface_feed_expiry.hpp"
#include "ores.synthetic.api/export.hpp"
#include "ores.synthetic.api/feeds/adapter_target.hpp"
#include "ores.synthetic.api/feeds/fx_vol_surface_emitter.hpp"
#include "ores.synthetic.api/feeds/latent_checks.hpp"
#include "ores.synthetic.api/feeds/node_journal.hpp"
#include <atomic>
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

/// The kind string the fx_vol_surface producer registers under.
inline constexpr std::string_view fx_vol_surface_feed_kind = "fx_vol_surface";

/**
 * @brief Everything a surface feed reads, gathered by the caller.
 *
 * The caller resolves the pair's market and convention because it alone holds the
 * connections: the feed takes values, as the derived source does.
 */
struct fx_vol_surface_feed_build_input final {
    domain::fx_vol_surface_feed config;
    /// The expiry rows, in any order; the segment order is their year fraction order.
    std::vector<domain::fx_vol_surface_feed_expiry> expiries;
    /// Who observes the surface, one entry for each contributor row.
    std::vector<std::string> contributors;
    /// Their noise profiles, in the same order; empty means every one is the clean contributor.
    std::vector<ores::analytics::quant::service::contributor_noise_profile> contributor_profiles;
    /// The pair's FX option convention, which states the quoting convention of each expiry.
    ores::refdata::domain::fx_option_convention convention;
    /// The deltas, besides ATM, to quote a risk reversal and a butterfly at.
    std::vector<double> deltas;
    /// The pair's expiry date rule: the date each expiry the surface quotes is struck at.
    ores::analytics::quant::service::fx_expiry_date_rule expiry_rule;
    /// The source name of the spot feed the config names by URI and provider.
    std::string spot_source_name;
};

/**
 * @brief The three values a surface reads from the run: its pair's spot and its two currencies.
 *
 * The spans point into the board's own storage and are valid until the member is published
 * again, which on the ticking thread is its next tick.
 */
struct fx_vol_market_inputs final {
    ores::analytics::quant::math::fx_market spot{};
    std::span<const ores::analytics::quant::math::fx_curve_point> base{};
    std::span<const ores::analytics::quant::math::fx_curve_point> quote{};
    std::chrono::year_month_day spot_date{};
};

/**
 * @brief The surface's three values as the run's board holds them, or the member it could not read.
 *
 * A surface may tick before any curve has, and a curve may be stopped, so a member that is not
 * published is not an error but an ordering: the answer names the member -- =curve:EUR=,
 * =spot:synthetic.bloomberg.eurusd= -- and the caller decides what to do about it. The names are
 * the members' own, because that is what a reader of the run's board looks for.
 *
 * @param values The run's board.
 * @param base_curve The member of the pair's base currency, which is the foreign side.
 * @param quote_curve The member of the pair's quote currency, which is the domestic side.
 * @param spot The member of the pair's spot.
 * @return The three values, whose spans are valid until the member they point into is published
 *         again, or the name of the first member the run has not published.
 */
[[nodiscard]] ORES_SYNTHETIC_API_EXPORT std::expected<fx_vol_market_inputs, std::string>
fx_vol_board_inputs(const ores::analytics::quant::domain::market_board& values,
                    ores::analytics::quant::domain::market_board::member_id base_curve,
                    ores::analytics::quant::domain::market_board::member_id quote_curve,
                    ores::analytics::quant::domain::market_board::member_id spot);

/**
 * @brief One market per expiry, from the run's values at one instant.
 *
 * The whole of a surface's tick that is worth testing without a wire: the value date is the
 * date the pair's rule gives the spot date for that period, and the pair's market there is
 * resolved by the same quant block the calibration uses. Written into @p out so a tick
 * allocates nothing at a stable size.
 *
 * @param periods One period per expiry, in the emitter's expiry order.
 * @param rule The pair's expiry date rule, read once when the feed was built.
 * @return Nothing, or why the run cannot price an expiry.
 */
[[nodiscard]] ORES_SYNTHETIC_API_EXPORT std::expected<void, std::string>
fx_vol_expiry_markets(const fx_vol_market_inputs& inputs,
                      std::span<const ores::analytics::quant::domain::date_period> periods,
                      const ores::analytics::quant::service::fx_expiry_date_rule& rule,
                      std::vector<ores::analytics::quant::math::fx_market>& out);

/**
 * @brief The member code a spot is published under: the source name of its feed.
 *
 * Two collections may quote one pair, so a pair code would let either replace the other. A
 * surface names the one spot feed it reads, and that feed publishes under its own name.
 */
[[nodiscard]] ORES_SYNTHETIC_API_EXPORT std::string
spot_member_code(std::string_view spot_source_name);

/**
 * @brief The member code a discounting curve is published under: the source name of its feed.
 *
 * A surface names the two curves it reads, as it names its spot, so the curve a surface is
 * struck against is an edge it stores and never one a rule finds.
 */
[[nodiscard]] ORES_SYNTHETIC_API_EXPORT std::string
curve_member_code(std::string_view curve_source_name);

/**
 * @brief The source name of one vendor's quotes of a latent surface:
 * synthetic.<provider>.fx.fx_option.<pair>, by the naming scheme.
 *
 * The view runs in the vendor's namespace, so stopping a vendor's feeds by name reaches it. The
 * SQL function ores_synthetic_fx_option_view_name_fn spells the same name.
 */
[[nodiscard]] ORES_SYNTHETIC_API_EXPORT std::string
fx_option_view_name(std::string_view provider_code, std::string_view base, std::string_view quote);

/**
 * @brief The latent surface a row describes, in the parts every asset class states.
 *
 * The underlying is the pair's spot feed, then the base and the quote curves. The law is where
 * the underlying's physical law puts the surface when its volatility state is given
 * (start_from_law), and otherwise the row's start: one ATM volatility for each expiry, and its
 * skew and curvature for every expiry, a slice's psi being the curvature times the root of its
 * ATM total variance. The state is
 * the row's laws with the identity for their matrix, because the latent market correlates the
 * shocks, and the correlation is the row's loading of the skew on the spot and of neighbouring
 * segments on each other.
 *
 * Refuses a tenor that does not read, expiries that do not rise, ATM total variances that do
 * not rise with them, a noise profile list of the wrong length, a state start_from_law refuses,
 * and what check_latent_surface refuses.
 */
[[nodiscard]] ORES_SYNTHETIC_API_EXPORT std::expected<latent_surface_spec, std::string>
fx_vol_latent_surface(const fx_vol_surface_feed_build_input& input,
                      std::uint64_t run_seed,
                      const std::optional<ores::analytics::quant::domain::volatility_state>&
                          underlying_state = std::nullopt);

/**
 * @brief The emitter a row describes, at its start.
 *
 * The start surface is the law of fx_vol_latent_surface: the underlying's when its volatility
 * state is given, and otherwise the level the feed states. The laws are the feed's for the skew and
 * the curvature and each expiry's for its own segment. The correlation matrix is the identity,
 * because the latent market correlates the shocks and a surface that correlated them again would
 * move twice as far with spot as it says.
 *
 * Each expiry is quoted in the convention the pair's FX option convention states for its
 * tenor, read by reference data's mapper as the calibration reads it.
 *
 * Refuses a tenor that does not read, expiries that do not rise, ATM total variances that
 * do not rise with them, a segment with no expiry, a convention that states no quoting
 * convention for an expiry, and a contributor who is named twice.
 */
[[nodiscard]] ORES_SYNTHETIC_API_EXPORT std::expected<fx_vol_surface_emitter, std::string>
make_fx_vol_surface_emitter(const fx_vol_surface_feed_build_input& input,
                            std::uint64_t run_seed,
                            const std::optional<ores::analytics::quant::domain::volatility_state>&
                                underlying_state = std::nullopt);

/// What a surface solves its expiries' markets from, and the markets it solves.
struct fx_vol_expiry_market_state final {
    /// One period per expiry, in the emitter's own expiry order.
    std::vector<ores::analytics::quant::domain::date_period> periods;
    /// The pair's rule for dating those expiries, read once when the feed was built.
    ores::analytics::quant::service::fx_expiry_date_rule rule;
    /// One market per expiry, rebuilt every tick into the same storage.
    std::vector<ores::analytics::quant::math::fx_market> markets;
};

/// The row and the seed a surface starts again from once its spot's volatility state is known.
struct fx_vol_surface_pending_start final {
    fx_vol_surface_feed_build_input input;
    std::uint64_t run_seed = 0;
};

/**
 * @brief A synthetic FX volatility surface, as a feed the run's loop ticks.
 *
 * Each tick advances the surface on the normals the latent market hands it, one for each
 * forward variance and one for each of the skew and the curvature, and publishes every
 * point each contributor observed under the market data notation.
 */
class ORES_SYNTHETIC_API_EXPORT fx_vol_surface_feed final
    : public ores::marketdata::domain::i_feed {
public:
    /**
     * @throws std::invalid_argument when the row cannot make an emitter, or when it names no
     * contributor.
     */
    fx_vol_surface_feed(ores::nats::service::client& nats,
                        std::string source_name,
                        std::string nats_subject,
                        const fx_vol_surface_feed_build_input& input,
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
        return fx_vol_surface_feed_kind;
    }
    void start() override;
    /**
     * @brief One tick, as the scheduler drives it.
     *
     * A surface whose drivers the run's market does not know -- one started after the market
     * was built, or a run with no market at all -- publishes nothing and says so. Stepping it
     * on zeros would move it on noise nobody chose, and throwing would fill the log with one
     * failure a tick. The log names the reason once, when it changes, and again when the
     * surface publishes after it.
     */
    std::string tick(const ores::analytics::quant::service::tick_context& context);

    /** Where the surface says why it publishes nothing, and that it publishes again. */
    void set_journal(std::shared_ptr<node_journal> journal) {
        journal_ = std::move(journal);
    }
    void stop() override;
    std::uint64_t publish_count() const override {
        return published_.load(std::memory_order_relaxed);
    }

    /** Where the feed states its latent values as it ticks; none by default. */
    void set_watch(std::shared_ptr<latent_watch> watch) {
        watch_ = std::move(watch);
    }

    /// The adapter target of each point a contributor quotes, by expiry and strike label.
    using point_targets = std::map<std::pair<std::string, std::string>, adapter_target>;

    /**
     * @brief Sends one contributor's points to an adapter, under that contributor's vendor ids.
     *
     * Every contributor observes the one latent surface this feed holds, so the vendors quote one
     * market whichever adapters attach. A contributor no attached adapter serves quotes
     * nothing, because the store names a feed for a vendor's adapter and none for a contributor,
     * and it is no view of the sample the feed states to its watch.
     */
    void
    attach(const std::string& adapter_id, const std::string& contributor, point_targets targets);

    /// Stops sending to an adapter, and answers how many adapters remain attached.
    std::size_t detach(const std::string& adapter_id);

private:
    /// The status of a tick that publishes nothing for @p reason, logged when the reason changes.
    std::string refuse(std::string reason, std::chrono::system_clock::time_point at);

    /**
     * @brief Starts the surface where its spot's law puts it, once the board holds the spot's
     * volatility state.
     *
     * Answers why the surface waits, while the state is a member nobody has published yet. A
     * spot that states no volatility has no member, and a law that gives no start is logged;
     * both keep the row's start and go on.
     */
    std::expected<void, std::string> start_from_underlying();

    /// Moves the surface's levels to what its spot's volatility state forecasts now.
    void follow_underlying();

    /// States the surface, its shape and its views to the watch, when a sample is due.
    void state_sample(std::chrono::system_clock::time_point at);

    /// Where this surface's three inputs are on the run's values, resolved when it is built.
    struct board_members final {
        ores::analytics::quant::domain::market_board::member_id base_curve = 0;
        ores::analytics::quant::domain::market_board::member_id quote_curve = 0;
        ores::analytics::quant::domain::market_board::member_id spot = 0;
        /// The spot's volatility state, once the surface has started from it; none for a spot
        /// that states none.
        std::optional<ores::analytics::quant::domain::market_board::member_id> volatility;
    };
    board_members board_;
    /// The series whose volatility state the surface follows, once its start bound it.
    std::string underlying_;
    fx_vol_expiry_market_state expiry_;
    /// The start the surface takes once its spot's volatility state is on the board; none once
    /// it has.
    std::optional<fx_vol_surface_pending_start> pending_start_;

    ores::nats::service::client& nats_;
    std::string source_name_;
    std::string nats_subject_;
    std::string role_;
    std::vector<std::string> series_uris_;
    fx_vol_surface_emitter emitter_;
    /// How the scheduler paces the surface: the row's arrival law and how strongly the surface
    /// follows the market.
    struct pace final {
        ores::analytics::quant::domain::arrival_spec arrival;
        double sensitivity = 1.0;
    };
    pace pace_;
    ores::analytics::quant::service::run_market& market_;
    std::optional<std::size_t> handle_;
    std::atomic<std::uint64_t> published_{0};
    /// What the surface last told the journal. Only the tick reads it.
    struct publication_status final {
        /// Why the last tick published nothing, or empty when it published.
        std::string refusal;
        bool published_once = false;
        bool cleared_after_refusal = false;
        /// Why the levels last stayed put, so each reason is logged once; empty once they move.
        std::string follow_refusal;
    };
    publication_status status_;
    std::shared_ptr<node_journal> journal_;
    std::shared_ptr<latent_watch> watch_;
    /// The adapters attached, each with the contributor it serves and that contributor's targets.
    struct sink final {
        std::string contributor;
        point_targets targets;
    };
    using sink_map = std::map<std::string, sink>;

    /// Whether an attached adapter serves the contributor. One that none serves quotes nothing
    /// and is no view of the sample.
    static bool serves(const sink_map& sinks, const std::string& contributor);
    /// Replaced, never changed, so a tick reads its sinks without holding the lock to publish.
    mutable std::mutex sinks_mu_;
    std::shared_ptr<const sink_map> sinks_ = std::make_shared<const sink_map>();
};

}

#endif
