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
#ifndef ORES_SYNTHETIC_API_FEEDS_SWAPTION_VOL_SURFACE_EMITTER_HPP
#define ORES_SYNTHETIC_API_FEEDS_SWAPTION_VOL_SURFACE_EMITTER_HPP

#include "ores.analytics.quant/domain/volatility_state.hpp"
#include "ores.analytics.quant/service/latent_surface_generator.hpp"
#include "ores.analytics.quant/service/latent_surface_start.hpp"
#include "ores.synthetic.api/export.hpp"
#include "ores.synthetic.api/feeds/latent_law.hpp"
#include "ores.synthetic.api/feeds/latent_surface.hpp"
#include <cstddef>
#include <expected>
#include <optional>
#include <span>
#include <string>
#include <vector>

namespace ores::synthetic::feed {

/// One swap tenor a swaption surface quotes: its label and its length in years.
struct swaption_term final {
    std::string term_id;
    double years = 0.0;
};

/**
 * @brief What one contributor published for one point of a swaption surface, this step.
 *
 * A point with no value is one the contributor did not publish this step, a gap its readers
 * must tolerate rather than a zero. A stale point repeats the contributor's last value for it.
 */
struct swaption_point_tick final {
    std::string term_id;
    std::string expiry_id;
    /// A level of derived_ir_strike_levels: "ATM" or a signed number of ATM deviations.
    std::string strike;
    /// The strike's distance from the forward, in ATM deviations: the money over sigma sqrt(T).
    double distance = 0.0;
    /// The Bachelier volatility the contributor published, or nothing when it published none.
    std::optional<double> value;
    bool stale = false;
};

/**
 * @brief A synthetic swaption volatility surface of one currency and the contributors that
 * observe it.
 *
 * Each swap tenor is a latent surface of its own along the expiries, on normal total variance
 * over the strike's distance from the forward, whose expiries are each an option on a forward
 * swap of its own (expiry_ladder::own_underlyings). The tenors read one law, the short rate's
 * of the currency's curve, each through its pillars' projection factors (swaption_tenor_law).
 *
 * A step reads one standard normal for each driver of each tenor, the tenors in the order they
 * were given, each tenor's forward variances and then its skew and its curvature, as the run's
 * market lays out the blocks of a feed of several surfaces. The shocks arrive correlated by
 * the market, so each tenor's own matrix is the identity.
 *
 * Each expiry is quoted at the strikes of derived_ir_strike_levels, which the derived source
 * quotes: ATM, and the money moved by a whole number of ATM deviations. A strike d deviations
 * from the money sits at d sqrt(theta) of normal total variance, so its quote needs no forward.
 *
 * The points are laid out contributor by contributor; within a contributor, tenor by tenor in
 * the order given, expiry by expiry, and the strikes in the ladder's order. Every array is sized
 * when the emitter is made, so a step allocates nothing.
 */
class ORES_SYNTHETIC_API_EXPORT swaption_vol_surface_emitter final {
public:
    /**
     * @brief A surface at its start: each tenor where the curve's law puts it now.
     *
     * The dynamics are those of one tenor, which every tenor takes: one variance reversion and
     * volatility for each expiry, and the skew's and the curvature's laws. Their correlation is
     * not read; each tenor's is the identity.
     *
     * Refuses no tenor, a tenor that is not positive and finite or is named twice, no
     * contributor or one named twice, a noise profile that cannot be applied, what
     * swaption_tenor_law and surface_law::read refuse, and what the generator refuses.
     *
     * @param expiries The expiries every tenor quotes, rising.
     * @param state The curve's short rate's volatility state.
     * @param forwards The forward swap rate of each tenor at each expiry, tenor by tenor, for a
     *        short rate whose backbone is not zero; unread for a normal one. None, or one for each
     *        pillar.
     */
    [[nodiscard]] static std::expected<swaption_vol_surface_emitter, std::string>
    make(std::vector<ores::analytics::quant::service::latent_surface_expiry> expiries,
         std::vector<swaption_term> terms,
         ores::analytics::quant::service::latent_surface_dynamics dynamics,
         std::vector<latent_contributor_spec> contributors,
         double dt,
         const ores::analytics::quant::domain::volatility_state& state,
         std::span<const double> forwards = {});

    /**
     * @brief Advances every tenor one step and refreshes every point.
     *
     * @throws std::invalid_argument when @p drivers does not hold driver_count normals.
     */
    std::span<const swaption_point_tick> step(std::span<const double> drivers);

    /**
     * @brief Moves every tenor's levels and shape targets to what the curve's law gives now.
     *
     * Every tenor's law reads the state before any surface moves, so a state the law refuses,
     * or forwards that are neither none nor one for each pillar, leave every surface where it
     * was. A refused read leaves the laws' readings unspecified and followed empty.
     */
    [[nodiscard]] std::expected<void, std::string>
    follow(const ores::analytics::quant::domain::volatility_state& state,
           std::span<const double> forwards = {});

    /// How many normals a step reads: each tenor's forward variances, skew and curvature.
    [[nodiscard]] std::size_t driver_count() const noexcept {
        return driver_count_;
    }

    [[nodiscard]] std::span<const swaption_term> terms() const noexcept {
        return terms_;
    }

    [[nodiscard]] std::span<const swaption_point_tick> points() const noexcept {
        return points_;
    }

    /// How many points one contributor publishes each step.
    [[nodiscard]] std::size_t points_per_contributor() const noexcept {
        return clean_.size();
    }

    [[nodiscard]] std::size_t contributor_count() const noexcept {
        return names_.size();
    }

    [[nodiscard]] const std::string& contributor_name(std::size_t c) const {
        return names_[c];
    }

    /// The clean value of each point one contributor quotes, in the order of its points.
    [[nodiscard]] std::span<const double> clean() const noexcept {
        return clean_;
    }

    /// The surface tenor @p t quotes now.
    [[nodiscard]] const ores::analytics::quant::service::essvi_surface&
    surface(std::size_t t) const {
        return generators_[t].surface();
    }

    /// The law tenor @p t follows, as the last follow read it.
    [[nodiscard]] const ores::analytics::quant::service::surface_law& law(std::size_t t) const {
        return laws_[t];
    }

    /// The state the laws last read in full; none after a read that failed.
    [[nodiscard]] const std::optional<ores::analytics::quant::domain::volatility_state>&
    followed() const noexcept {
        return followed_;
    }

private:
    swaption_vol_surface_emitter() = default;

    /// Each tenor's forwards, or none for a normal rate that reads none.
    std::span<const double> forwards_of(std::span<const double> forwards, std::size_t t) const;

    /// Refuses forwards that are neither none nor one for each pillar.
    std::expected<void, std::string> check_forwards(std::span<const double> forwards) const;

    std::vector<swaption_term> terms_;
    std::vector<ores::analytics::quant::service::latent_surface_generator> generators_;
    std::vector<ores::analytics::quant::service::surface_law> laws_;
    std::optional<ores::analytics::quant::domain::volatility_state> followed_;
    std::size_t expiry_count_ = 0;
    std::size_t driver_count_ = 0;
    std::vector<ores::analytics::quant::service::contributor_noise_profile> profiles_;
    std::vector<ores::analytics::quant::math::rng_stream> streams_;
    std::vector<std::string> names_;
    std::vector<swaption_point_tick> points_;
    std::vector<double> clean_;
    /// The expiry of each point one contributor quotes, in the order of its points.
    std::vector<double> years_;
    std::vector<std::optional<double>> published_;
};


/**
 * @brief How each tenor's law read the state the surface last followed, as the wire states it:
 * the expiries of every tenor, each named by its tenor and its expiry, such as "10Y 1M". None
 * before the surface's first follow, or after a follow that failed.
 */
[[nodiscard]] ORES_SYNTHETIC_API_EXPORT std::optional<messaging::latent_law>
latent_law_of(const swaption_vol_surface_emitter& emitter, const std::string& underlying);

}

#endif
