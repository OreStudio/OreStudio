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
#ifndef ORES_SYNTHETIC_API_FEEDS_CAP_FLOOR_VOL_SURFACE_EMITTER_HPP
#define ORES_SYNTHETIC_API_FEEDS_CAP_FLOOR_VOL_SURFACE_EMITTER_HPP

#include "ores.analytics.quant/domain/market_board.hpp"
#include "ores.analytics.quant/domain/volatility_state.hpp"
#include "ores.analytics.quant/math/cap_strip.hpp"
#include "ores.analytics.quant/service/essvi_surface.hpp"
#include "ores.analytics.quant/service/latent_surface_generator.hpp"
#include "ores.analytics.quant/service/latent_surface_start.hpp"
#include "ores.synthetic.api/export.hpp"
#include "ores.synthetic.api/feeds/latent_law.hpp"
#include "ores.synthetic.api/feeds/latent_surface.hpp"
#include <chrono>
#include <cstddef>
#include <expected>
#include <optional>
#include <span>
#include <string>
#include <vector>

namespace ores::synthetic::feed {

/// One maturity a cap surface quotes: its label and its length in years.
struct cap_maturity final {
    std::string maturity_id;
    double years = 0.0;
};

/// One strike a cap surface quotes: ATM, when it names no rate, or an absolute rate.
struct cap_strike final {
    std::string strike_id;
    std::optional<double> rate;
};

/**
 * @brief What one contributor published for one point of a cap surface, this step.
 *
 * A point with no value is one the contributor did not publish this step. A stale point repeats
 * the contributor's last value for it.
 */
struct cap_point_tick final {
    std::string maturity_id;
    std::string strike_id;
    /// The strike the point was quoted at this step: its rate, or the cap's ATM strike.
    double strike = 0.0;
    /// The flat Bachelier volatility the contributor published, or nothing.
    std::optional<double> value;
    bool stale = false;
};

/// Where a cap surface reads its state from, this step.
struct cap_floor_market final {
    /// The latent swaption surface of the curve whose state the caps share, from the board.
    std::span<const ores::analytics::quant::domain::latent_surface_point> swaption;
    /// That curve's short rate's volatility state.
    ores::analytics::quant::domain::volatility_state state;
    /// The index's curve, which projects and discounts each caplet.
    std::span<const ores::analytics::quant::domain::curve_point> curve;
    std::chrono::year_month_day spot_date{};
};

/**
 * @brief A synthetic cap and floor volatility surface of one index and the contributors that
 * observe it.
 *
 * The surface has no noise of its own: it shares the state of its curve's swaption surface, as
 * OD-9 rules. Each step reads the latent swaption tenor the board holds, maps each of its expiries
 * to a caplet slice by caplet_slice_of, with the caplet's law the swaption tenor law at the
 * index's tenor, and prices each cap's flat Bachelier volatility from its caplet strip on the
 * index's curve: each caplet at the slice of its fixing, read by essvi_slice_at. So the surface
 * draws no normals.
 *
 * The points are laid out contributor by contributor; within a contributor, maturity by maturity
 * in the order given, and the strikes in the order given. The point arrays and each maturity's
 * strip are sized when the emitter is made.
 *
 * A cap far enough in or out of the money has a time value too small to hold a volatility, as
 * a short cap struck far below its forward does: no market quotes it, so the point has no clean
 * value that step and no contributor quotes it, while the rest of the surface does.
 */
class ORES_SYNTHETIC_API_EXPORT cap_floor_vol_surface_emitter final {
public:
    /**
     * @brief A surface of these maturities and strikes on an index of @p index_years, whose
     * caplets set their rates as @p rate says.
     *
     * Refuses an index that is not positive and finite, no maturity, a maturity that holds no
     * caplet or is named twice, no strike or one named twice, a strike rate that is not finite,
     * no contributor or one named twice, and a noise profile that cannot be applied.
     */
    [[nodiscard]] static std::expected<cap_floor_vol_surface_emitter, std::string>
    make(std::vector<cap_maturity> maturities,
         std::vector<cap_strike> strikes,
         double index_years,
         ores::analytics::quant::math::caplet_rate rate,
         std::vector<latent_contributor_spec> contributors);

    /**
     * @brief Reads the market, quotes every clean point and refreshes every contributor's.
     *
     * Refuses a swaption surface with no expiry, or with an expiry that is not finite or whose
     * years, theta or law's theta is not above zero; what swaption_tenor_law and surface_law::read
     * refuse of the caplet law; what fill_cap_strip refuses of the curve; and a cap at the money
     * whose flat volatility does not solve. A cap off the money whose flat volatility does not
     * solve has no market this step, and is quoted by no one. A refusal leaves every point, every
     * clean value and every caplet slice as the last step left them.
     */
    [[nodiscard]] std::expected<std::span<const cap_point_tick>, std::string>
    step(const cap_floor_market& market);

    /// How many normals a step reads: none, since the surface shares the swaption state.
    [[nodiscard]] static constexpr std::size_t driver_count() noexcept {
        return 0;
    }

    [[nodiscard]] std::span<const cap_point_tick> points() const noexcept {
        return points_;
    }

    /// The clean value of each point one contributor quotes, in the order of its points; none for
    /// a point with no market this step.
    [[nodiscard]] std::span<const std::optional<double>> clean() const noexcept {
        return clean_;
    }

    [[nodiscard]] std::size_t points_per_contributor() const noexcept {
        return clean_.size();
    }

    [[nodiscard]] std::size_t contributor_count() const noexcept {
        return names_.size();
    }

    [[nodiscard]] const std::string& contributor_name(std::size_t c) const {
        return names_[c];
    }

    /// The caplet slices the last step mapped, one for each expiry of the swaption surface.
    [[nodiscard]] std::span<const ores::analytics::quant::service::essvi_expiry>
    caplets() const noexcept {
        return caplets_.expiries;
    }

    /// The caplet slices the last step mapped, as a surface whose expiries are each an option on
    /// a forward rate of its own.
    [[nodiscard]] const ores::analytics::quant::service::essvi_surface&
    caplet_surface() const noexcept {
        return caplets_;
    }

    /// The caplet law, as the last step read it, or none when no law is laid out.
    [[nodiscard]] const ores::analytics::quant::service::surface_law* law() const noexcept {
        return caplet_law_.law ? &*caplet_law_.law : nullptr;
    }

    /// The swaption state the last step that succeeded read, or none before the first.
    [[nodiscard]] const std::optional<ores::analytics::quant::domain::volatility_state>&
    followed() const noexcept {
        return caplet_law_.followed;
    }

    /// How far each point one contributor quotes sits in the wing, as the noise reads it.
    [[nodiscard]] std::span<const double> wings() const noexcept {
        return wings_;
    }

    /// The years of the maturity of each point one contributor quotes.
    [[nodiscard]] std::span<const double> years() const noexcept {
        return years_;
    }

    [[nodiscard]] double index_years() const noexcept {
        return index_years_;
    }

private:
    cap_floor_vol_surface_emitter() = default;

    /// Checks the swaption surface and lays out the caplet law on its expiries.
    std::expected<void, std::string>
    prepare(std::span<const ores::analytics::quant::domain::latent_surface_point> swaption,
            double level_reversion);

    std::vector<cap_maturity> maturities_;
    std::vector<cap_strike> strikes_;
    double index_years_ = 0.0;
    ores::analytics::quant::math::caplet_rate rate_ =
        ores::analytics::quant::math::caplet_rate::term;
    std::vector<std::vector<ores::analytics::quant::math::caplet_period>> strips_;
    std::vector<double> variances_;
    std::vector<double> forwards_;
    /// The caplet law, the expiries and the reversion it was laid out on, and the swaption state
    /// of the last step that succeeded.
    struct caplet_law_state {
        std::optional<ores::analytics::quant::service::surface_law> law;
        std::vector<double> years;
        double reversion = 0.0;
        std::optional<ores::analytics::quant::domain::volatility_state> followed;
    };

    ores::analytics::quant::service::essvi_surface caplets_{
        .ladder = ores::analytics::quant::service::expiry_ladder::own_underlyings};
    caplet_law_state caplet_law_;
    /// The slices the step maps into, which become caplets_ once the step succeeds.
    std::vector<ores::analytics::quant::service::essvi_expiry> mapped_;
    std::vector<ores::analytics::quant::service::contributor_noise_profile> profiles_;
    std::vector<ores::analytics::quant::math::rng_stream> streams_;
    std::vector<std::string> names_;
    std::vector<cap_point_tick> points_;
    std::vector<std::optional<double>> clean_;
    /// What the step quotes into, swapped with clean_ once the step succeeds.
    std::vector<std::optional<double>> quoting_;
    std::vector<double> strikes_now_;
    std::vector<double> wings_;
    std::vector<double> years_;
    std::vector<std::optional<double>> published_;
};

/**
 * @brief How the caplet law read the swaption state the surface last followed, as the wire states
 * it: each caplet expiry, with the slice the caplets were mapped to. None before the surface's
 * first step that succeeded.
 */
[[nodiscard]] ORES_SYNTHETIC_API_EXPORT std::optional<messaging::latent_law>
latent_law_of(const cap_floor_vol_surface_emitter& emitter, const std::string& underlying);

}

#endif
