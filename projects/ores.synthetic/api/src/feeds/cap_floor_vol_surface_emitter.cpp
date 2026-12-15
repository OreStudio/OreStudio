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
#include "ores.synthetic.api/feeds/cap_floor_vol_surface_emitter.hpp"
#include "ores.analytics.quant/math/forward_swap_rate.hpp"
#include "ores.analytics.quant/service/cap_floor_law.hpp"
#include <algorithm>
#include <cmath>
#include <format>
#include <numbers>
#include <set>

namespace ores::synthetic::feed {

namespace {

using ores::analytics::quant::service::essvi_slice;

/**
 * How far a strike d ATM deviations from the money sits from ATM, as the noise reads a wing:
 * 0.5 less the normal delta of the strike, Phi(-|d|).
 */
double cap_wing_of(double distance) {
    return 0.5 * std::erf(std::abs(distance) / std::numbers::sqrt2);
}

/// A caplet expiry's name as a desk reads it: whole months under a year, whole years after.
std::string caplet_expiry_label(double years) {
    const double months = std::round(years * 12.0);
    if (std::abs(years * 12.0 - months) > 1e-6)
        return std::format("{:.4g}Y", years);
    const auto whole = static_cast<long>(months);
    return whole % 12 == 0 ? std::format("{}Y", whole / 12) : std::format("{}M", whole);
}

}

std::expected<cap_floor_vol_surface_emitter, std::string>
cap_floor_vol_surface_emitter::make(std::vector<cap_maturity> maturities,
                                    std::vector<cap_strike> strikes,
                                    double index_years,
                                    ores::analytics::quant::math::caplet_rate rate,
                                    std::vector<latent_contributor_spec> contributors) {
    if (!(index_years > 0.0) || !std::isfinite(index_years))
        return std::unexpected(
            std::format("A cap index of {} years is not positive and finite.", index_years));
    if (maturities.empty())
        return std::unexpected(std::string("A cap surface quotes at least one maturity."));
    std::set<std::string> seen;
    for (const auto& m : maturities) {
        if (!(m.years > 0.0) || !std::isfinite(m.years) ||
            ores::analytics::quant::math::caplet_count(m.years, index_years, rate) == 0)
            return std::unexpected(
                std::format("The cap maturity '{}' of {} years holds no caplet of a {}Y index.",
                            m.maturity_id,
                            m.years,
                            index_years));
        if (!seen.insert(m.maturity_id).second)
            return std::unexpected(
                std::format("The cap maturity '{}' is named twice.", m.maturity_id));
    }
    if (strikes.empty())
        return std::unexpected(std::string("A cap surface quotes at least one strike."));
    seen.clear();
    for (const auto& k : strikes) {
        if (k.rate && !std::isfinite(*k.rate))
            return std::unexpected(
                std::format("The cap strike '{}' is not a finite rate.", k.strike_id));
        if (!seen.insert(k.strike_id).second)
            return std::unexpected(std::format("The cap strike '{}' is named twice.", k.strike_id));
    }
    if (contributors.empty())
        return std::unexpected(std::string("A cap surface needs at least one contributor."));
    seen.clear();
    for (const auto& c : contributors) {
        if (!seen.insert(c.source_name).second)
            return std::unexpected(
                std::format("The contributor '{}' is named twice.", c.source_name));
        if (const auto error =
                ores::analytics::quant::service::contributor_noise_profile_error(c.profile))
            return std::unexpected(std::format(
                "The contributor '{}' cannot observe the surface: {}", c.source_name, *error));
    }

    cap_floor_vol_surface_emitter emitter;
    emitter.index_years_ = index_years;
    emitter.rate_ = rate;
    std::size_t longest = 0;
    for (const auto& m : maturities) {
        const auto count = ores::analytics::quant::math::caplet_count(m.years, index_years, rate);
        emitter.strips_.emplace_back(count);
        longest = std::max(longest, count);
    }
    emitter.variances_.assign(longest, 0.0);
    emitter.maturities_ = std::move(maturities);
    emitter.strikes_ = std::move(strikes);
    for (auto& c : contributors) {
        emitter.names_.push_back(std::move(c.source_name));
        emitter.profiles_.push_back(c.profile);
        emitter.streams_.push_back(std::move(c.stream));
    }
    const std::size_t per_contributor = emitter.maturities_.size() * emitter.strikes_.size();
    for (std::size_t c = 0; c < emitter.names_.size(); ++c)
        for (const auto& m : emitter.maturities_)
            for (const auto& k : emitter.strikes_)
                emitter.points_.push_back({.maturity_id = m.maturity_id, .strike_id = k.strike_id});
    emitter.clean_.assign(per_contributor, std::nullopt);
    emitter.quoting_.assign(per_contributor, std::nullopt);
    emitter.strikes_now_.assign(per_contributor, 0.0);
    emitter.wings_.assign(per_contributor, 0.0);
    for (const auto& m : emitter.maturities_)
        emitter.years_.insert(emitter.years_.end(), emitter.strikes_.size(), m.years);
    emitter.published_.assign(emitter.points_.size(), std::nullopt);
    return emitter;
}

std::expected<void, std::string> cap_floor_vol_surface_emitter::prepare(
    std::span<const ores::analytics::quant::domain::latent_surface_point> swaption,
    double level_reversion) {
    if (swaption.empty())
        return std::unexpected(std::string("the swaption surface has no expiry"));
    for (const auto& p : swaption) {
        const bool finite = std::isfinite(p.years) && std::isfinite(p.theta) &&
                            std::isfinite(p.rho) && std::isfinite(p.psi) &&
                            std::isfinite(p.law_theta) && std::isfinite(p.law_rho) &&
                            std::isfinite(p.law_psi);
        if (!finite || !(p.years > 0.0) || !(p.theta > 0.0) || !(p.law_theta > 0.0))
            return std::unexpected(std::format(
                "the swaption surface's {}Y expiry is not finite with a positive variance",
                p.years));
    }
    const bool same = caplet_law_.law && caplet_law_.reversion == level_reversion &&
                      std::ranges::equal(caplet_law_.years, swaption, {}, {}, [](const auto& p) {
                          return p.years;
                      });
    if (same)
        return {};
    std::vector<ores::analytics::quant::service::latent_surface_expiry> expiries;
    caplet_law_.years.clear();
    for (const auto& p : swaption) {
        expiries.push_back({.expiry_id = caplet_expiry_label(p.years), .years = p.years});
        caplet_law_.years.push_back(p.years);
    }
    auto law = ores::analytics::quant::service::swaption_tenor_law(
        expiries, index_years_, level_reversion);
    if (!law) {
        caplet_law_.law.reset();
        return std::unexpected("the caplet law: " + law.error());
    }
    caplet_law_.law = std::move(*law);
    caplet_law_.reversion = level_reversion;
    mapped_.assign(swaption.size(), {});
    for (std::size_t e = 0; e < swaption.size(); ++e) {
        mapped_[e].expiry_id = expiries[e].expiry_id;
        mapped_[e].years = swaption[e].years;
    }
    forwards_.assign(swaption.size(), 0.0);
    return {};
}

std::expected<std::span<const cap_point_tick>, std::string>
cap_floor_vol_surface_emitter::step(const cap_floor_market& market) {
    if (auto prepared = prepare(market.swaption, market.state.level_reversion); !prepared)
        return std::unexpected(prepared.error());
    // A rate whose backbone is not zero reads each caplet's forward at each expiry; a normal one
    // reads none.
    std::span<const double> forwards;
    if (market.state.backbone != 0.0) {
        for (std::size_t e = 0; e < market.swaption.size(); ++e) {
            const auto f = ores::analytics::quant::math::forward_swap_rate(
                market.curve, market.spot_date, market.swaption[e].years, index_years_);
            if (!f)
                return std::unexpected(f.error());
            forwards_[e] = *f;
        }
        forwards = forwards_;
    }
    if (auto read = caplet_law_.law->read(market.state, {}, forwards); !read)
        return std::unexpected("the caplet law: " + read.error());
    const auto law = caplet_law_.law->slices();
    for (std::size_t e = 0; e < market.swaption.size(); ++e) {
        const auto& p = market.swaption[e];
        mapped_[e].slice = ores::analytics::quant::service::caplet_slice_of(
            {.theta = p.theta, .rho = p.rho, .psi = p.psi},
            {.theta = p.law_theta, .rho = p.law_rho, .psi = p.law_psi},
            law[e]);
    }

    std::size_t index = 0;
    for (std::size_t m = 0; m < maturities_.size(); ++m) {
        auto& strip = strips_[m];
        if (auto filled = ores::analytics::quant::math::fill_cap_strip(
                market.curve, market.spot_date, maturities_[m].years, index_years_, rate_, strip);
            !filled)
            return std::unexpected(filled.error());
        const std::span<double> variances(variances_.data(), strip.size());
        const auto flat_at = [&](double strike) {
            for (std::size_t i = 0; i < strip.size(); ++i)
                variances[i] = ores::analytics::quant::service::essvi_total_variance(
                    ores::analytics::quant::service::essvi_slice_at(mapped_, strip[i].fixing_years),
                    strike - strip[i].forward);
            return ores::analytics::quant::math::cap_flat_normal_volatility(
                strip, variances, strike);
        };
        const double atm = ores::analytics::quant::math::cap_atm_strike(strip);
        const auto atm_volatility = flat_at(atm);
        if (!atm_volatility)
            return std::unexpected(std::format(
                "the {} cap at the money: {}", maturities_[m].maturity_id, atm_volatility.error()));
        const double deviation = *atm_volatility * std::sqrt(maturities_[m].years);
        if (!(deviation > 0.0) || !std::isfinite(deviation))
            return std::unexpected(std::format("the {} cap at the money has no finite deviation",
                                               maturities_[m].maturity_id));
        for (const auto& k : strikes_) {
            const double strike = k.rate.value_or(atm);
            const auto flat = k.rate ? flat_at(strike) : atm_volatility;
            quoting_[index] = flat ? std::optional(*flat) : std::nullopt;
            strikes_now_[index] = strike;
            wings_[index] = cap_wing_of((strike - atm) / deviation);
            ++index;
        }
    }

    // The step has succeeded: what it quoted replaces what the last step left.
    clean_.swap(quoting_);
    caplets_.expiries = mapped_;
    caplet_law_.followed = market.state;
    for (std::size_t c = 0; c < names_.size(); ++c) {
        const std::size_t base = c * clean_.size();
        for (std::size_t local = 0; local < clean_.size(); ++local) {
            const std::size_t at = base + local;
            auto& point = points_[at];
            point.strike = strikes_now_[local];
            if (!clean_[local]) {
                point.value = std::nullopt;
                point.stale = false;
                continue;
            }
            const auto observed =
                ores::analytics::quant::service::observe_contributor_point(*clean_[local],
                                                                           wings_[local],
                                                                           years_[local],
                                                                           published_[at],
                                                                           profiles_[c],
                                                                           streams_[c]);
            point.value = observed.value;
            point.stale = observed.stale;
            if (observed.value)
                published_[at] = observed.value;
        }
    }
    return std::span<const cap_point_tick>(points_);
}

std::optional<messaging::latent_law> latent_law_of(const cap_floor_vol_surface_emitter& emitter,
                                                   const std::string& underlying) {
    if (!emitter.followed() || !emitter.law())
        return std::nullopt;
    const latent_law_part part{
        .name = {}, .law = emitter.law(), .surface = &emitter.caplet_surface()};
    return latent_law_of(*emitter.followed(), std::span(&part, 1), underlying);
}

}
