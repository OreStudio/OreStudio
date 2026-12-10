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
#include "ores.synthetic.api/feeds/fx_vol_surface_emitter.hpp"
#include "ores.analytics.quant/service/latent_surface_start.hpp"
#include <algorithm>
#include <array>
#include <cmath>
#include <format>
#include <stdexcept>
#include <string_view>
#include <utility>

namespace ores::synthetic::feed {

using ores::analytics::quant::service::fx_vol_slice_market;
using ores::analytics::quant::service::fx_vol_surface_quotes;
using ores::analytics::quant::service::latent_surface_generator;
using ores::analytics::quant::service::observe_contributor_point;
using ores::analytics::quant::service::essvi_surface;

namespace {

constexpr double atm_delta = 0.5;

constexpr double identity_tolerance = 1e-12;

}

std::string fx_vol_point_label(double delta, bool butterfly) {
    return std::format(
        "{}{}", static_cast<int>(std::lround(delta * 100.0)), butterfly ? "BF" : "RR");
}

std::vector<latent_value> fx_vol_smile_values(std::span<const std::string> expiry_ids,
                                              std::span<const double> deltas,
                                              std::span<const double> clean) {
    const std::size_t per_expiry = 1 + 2 * deltas.size();
    std::vector<std::size_t> by_delta(deltas.size());
    for (std::size_t k = 0; k < by_delta.size(); ++k)
        by_delta[k] = k;
    std::ranges::sort(by_delta,
                      [&](std::size_t a, std::size_t b) { return deltas[a] < deltas[b]; });

    std::vector<latent_value> out;
    out.reserve(expiry_ids.size() * per_expiry);
    for (std::size_t i = 0; i < expiry_ids.size(); ++i) {
        const std::size_t base = i * per_expiry;
        if (base + per_expiry > clean.size())
            break;
        const double atm = clean[base];
        const auto wing = [&](std::size_t k, bool call) {
            const double rr = clean[base + 1 + 2 * k];
            const double bf = clean[base + 2 + 2 * k];
            const auto percent = static_cast<int>(std::lround(deltas[k] * 100.0));
            return latent_value{
                .label = std::format("{} {}{}", expiry_ids[i], percent, call ? "C" : "P"),
                .value = atm + bf + (call ? 0.5 : -0.5) * rr};
        };
        for (const auto k : by_delta)
            out.push_back(wing(k, false));
        out.push_back({.label = expiry_ids[i] + " " + std::string(fx_vol_atm_label), .value = atm});
        for (auto k = by_delta.rbegin(); k != by_delta.rend(); ++k)
            out.push_back(wing(*k, true));
    }
    return out;
}

std::expected<fx_vol_surface_emitter, std::string> fx_vol_surface_emitter::make(
    latent_surface_spec spec,
    double dt,
    std::vector<ores::analytics::quant::math::fx_quote_convention> conventions,
    std::vector<double> deltas) {
    for (const double delta : deltas)
        if (!(delta > 0.0 && delta <= atm_delta))
            return std::unexpected(std::format("The delta {} is not inside (0, 0.5].", delta));
    if (const auto fits = check_latent_surface(spec); !fits)
        return std::unexpected(fits.error());
    const auto& start = spec.law;
    auto& dynamics = spec.state;
    auto& contributors = spec.contributors;
    if (conventions.size() != start.expiries.size())
        return std::unexpected(
            std::format("A surface of {} expiries needs one convention for each, not {}.",
                        start.expiries.size(),
                        conventions.size()));
    const auto& correlation = dynamics.correlation;
    if (correlation.rows() != correlation.cols() || correlation.rows() == 0 ||
        !correlation.isIdentity(identity_tolerance))
        return std::unexpected(std::string(
            "A surface's shocks arrive correlated from the latent market, so its own matrix must "
            "be the identity. Correlating them here as well would apply the correlation twice."));

    auto generator = latent_surface_generator::make(start, std::move(dynamics), dt);
    if (!generator)
        return std::unexpected(generator.error());

    std::vector<ores::analytics::quant::service::latent_surface_expiry> law_expiries;
    law_expiries.reserve(start.expiries.size());
    for (const auto& e : start.expiries)
        law_expiries.push_back({.expiry_id = e.expiry_id, .years = e.years});
    auto law = ores::analytics::quant::service::surface_law::make(law_expiries);
    if (!law)
        return std::unexpected(law.error());

    fx_vol_surface_emitter emitter(std::move(*generator), std::move(*law));
    // The slices are laid out once: the expiry and the convention are fixed, and a step only
    // writes the market into them, so a tick copies no string.
    emitter.slices_.reserve(start.expiries.size());
    for (std::size_t i = 0; i < start.expiries.size(); ++i)
        emitter.slices_.push_back(
            {.expiry_id = start.expiries[i].expiry_id, .market = {}, .convention = conventions[i]});
    emitter.deltas_ = std::move(deltas);
    emitter.per_contributor_ = start.expiries.size() * (1 + 2 * emitter.deltas_.size());
    emitter.names_.reserve(contributors.size());
    emitter.profiles_.reserve(contributors.size());
    emitter.streams_.reserve(contributors.size());
    for (auto& c : contributors) {
        emitter.names_.push_back(std::move(c.source_name));
        emitter.profiles_.push_back(c.profile);
        emitter.streams_.push_back(std::move(c.stream));
    }

    // The layout is fixed once, so a step writes values and nothing else.
    const std::size_t total = emitter.names_.size() * emitter.per_contributor_;
    emitter.points_.reserve(total);
    for (const auto& name : emitter.names_) {
        static_cast<void>(name);
        for (const auto& expiry : start.expiries) {
            emitter.points_.push_back(fx_vol_point_tick{.expiry_id = expiry.expiry_id,
                                                        .label = std::string(fx_vol_atm_label)});
            for (const double delta : emitter.deltas_) {
                for (const bool butterfly : {false, true})
                    emitter.points_.push_back(
                        fx_vol_point_tick{.expiry_id = expiry.expiry_id,
                                          .label = fx_vol_point_label(delta, butterfly),
                                          .delta = delta});
            }
        }
    }
    emitter.clean_.assign(emitter.per_contributor_, 0.0);
    emitter.published_.assign(total, std::nullopt);
    return emitter;
}

std::span<const fx_vol_point_tick>
fx_vol_surface_emitter::step(std::span<const double> drivers,
                             std::span<const ores::analytics::quant::math::fx_market> markets) {
    if (drivers.size() != generator_.factor_count())
        throw std::invalid_argument(std::format(
            "A step reads {} driver(s), not {}.", generator_.factor_count(), drivers.size()));

    // Nothing is left for spot's own shock to move: the market has already correlated
    // the drivers this step advances on.
    // Checked before the surface advances: a step handed the wrong number of markets must not
    // move the state it would then have to undo.
    if (markets.size() != slices_.size())
        throw std::invalid_argument(
            std::format("A step reads {} market(s), not {}.", slices_.size(), markets.size()));
    const auto& surface = generator_.step(0.0, drivers);
    // The market of each expiry, as the caller hands it in: the feed resolved it from the run's
    // values this tick, so a curve's move reaches the strikes without a restart.
    for (std::size_t i = 0; i < markets.size(); ++i)
        slices_[i].market = markets[i];
    const auto quotes = fx_vol_surface_quotes(surface, slices_, deltas_);
    if (!quotes)
        throw std::invalid_argument(quotes.error());

    std::size_t clean_index = 0;
    for (const auto& slice : *quotes) {
        clean_[clean_index++] = slice.atm;
        for (std::size_t k = 0; k < deltas_.size(); ++k) {
            clean_[clean_index++] = slice.risk_reversals[k];
            clean_[clean_index++] = slice.butterflies[k];
        }
    }

    // The points and the clean values share one order, expiry by expiry, so a point's
    // place in that order names both its clean value and its expiry.
    const std::size_t per_expiry = 1 + 2 * deltas_.size();
    for (std::size_t c = 0; c < names_.size(); ++c) {
        const std::size_t base = c * per_contributor_;
        for (std::size_t local = 0; local < per_contributor_; ++local) {
            const std::size_t index = base + local;
            auto& point = points_[index];
            const double years = surface.expiries[local / per_expiry].years;
            const auto observed = observe_contributor_point(clean_[local],
                                                            0.5 - point.delta,
                                                            years,
                                                            published_[index],
                                                            profiles_[c],
                                                            streams_[c]);
            point.value = observed.value;
            point.stale = observed.stale;
            if (observed.value)
                published_[index] = observed.value;
        }
    }
    return points_;
}

namespace {

/// The bounds a reading of the law may meet, by the name the wire states.
constexpr std::array<std::pair<ores::analytics::quant::service::law_bound, std::string_view>, 6>
    law_bound_names{{
        {ores::analytics::quant::service::law_bound::gram_charlier, "gram_charlier"},
        {ores::analytics::quant::service::law_bound::curvature_floor, "curvature_floor"},
        {ores::analytics::quant::service::law_bound::rho_bound, "rho_bound"},
        {ores::analytics::quant::service::law_bound::psi_floor, "psi_floor"},
        {ores::analytics::quant::service::law_bound::butterfly, "butterfly"},
        {ores::analytics::quant::service::law_bound::calendar, "calendar"},
    }};

}

std::optional<messaging::latent_law> latent_law_of(const fx_vol_surface_emitter& emitter,
                                                   const std::string& underlying) {
    using ores::analytics::quant::service::held_by;
    if (!emitter.followed())
        return std::nullopt;
    const auto& state = *emitter.followed();
    messaging::latent_law law;
    law.underlying = underlying;
    law.factor_correlation = state.factor_correlation;
    law.skewness = state.skewness;
    law.excess_kurtosis = state.excess_kurtosis;
    for (const auto& f : state.active()) {
        messaging::latent_law_factor factor;
        factor.variance = f.variance;
        factor.long_run_variance = f.long_run_variance;
        factor.reversion = f.reversion;
        factor.volatility_of_variance = f.volatility_of_variance;
        factor.correlation = f.correlation;
        law.factors.push_back(factor);
    }
    const auto readings = emitter.law().readings();
    const auto expiries = emitter.law().expiries();
    const auto& quoted = emitter.surface().expiries;
    std::uint8_t acted = 0;
    for (std::size_t j = 0; j < readings.size(); ++j) {
        const auto& r = readings[j];
        acted |= r.held_by;
        messaging::latent_law_expiry expiry;
        expiry.expiry_id = expiries[j].expiry_id;
        expiry.years = expiries[j].years;
        expiry.atm_volatility = std::sqrt(r.smile.atm_variance);
        expiry.skew = r.smile.skew;
        expiry.curvature = r.smile.curvature;
        expiry.expansion_skew = r.expansion_skew;
        expiry.expansion_curvature = r.expansion_curvature;
        expiry.skewness = r.skewness;
        expiry.excess_kurtosis = r.excess_kurtosis;
        expiry.matched_theta = r.matched.theta;
        expiry.matched_rho = r.matched.rho;
        expiry.matched_psi = r.matched.psi;
        expiry.held_theta = r.held.theta;
        expiry.held_rho = r.held.rho;
        expiry.held_psi = r.held.psi;
        for (const auto& [bound, name] : law_bound_names)
            if (held_by(r.held_by, bound))
                expiry.held_by.emplace_back(name);
        if (j < quoted.size()) {
            expiry.quoted_theta = quoted[j].slice.theta;
            expiry.quoted_rho = quoted[j].slice.rho;
            expiry.quoted_psi = quoted[j].slice.psi;
        }
        law.expiries.push_back(std::move(expiry));
    }
    for (const auto& s : ores::analytics::quant::service::smile_law_settings()) {
        messaging::latent_law_setting setting;
        setting.name = s.name;
        setting.value = s.value;
        setting.set_in = s.set_in;
        for (const auto& [bound, name] : law_bound_names)
            if (s.bound == static_cast<std::uint8_t>(bound))
                setting.bound = name;
        setting.acted = (s.bound & acted) != 0;
        law.settings.push_back(std::move(setting));
    }
    return law;
}

std::vector<latent_value> latent_law_values(const messaging::latent_law& law) {
    std::vector<latent_value> values;
    values.reserve(law.expiries.size() * 4);
    for (const auto& e : law.expiries) {
        const auto label = [&](std::string_view what) {
            return std::format("{}{} {}", law_value_prefix, what, e.expiry_id);
        };
        values.push_back({.label = label("atm"), .value = e.atm_volatility});
        values.push_back({.label = label("skew"), .value = e.skew});
        values.push_back({.label = label("curvature"), .value = e.curvature});
        values.push_back(
            {.label = label("gap"),
             .value = std::sqrt(e.quoted_theta / e.years) - std::sqrt(e.held_theta / e.years)});
    }
    return values;
}


fx_vol_surface_emitter::fx_vol_surface_emitter(latent_surface_generator generator,
                                               ores::analytics::quant::service::surface_law law)
    : generator_(std::move(generator))
    , law_(std::move(law)) {}

std::expected<void, std::string>
fx_vol_surface_emitter::follow(const ores::analytics::quant::domain::volatility_state& state) {
    if (auto read = law_.read(state); !read)
        return std::unexpected(read.error());
    auto followed = generator_.follow(law_.slices());
    if (followed)
        followed_ = state;
    return followed;
}

const essvi_surface& fx_vol_surface_emitter::surface() const noexcept {
    return generator_.surface();
}

}
