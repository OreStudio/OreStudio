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
#include "ores.synthetic.api/feeds/swaption_vol_surface_emitter.hpp"
#include "ores.synthetic.api/feeds/derived_ir_vol.hpp"
#include <cmath>
#include <format>
#include <numbers>
#include <set>
#include <stdexcept>
#include <utility>

namespace ores::synthetic::feed {

using ores::analytics::quant::service::essvi_surface;
using ores::analytics::quant::service::latent_surface_generator;
using ores::analytics::quant::service::observe_contributor_point;

namespace {

/**
 * How far a strike d ATM deviations from the money sits from ATM, as the noise reads a wing:
 * 0.5 less the normal delta of the strike, Phi(-|d|).
 */
double wing_of(double distance) {
    return 0.5 * std::erf(std::abs(distance) / std::numbers::sqrt2);
}

}

std::expected<swaption_vol_surface_emitter, std::string> swaption_vol_surface_emitter::make(
    std::vector<ores::analytics::quant::service::latent_surface_expiry> expiries,
    std::vector<swaption_term> terms,
    ores::analytics::quant::service::latent_surface_dynamics dynamics,
    std::vector<latent_contributor_spec> contributors,
    double dt,
    const ores::analytics::quant::domain::volatility_state& state,
    std::span<const double> forwards) {
    if (terms.empty())
        return std::unexpected(std::string("A swaption surface quotes at least one swap tenor."));
    std::set<std::string> seen;
    for (const auto& term : terms) {
        if (!(term.years > 0.0) || !std::isfinite(term.years))
            return std::unexpected(
                std::format("The swap tenor '{}' of {} years is not positive and finite.",
                            term.term_id,
                            term.years));
        if (!seen.insert(term.term_id).second)
            return std::unexpected(
                std::format("The swap tenor '{}' is named twice.", term.term_id));
    }
    if (contributors.empty())
        return std::unexpected(std::string("A swaption surface needs at least one contributor."));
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

    swaption_vol_surface_emitter emitter;
    emitter.terms_ = std::move(terms);
    emitter.expiry_count_ = expiries.size();
    if (auto checked = emitter.check_forwards(forwards); !checked)
        return std::unexpected(checked.error());
    // Each tenor's own matrix is the identity: its underlying's, its forward variances', then its
    // skew's and its curvature's, because the latent market correlates the shocks.
    const auto size = static_cast<Eigen::Index>(expiries.size() + 3);
    dynamics.correlation = Eigen::MatrixXd::Identity(size, size);
    for (std::size_t t = 0; t < emitter.terms_.size(); ++t) {
        auto law = ores::analytics::quant::service::swaption_tenor_law(
            expiries, emitter.terms_[t].years, state.level_reversion);
        if (!law)
            return std::unexpected(law.error());
        if (auto read = law->read(state, {}, emitter.forwards_of(forwards, t)); !read)
            return std::unexpected(
                std::format("The {} tenor: {}", emitter.terms_[t].term_id, read.error()));
        const essvi_surface start{
            .expiries = {law->expiries().begin(), law->expiries().end()},
            .ladder = ores::analytics::quant::service::expiry_ladder::own_underlyings};
        auto generator = latent_surface_generator::make(start, dynamics, dt);
        if (!generator)
            return std::unexpected(
                std::format("The {} tenor: {}", emitter.terms_[t].term_id, generator.error()));
        emitter.driver_count_ += generator->factor_count();
        emitter.generators_.push_back(std::move(*generator));
        emitter.laws_.push_back(std::move(*law));
    }
    emitter.followed_ = state;

    emitter.names_.reserve(contributors.size());
    emitter.profiles_.reserve(contributors.size());
    emitter.streams_.reserve(contributors.size());
    for (auto& c : contributors) {
        emitter.names_.push_back(std::move(c.source_name));
        emitter.profiles_.push_back(c.profile);
        emitter.streams_.push_back(std::move(c.stream));
    }
    const std::size_t per_contributor =
        emitter.terms_.size() * expiries.size() * derived_ir_strike_levels.size();
    emitter.points_.reserve(emitter.names_.size() * per_contributor);
    for (std::size_t c = 0; c < emitter.names_.size(); ++c)
        for (const auto& term : emitter.terms_)
            for (const auto& expiry : expiries)
                for (const auto level : derived_ir_strike_levels)
                    emitter.points_.push_back({.term_id = term.term_id,
                                               .expiry_id = expiry.expiry_id,
                                               .strike = std::string(level),
                                               .distance = *derived_ir_strike_distance(level)});
    emitter.clean_.assign(per_contributor, 0.0);
    emitter.years_.reserve(per_contributor);
    for (std::size_t t = 0; t < emitter.terms_.size(); ++t)
        for (const auto& expiry : expiries)
            emitter.years_.insert(
                emitter.years_.end(), derived_ir_strike_levels.size(), expiry.years);
    emitter.published_.assign(emitter.points_.size(), std::nullopt);
    return emitter;
}

std::span<const double> swaption_vol_surface_emitter::forwards_of(std::span<const double> forwards,
                                                                  std::size_t t) const {
    if (forwards.empty())
        return {};
    return forwards.subspan(t * expiry_count_, expiry_count_);
}

std::expected<void, std::string>
swaption_vol_surface_emitter::check_forwards(std::span<const double> forwards) const {
    const std::size_t pillars = terms_.size() * expiry_count_;
    if (!forwards.empty() && forwards.size() != pillars)
        return std::unexpected(std::format(
            "A swaption surface of {} pillar(s) reads one forward for each or none, not {}.",
            pillars,
            forwards.size()));
    return {};
}

std::span<const swaption_point_tick>
swaption_vol_surface_emitter::step(std::span<const double> drivers) {
    if (drivers.size() != driver_count_)
        throw std::invalid_argument(
            std::format("A step reads {} driver(s), not {}.", driver_count_, drivers.size()));
    std::size_t clean_index = 0;
    std::size_t first = 0;
    for (auto& generator : generators_) {
        const auto count = generator.factor_count();
        const auto& surface = generator.step(0.0, drivers.subspan(first, count));
        first += count;
        for (const auto& expiry : surface.expiries) {
            const double root = std::sqrt(expiry.slice.theta);
            for (const auto level : derived_ir_strike_levels) {
                const double money = *derived_ir_strike_distance(level) * root;
                clean_[clean_index++] = std::sqrt(
                    ores::analytics::quant::service::essvi_total_variance(expiry.slice, money) /
                    expiry.years);
            }
        }
    }
    for (std::size_t c = 0; c < names_.size(); ++c) {
        const std::size_t base = c * clean_.size();
        for (std::size_t local = 0; local < clean_.size(); ++local) {
            const std::size_t index = base + local;
            auto& point = points_[index];
            const auto observed = observe_contributor_point(clean_[local],
                                                            wing_of(point.distance),
                                                            years_[local],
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

std::expected<void, std::string>
swaption_vol_surface_emitter::follow(const ores::analytics::quant::domain::volatility_state& state,
                                     std::span<const double> forwards) {
    if (auto checked = check_forwards(forwards); !checked)
        return std::unexpected(checked.error());
    // Every tenor's law reads the state before any surface moves, so a state one tenor refuses
    // leaves every surface where it was.
    for (std::size_t t = 0; t < terms_.size(); ++t)
        if (auto read = laws_[t].read(state, {}, forwards_of(forwards, t)); !read) {
            followed_.reset();
            return std::unexpected(
                std::format("The {} tenor: {}", terms_[t].term_id, read.error()));
        }
    for (std::size_t t = 0; t < terms_.size(); ++t)
        if (auto moved = generators_[t].follow(laws_[t].slices()); !moved) {
            followed_.reset();
            return std::unexpected(
                std::format("The {} tenor: {}", terms_[t].term_id, moved.error()));
        }
    followed_ = state;
    return {};
}


std::optional<messaging::latent_law> latent_law_of(const swaption_vol_surface_emitter& emitter,
                                                   const std::string& underlying) {
    if (!emitter.followed())
        return std::nullopt;
    std::vector<latent_law_part> parts;
    parts.reserve(emitter.terms().size());
    for (std::size_t t = 0; t < emitter.terms().size(); ++t)
        parts.push_back({.name = emitter.terms()[t].term_id,
                         .law = &emitter.law(t),
                         .surface = &emitter.surface(t)});
    return latent_law_of(*emitter.followed(), parts, underlying);
}

}
