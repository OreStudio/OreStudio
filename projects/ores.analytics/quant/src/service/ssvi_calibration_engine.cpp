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
#include "ores.analytics.quant/service/ssvi_calibration_engine.hpp"
#include <algorithm>
#include <array>
#include <cmath>
#include <cstddef>
#include <cstdint>
#include <format>
#include <iterator>
#include <limits>
#include <optional>
#include <ranges>
#include <span>
#include <utility>
#include <variant>
#include <vector>

namespace ores::analytics::quant::service {

namespace {

using math::fx_atm_reading;
using math::fx_wing_reading;

/// The objective of a point the convention cannot read, far above any real squared error.
constexpr double unreadable_penalty = 1e6;
/// Where a slice search stops: a step that lowers the sum of squares by less than a part in
/// 10^8, or by less than the square of a ten-millionth of a volatility, changes no pillar a reader
/// sees.
constexpr double search_tolerance = 1e-8;
constexpr double search_absolute_tolerance = 1e-14;
/// A slice held on the calendar bound against the expiry before it walks along the bound in
/// short steps: QuantExt's equity smiles took between 150 and 250 at their longest expiries.
constexpr int search_iterations = 300;
/// The step of the forward difference a Jacobian column is read with, as a part of each
/// parameter's scale. A reading is solved to a tolerance of its own, so a step much shorter than
/// this would difference that noise.
constexpr double difference_step = 1e-4;
constexpr std::int32_t atm_wing = -1;
/// The skews a slice search starts from: the middle, and one on each side of it, which guard an
/// expiry whose sum of squares has a second basin.
constexpr std::array<double, 3> start_skews{0.0, -0.5, 0.5};
/// The curvature a slice search starts from, as a multiple of root theta.
constexpr double start_curvature = 0.1;

/// A pillar as the objective reads it; its strings stay in the request.
struct fit_pillar final {
    double quoted;
    double weight;
    double log_moneyness;
    std::int32_t wing;
    ssvi_quote_kind kind;
};

struct fit_expiry final {
    double years;
    double start_theta;
    math::fx_market market;
    math::fx_quote_convention convention;
    std::uint32_t first_pillar;
    std::uint32_t pillar_count;
    std::uint32_t first_delta;
    std::uint32_t delta_count;
};

/// The whole fit in flat rows, with one wing buffer, so the objective allocates nothing.
struct fit_state final {
    std::vector<fit_expiry> expiries;
    std::vector<fit_pillar> pillars;
    /// Parallel to pillars, read only when the result is written.
    std::vector<const ssvi_pillar*> sources;
    std::vector<double> deltas;
    std::vector<fx_wing_reading> wings;

    [[nodiscard]] std::span<const fit_pillar> pillars_of(const fit_expiry& e) const noexcept {
        return std::span(pillars).subspan(e.first_pillar, e.pillar_count);
    }
    [[nodiscard]] std::span<const double> deltas_of(const fit_expiry& e) const noexcept {
        return std::span(deltas).subspan(e.first_delta, e.delta_count);
    }
};

/// One slice as a pillar reads it.
struct fit_slice final {
    essvi_slice slice;
    double years;
    [[nodiscard]] double volatility(double k) const noexcept {
        const double w = essvi_total_variance(slice, k);
        return w > 0.0 ? std::sqrt(w / years) : 0.0;
    }
};
std::expected<fx_atm_reading, std::string>
read(fit_state& state, const fit_expiry& expiry, const fit_slice& slice) {
    return math::read_smile([&](double k) { return slice.volatility(k); },
                            std::sqrt(slice.slice.theta / slice.years),
                            slice.years,
                            expiry.market,
                            expiry.convention,
                            state.deltas_of(expiry),
                            state.wings);
}

double model_value(const fit_pillar& pillar,
                   const fit_slice& slice,
                   const fx_atm_reading& atm,
                   std::span<const fx_wing_reading> wings) noexcept {
    switch (pillar.kind) {
        case ssvi_quote_kind::strike:
            return slice.volatility(pillar.log_moneyness);
        case ssvi_quote_kind::atm:
            return atm.volatility;
        case ssvi_quote_kind::risk_reversal:
            return wings[static_cast<std::size_t>(pillar.wing)].risk_reversal;
        case ssvi_quote_kind::butterfly:
            return wings[static_cast<std::size_t>(pillar.wing)].butterfly;
    }
    return std::numeric_limits<double>::quiet_NaN();
}

/// Writes an expiry's weighted residuals on a slice into @p out, one for each of its pillars.
/// Where the convention cannot read the slice, each residual carries an equal share of the
/// penalty and the answer is false.
bool residuals_of(fit_state& state,
                  const fit_expiry& expiry,
                  const fit_slice& slice,
                  std::span<double> out) {
    const auto atm = read(state, expiry, slice);
    const auto pillars = state.pillars_of(expiry);
    bool readable = atm.has_value();
    if (readable) {
        for (std::size_t p = 0; p < pillars.size(); ++p) {
            out[p] = std::sqrt(pillars[p].weight) *
                     (model_value(pillars[p], slice, *atm, state.wings) - pillars[p].quoted);
            readable = readable && std::isfinite(out[p]);
        }
    }
    if (!readable)
        std::ranges::fill(out, std::sqrt(unreadable_penalty / static_cast<double>(pillars.size())));
    return readable;
}

/// The strike pillars that fix a slice's three degrees of freedom without an ATM and a wing.
constexpr int enough_strike_pillars = 3;

std::string missing_pillars(bool has_atm, bool has_wing) {
    if (!has_atm && !has_wing)
        return "an ATM and a risk reversal and butterfly at one delta";
    return has_atm ? "a risk reversal and butterfly at one delta" : "an ATM";
}

std::expected<void, std::string> append(fit_state& state, const ssvi_expiry_quotes& expiry) {
    if (!(expiry.years > 0.0) || !std::isfinite(expiry.years))
        return std::unexpected("expiry " + expiry.expiry_id + " needs a positive time");
    if (!(expiry.market.forward() > 0.0) || !std::isfinite(expiry.market.forward()))
        return std::unexpected("expiry " + expiry.expiry_id + " needs a positive forward");

    const auto first_pillar = state.pillars.size();
    const auto first_delta = state.deltas.size();
    double start_theta = 0.0;
    bool has_atm = false;
    int strike_pillars = 0;
    double nearest_strike = std::numeric_limits<double>::infinity();
    std::vector<double> risk_reversals;
    std::vector<double> butterflies;
    for (const auto& pillar : expiry.pillars) {
        if (pillar.contributions.empty())
            continue;
        double weight = 0.0;
        double weighted = 0.0;
        for (const auto& [volatility, contribution_weight] : pillar.contributions) {
            if (!(contribution_weight > 0.0) || !std::isfinite(volatility))
                return std::unexpected("pillar " + pillar.point_id +
                                       " needs finite quotes with positive weights");
            weight += contribution_weight;
            weighted += contribution_weight * volatility;
        }
        const double quoted = weighted / weight;
        state.pillars.push_back({.quoted = quoted,
                                 .weight = weight,
                                 .log_moneyness = pillar.log_moneyness,
                                 .wing = atm_wing,
                                 .kind = pillar.kind});
        state.sources.push_back(&pillar);
        if (pillar.kind == ssvi_quote_kind::atm) {
            if (!(quoted > 0.0))
                return std::unexpected("pillar " + pillar.point_id + " needs a positive ATM");
            has_atm = true;
            start_theta = quoted * quoted * expiry.years;
            continue;
        }
        if (pillar.kind == ssvi_quote_kind::strike) {
            if (!(quoted > 0.0) || !std::isfinite(pillar.log_moneyness))
                return std::unexpected("pillar " + pillar.point_id +
                                       " needs a positive volatility at a finite strike");
            ++strike_pillars;
            if (!has_atm && std::abs(pillar.log_moneyness) < nearest_strike) {
                nearest_strike = std::abs(pillar.log_moneyness);
                start_theta = quoted * quoted * expiry.years;
            }
            continue;
        }
        if (!(pillar.delta > 0.0) || !(pillar.delta < 0.5))
            return std::unexpected("pillar " + pillar.point_id + " needs a delta below one half");
        state.deltas.push_back(pillar.delta);
        (pillar.kind == ssvi_quote_kind::risk_reversal ? risk_reversals : butterflies)
            .push_back(pillar.delta);
    }
    const bool has_wing = std::ranges::any_of(risk_reversals, [&](double d) {
        return std::ranges::find(butterflies, d) != butterflies.end();
    });
    if ((!has_atm || !has_wing) && strike_pillars < enough_strike_pillars)
        return std::unexpected("expiry " + expiry.expiry_id + " lacks " +
                               missing_pillars(has_atm, has_wing));

    const auto own_deltas = std::ranges::subrange(
        state.deltas.begin() + static_cast<std::ptrdiff_t>(first_delta), state.deltas.end());
    std::ranges::sort(own_deltas);
    const auto repeats = std::ranges::unique(own_deltas);
    state.deltas.erase(repeats.begin(), repeats.end());
    const auto delta_count = state.deltas.size() - first_delta;
    const auto deltas = std::span(state.deltas).subspan(first_delta, delta_count);
    for (auto i = first_pillar; i < state.pillars.size(); ++i) {
        if (state.pillars[i].kind == ssvi_quote_kind::risk_reversal ||
            state.pillars[i].kind == ssvi_quote_kind::butterfly)
            state.pillars[i].wing = static_cast<std::int32_t>(
                std::ranges::lower_bound(deltas, state.sources[i]->delta) - deltas.begin());
    }
    state.expiries.push_back(
        {.years = expiry.years,
         .start_theta = start_theta,
         .market = expiry.market,
         .convention = expiry.convention,
         .first_pillar = static_cast<std::uint32_t>(first_pillar),
         .pillar_count = static_cast<std::uint32_t>(state.pillars.size() - first_pillar),
         .first_delta = static_cast<std::uint32_t>(first_delta),
         .delta_count = static_cast<std::uint32_t>(delta_count)});
    state.wings.resize(std::max(state.wings.size(), delta_count));
    return {};
}

/**
 * The slice of a grid expiry: a quoted expiry's own, or between the two around it, with theta,
 * psi and rho psi each taken linearly in years. Two calendar-free slices bound every slice
 * between them by the same conditions, so the grid is calendar-free where the quotes are.
 */
std::expected<essvi_slice, std::string> interpolate_slice(const essvi_surface& surface,
                                                          const ssvi_grid_expiry& at) {
    const auto& fits = surface.expiries;
    if (!(at.years >= fits.front().years && at.years <= fits.back().years))
        return std::unexpected("grid expiry " + at.expiry_id + " lies outside the quoted expiries");
    const auto upper = std::ranges::lower_bound(fits, at.years, {}, &essvi_expiry::years);
    if (upper->years == at.years)
        return upper->slice;
    const auto& lo = std::prev(upper)->slice;
    const auto& hi = upper->slice;
    const double share =
        (at.years - std::prev(upper)->years) / (upper->years - std::prev(upper)->years);
    const auto between = [share](double a, double b) {
        return a + share * (b - a);
    };
    const double psi = between(lo.psi, hi.psi);
    const double x = between(lo.rho * lo.psi, hi.rho * hi.psi);
    return essvi_slice{
        .theta = between(lo.theta, hi.theta), .rho = psi > 0.0 ? x / psi : 0.0, .psi = psi};
}

std::expected<double, std::string> grid_log_moneyness(const ssvi_grid_expiry& expiry,
                                                      const ssvi_grid_strike& strike,
                                                      const essvi_slice& slice) {
    if (const auto* fixed = std::get_if<ssvi_log_moneyness_strike>(&strike.at))
        return fixed->value;
    if (!(expiry.market.spot > 0.0))
        return std::unexpected("grid expiry " + expiry.expiry_id +
                               " has no market to resolve strike " + strike.strike_id);
    const fit_slice smile_slice{.slice = slice, .years = expiry.years};
    const auto smile = [&](double k) {
        return smile_slice.volatility(k);
    };
    const double level = std::sqrt(slice.theta / expiry.years);
    const auto resolved =
        std::holds_alternative<ssvi_atm_strike>(strike.at) ?
            math::smile_atm_log_moneyness(smile,
                                          level,
                                          expiry.years,
                                          expiry.market,
                                          expiry.convention.atm,
                                          expiry.convention.delta) :
            math::smile_delta_log_moneyness(smile,
                                            level,
                                            expiry.years,
                                            expiry.market,
                                            std::get<ssvi_delta_strike>(strike.at).type,
                                            std::get<ssvi_delta_strike>(strike.at).side,
                                            std::get<ssvi_delta_strike>(strike.at).delta);
    if (!resolved)
        return std::unexpected("strike " + strike.strike_id + " at grid expiry " +
                               expiry.expiry_id + ": " + resolved.error());
    return *resolved;
}

/// What a reader is told about a slice that admits arbitrage.
std::string described(const essvi_violation& v, const essvi_surface& surface) {
    const auto at = std::ranges::find(surface.expiries, v.expiry_id, &essvi_expiry::expiry_id);
    const auto& s = at->slice;
    if (v.kind == essvi_arbitrage_kind::butterfly)
        return std::format("the smile's density is negative: psi {:.6g} at rho {:.4g} and theta "
                           "{:.6g} passes the butterfly bounds",
                           s.psi,
                           s.rho,
                           s.theta);
    const auto& before = *std::prev(at);
    return std::format("the slice crosses the one of expiry {}: theta {:.6g} against {:.6g}",
                       before.expiry_id,
                       s.theta,
                       before.slice.theta);
}

std::vector<double> strikes_of(const fit_pillar& pillar,
                               double forward,
                               const fx_atm_reading& atm,
                               std::span<const fx_wing_reading> wings) {
    if (pillar.kind == ssvi_quote_kind::strike)
        return {forward * std::exp(pillar.log_moneyness)};
    if (pillar.kind == ssvi_quote_kind::atm)
        return {atm.strike};
    const auto& wing = wings[static_cast<std::size_t>(pillar.wing)];
    return {wing.put_strike, wing.call_strike};
}

}

std::expected<ssvi_calibration, std::string> calibrate_ssvi(const ssvi_request& request) {
    if (request.expiries.empty())
        return std::unexpected("the calibration needs at least one expiry");
    fit_state state;
    state.expiries.reserve(request.expiries.size());
    for (const auto& expiry : request.expiries) {
        if (!state.expiries.empty() && !(expiry.years > state.expiries.back().years))
            return std::unexpected("expiry " + expiry.expiry_id +
                                   " is not after the expiry before it");
        if (auto appended = append(state, expiry); !appended)
            return std::unexpected(appended.error());
    }
    ssvi_calibration out;
    out.surface.ladder = expiry_ladder::one_underlying;
    out.surface.expiries.reserve(state.expiries.size());
    out.pillars.reserve(state.pillars.size());
    out.converged = true;
    std::optional<essvi_slice> earlier;
    for (std::size_t e = 0; e < state.expiries.size(); ++e) {
        const auto& expiry = state.expiries[e];
        const auto& source = request.expiries[e];
        // Each expiry is the shared slice search with the expiry's own quotes read off the slice
        // in its convention, held against the slice before it, since every expiry of a pair is
        // an option on one underlying.
        const auto residuals = [&](const essvi_slice& slice, std::span<double> r) {
            residuals_of(state, expiry, {.slice = slice, .years = expiry.years}, r);
        };
        const essvi_search_options options{.difference_step = difference_step,
                                           .tolerance = search_tolerance,
                                           .absolute_tolerance = search_absolute_tolerance,
                                           .max_iterations = search_iterations,
                                           .held = true,
                                           .earlier = earlier};
        std::optional<essvi_slice_search> best;
        for (const double rho : start_skews) {
            const essvi_slice start{.theta = expiry.start_theta,
                                    .rho = rho,
                                    .psi = start_curvature * std::sqrt(expiry.start_theta)};
            auto found = search_essvi_slice(residuals, expiry.pillar_count, start, options);
            if (!best || found.value < best->value)
                best = found;
        }
        out.converged = out.converged && best->converged;
        earlier = best->slice;
        out.surface.expiries.push_back(
            {.expiry_id = source.expiry_id, .years = expiry.years, .slice = best->slice});
        const fit_slice slice{.slice = best->slice, .years = expiry.years};
        const auto atm = read(state, expiry, slice);
        if (!atm)
            return std::unexpected("expiry " + source.expiry_id +
                                   " cannot be read on its fitted smile: " + atm.error());
        const auto pillars = state.pillars_of(expiry);
        for (std::size_t p = 0; p < pillars.size(); ++p) {
            const double fitted = model_value(pillars[p], slice, *atm, state.wings);
            const double error = fitted - pillars[p].quoted;
            out.pillars.push_back(
                {.point_id = state.sources[expiry.first_pillar + p]->point_id,
                 .expiry_id = source.expiry_id,
                 .quoted = pillars[p].quoted,
                 .fitted = fitted,
                 .error = error,
                 .strikes = strikes_of(pillars[p], expiry.market.forward(), *atm, state.wings),
                 .beyond_tolerance = std::abs(error) > request.pillar_tolerance});
        }
    }
    for (const auto& grid_expiry : request.grid_expiries) {
        const auto slice = interpolate_slice(out.surface, grid_expiry);
        if (!slice)
            return std::unexpected(slice.error());
        for (const auto& strike : request.grid_strikes) {
            const auto k = grid_log_moneyness(grid_expiry, strike, *slice);
            if (!k)
                return std::unexpected(k.error());
            const double w = essvi_total_variance(*slice, *k);
            out.grid.push_back({.expiry_id = grid_expiry.expiry_id,
                                .strike_id = strike.strike_id,
                                .log_moneyness = *k,
                                .total_variance = w,
                                .volatility = std::sqrt(w / grid_expiry.years)});
        }
    }
    for (const auto& v : essvi_violations(out.surface))
        out.violations.push_back({.kind = v.kind == essvi_arbitrage_kind::calendar ?
                                              ssvi_arbitrage_kind::calendar :
                                              ssvi_arbitrage_kind::butterfly,
                                  .expiry_id = v.expiry_id,
                                  .description = described(v, out.surface)});
    return out;
}

std::vector<std::expected<ssvi_calibration, std::string>>
calibrate_ssvi_batch(std::span<const ssvi_request> requests) {
    std::vector<std::expected<ssvi_calibration, std::string>> out;
    out.reserve(requests.size());
    for (const auto& request : requests)
        out.push_back(calibrate_ssvi(request));
    return out;
}

}
