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
#include "ores.analytics.quant/service/essvi_surface.hpp"
#include "ores.analytics.quant/math/levenberg_marquardt.hpp"
#include <Eigen/Dense>
#include <algorithm>
#include <array>
#include <cmath>
#include <format>
#include <iterator>
#include <set>

namespace ores::analytics::quant::service {

namespace {

/// Both butterfly conditions with the margin a held slice keeps, in psi and x = rho psi.
bool inside_butterfly(double theta, double psi, double x) noexcept {
    const double m = essvi_butterfly_margin;
    return psi + std::abs(x) <= m * 4.0 && psi * (psi + std::abs(x)) <= m * m * 4.0 * theta;
}

/// A slice from theta, psi and x = rho psi.
essvi_slice from_x(double theta, double psi, double x) noexcept {
    return {.theta = theta, .rho = psi > 0.0 ? x / psi : 0.0, .psi = psi};
}

/// The slice held alone: the floor, the bound on rho and the butterfly bounds, keeping rho.
essvi_slice hold_alone(const essvi_slice& wanted) noexcept {
    const double theta = wanted.theta;
    const double rho = std::clamp(wanted.rho, -essvi_rho_bound, essvi_rho_bound);
    const double wing = 1.0 + std::abs(rho);
    const double psi = std::min({std::max(wanted.psi, essvi_psi_floor * std::sqrt(theta)),
                                 essvi_butterfly_margin * 4.0 / wing,
                                 essvi_butterfly_margin * std::sqrt(4.0 * theta / wing)});
    return {.theta = theta, .rho = rho, .psi = psi};
}

}

double essvi_total_variance(const essvi_slice& s, double k) noexcept {
    const double phi = s.psi / s.theta;
    const double shifted = phi * k + s.rho;
    return 0.5 * s.theta *
           (1.0 + s.rho * phi * k + std::sqrt(shifted * shifted + 1.0 - s.rho * s.rho));
}

bool essvi_butterfly_free(const essvi_slice& s) noexcept {
    const double wing = 1.0 + std::abs(s.rho);
    return s.theta > 0.0 && s.psi > 0.0 && std::abs(s.rho) < 1.0 && s.psi * wing < 4.0 &&
           s.psi * s.psi * wing <= 4.0 * s.theta;
}

bool essvi_calendar_free(const essvi_slice& earlier, const essvi_slice& later) noexcept {
    constexpr double tolerance = essvi_calendar_tolerance;
    return later.theta > earlier.theta &&
           later.psi * earlier.theta <= earlier.psi * later.theta * (1.0 + tolerance) &&
           std::abs(later.rho * later.psi - earlier.rho * earlier.psi) <=
               later.psi - earlier.psi + tolerance * later.psi;
}

essvi_slice hold_essvi_slice(const essvi_slice& wanted,
                             const std::optional<essvi_slice>& earlier) noexcept {
    const auto alone = hold_alone(wanted);
    if (!earlier || !(wanted.theta > earlier->theta))
        return alone;

    const auto& e = *earlier;
    const double theta = wanted.theta;
    const double earlier_x = e.rho * e.psi;
    const double psi = std::clamp(alone.psi, e.psi, e.psi * theta / e.theta);
    const double reach = psi - e.psi;
    double x = std::clamp(alone.rho * psi, earlier_x - reach, earlier_x + reach);
    x = std::clamp(x, -essvi_rho_bound * psi, essvi_rho_bound * psi);
    if (inside_butterfly(theta, psi, x))
        return from_x(theta, psi, x);

    // The earlier slice's psi and x are free of both at the later theta, and the conditions on
    // the calendar and on rho hold along the segment to the candidate, so the largest share of
    // the move the butterfly bounds allow is found by bisection.
    double lo = 0.0;
    double hi = 1.0;
    for (int i = 0; i < 40; ++i) {
        const double mid = 0.5 * (lo + hi);
        if (inside_butterfly(theta, e.psi + mid * reach, earlier_x + mid * (x - earlier_x)))
            lo = mid;
        else
            hi = mid;
    }
    return from_x(theta, e.psi + lo * reach, earlier_x + lo * (x - earlier_x));
}

void hold_essvi_surface(std::span<essvi_expiry> expiries, expiry_ladder ladder) noexcept {
    std::optional<essvi_slice> earlier;
    for (auto& e : expiries) {
        e.slice = hold_essvi_slice(e.slice, earlier);
        if (ladder == expiry_ladder::one_underlying)
            earlier = e.slice;
    }
}

essvi_slice essvi_slice_at(std::span<const essvi_expiry> expiries, double years) noexcept {
    const auto at_volatility = [years](const essvi_expiry& nearest) {
        const double theta = nearest.slice.theta * years / nearest.years;
        return essvi_slice{.theta = theta,
                           .rho = nearest.slice.rho,
                           .psi = nearest.slice.psi * std::sqrt(theta / nearest.slice.theta)};
    };
    if (years <= expiries.front().years)
        return years == expiries.front().years ? expiries.front().slice :
                                                 at_volatility(expiries.front());
    if (years >= expiries.back().years)
        return years == expiries.back().years ? expiries.back().slice :
                                                at_volatility(expiries.back());
    const auto upper = std::ranges::lower_bound(expiries, years, {}, &essvi_expiry::years);
    if (upper->years == years)
        return upper->slice;
    const auto& lo = std::prev(upper)->slice;
    const auto& hi = upper->slice;
    const double share =
        (years - std::prev(upper)->years) / (upper->years - std::prev(upper)->years);
    const auto between = [share](double a, double b) {
        return a + share * (b - a);
    };
    const double psi = between(lo.psi, hi.psi);
    const double x = between(lo.rho * lo.psi, hi.rho * hi.psi);
    return {.theta = between(lo.theta, hi.theta), .rho = psi > 0.0 ? x / psi : 0.0, .psi = psi};
}

std::vector<essvi_violation> essvi_violations(const essvi_surface& surface) {
    std::vector<essvi_violation> out;
    const essvi_expiry* earlier = nullptr;
    for (const auto& e : surface.expiries) {
        if (!essvi_butterfly_free(e.slice))
            out.push_back({.kind = essvi_arbitrage_kind::butterfly, .expiry_id = e.expiry_id});
        if (surface.ladder == expiry_ladder::one_underlying && earlier &&
            !essvi_calendar_free(earlier->slice, e.slice))
            out.push_back({.kind = essvi_arbitrage_kind::calendar, .expiry_id = e.expiry_id});
        earlier = &e;
    }
    return out;
}

essvi_slice_search search_essvi_slice(const essvi_residuals& residuals,
                                      std::size_t residual_count,
                                      const essvi_slice& start,
                                      const essvi_search_options& options) {
    const double theta0 = start.theta;
    const auto slice_of = [](const Eigen::VectorXd& x) {
        return essvi_slice{.theta = x[0], .rho = x[1], .psi = x[2]};
    };
    // A held search reads every point at its held slice, so the differences see the hold and a
    // direction it blocks has no slope: the steps follow the bound rather than leave it and be
    // pulled back.
    const auto read = [&](const Eigen::VectorXd& x, Eigen::VectorXd& r) {
        const auto slice =
            options.held ? hold_essvi_slice(slice_of(x), options.earlier) : slice_of(x);
        residuals(slice, std::span(r.data(), static_cast<std::size_t>(r.size())));
    };
    const auto project = [&](Eigen::VectorXd& x) {
        x[0] = std::max(x[0], theta0 * 1e-6);
        x[1] = std::clamp(x[1], -essvi_rho_bound, essvi_rho_bound);
        x[2] = std::max(x[2], essvi_psi_floor * std::sqrt(x[0]));
        if (options.held) {
            const auto held = hold_essvi_slice(slice_of(x), options.earlier);
            x << held.theta, held.rho, held.psi;
        }
        if (options.pinned_rho)
            x[1] = *options.pinned_rho;
        if (options.pinned_psi)
            x[2] = *options.pinned_psi;
    };
    // Forward differences, each step a part of the parameter's own scale, since theta and psi
    // are of the order of a total variance and its root while rho is of order one. The step in
    // rho points at zero, so the stepped rho stays inside its bound.
    const auto jacobian =
        [&](const Eigen::VectorXd& x, const Eigen::VectorXd& r, Eigen::MatrixXd& j) {
            const std::array<double, 3> scale{theta0, 1.0, std::sqrt(theta0)};
            Eigen::VectorXd moved_r(r.size());
            for (Eigen::Index k = 0; k < 3; ++k) {
                // A pinned parameter has no slope, so no step moves it.
                if ((k == 1 && options.pinned_rho) || (k == 2 && options.pinned_psi)) {
                    j.col(k).setZero();
                    continue;
                }
                Eigen::VectorXd moved = x;
                double h = options.difference_step * scale[static_cast<std::size_t>(k)];
                if (k == 1 && x[1] > 0.0)
                    h = -h;
                moved[k] += h;
                read(moved, moved_r);
                j.col(k) = (moved_r - r) / h;
            }
        };
    Eigen::VectorXd x(3);
    x << start.theta, options.pinned_rho.value_or(start.rho), options.pinned_psi.value_or(start.psi);
    const auto found = math::levenberg_marquardt(read,
                                                 jacobian,
                                                 project,
                                                 std::move(x),
                                                 static_cast<Eigen::Index>(residual_count),
                                                 {.tolerance = options.tolerance,
                                                  .absolute_tolerance = options.absolute_tolerance,
                                                  .max_iterations = options.max_iterations});
    return {.slice = slice_of(found.x), .value = found.value, .converged = found.converged};
}

std::expected<essvi_slice_fit, std::string> fit_essvi_slice(std::span<const essvi_quote> quotes,
                                                            double years) {
    return fit_essvi_slice(quotes, years, essvi_slice_pins{});
}

std::expected<essvi_slice_fit, std::string> fit_essvi_slice(std::span<const essvi_quote> quotes,
                                                            double years,
                                                            const essvi_slice_pins& pins) {
    if (pins.rho && !(std::abs(*pins.rho) <= essvi_rho_bound))
        return std::unexpected(
            std::format("A pinned rho of {} is outside the bound of {}.", *pins.rho, essvi_rho_bound));
    if (pins.psi && !(*pins.psi > 0.0 && std::isfinite(*pins.psi)))
        return std::unexpected(
            std::format("A pinned psi of {} is not positive and finite.", *pins.psi));
    if (!(years > 0.0 && std::isfinite(years)))
        return std::unexpected(std::format("An expiry of {} years cannot be fitted.", years));
    std::set<double> monies;
    for (const auto& q : quotes) {
        if (!(q.volatility > 0.0 && std::isfinite(q.volatility)))
            return std::unexpected(std::format("The quote at money {} states a volatility of {}, "
                                               "which is not positive and finite.",
                                               q.money,
                                               q.volatility));
        if (!(q.weight > 0.0 && std::isfinite(q.weight)))
            return std::unexpected(std::format(
                "The quote at money {} carries a weight of {}, which is not positive and finite.",
                q.money,
                q.weight));
        if (!std::isfinite(q.money))
            return std::unexpected(std::string("A quote's money is not finite."));
        monies.insert(q.money);
    }
    const std::size_t needed = 3 - (pins.rho ? 1U : 0U) - (pins.psi ? 1U : 0U);
    if (monies.size() < needed && needed == 3)
        return std::unexpected(std::format(
            "A slice needs quotes at three distinct monies, and {} are given.", monies.size()));
    if (monies.size() < needed)
        return std::unexpected(
            std::format("A slice with {} pinned parameter(s) needs quotes at {} distinct monies, "
                        "and {} are given.",
                        3 - needed,
                        needed,
                        monies.size()));

    const auto nearest = std::ranges::min_element(
        quotes, {}, [](const essvi_quote& q) { return std::abs(q.money); });
    const double theta0 = nearest->volatility * nearest->volatility * years;
    const auto residuals = [&](const essvi_slice& slice, std::span<double> r) {
        for (std::size_t i = 0; i < quotes.size(); ++i) {
            const double w = essvi_total_variance(slice, quotes[i].money);
            const double fitted = w > 0.0 ? std::sqrt(w / years) : 0.0;
            r[i] = std::sqrt(quotes[i].weight) * (fitted - quotes[i].volatility);
        }
    };
    const auto found =
        search_essvi_slice(residuals,
                           quotes.size(),
                           {.theta = theta0, .rho = 0.0, .psi = 0.1 * std::sqrt(theta0)},
                           {.pinned_rho = pins.rho, .pinned_psi = pins.psi});
    essvi_slice_fit fit{.slice = found.slice, .converged = found.converged};
    for (const auto& q : quotes) {
        const double w = essvi_total_variance(fit.slice, q.money);
        const double fitted = w > 0.0 ? std::sqrt(w / years) : 0.0;
        fit.max_error = std::max(fit.max_error, std::abs(fitted - q.volatility));
    }
    return fit;
}

}
