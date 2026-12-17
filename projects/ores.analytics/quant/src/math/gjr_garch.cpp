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
#include "ores.analytics.quant/math/gjr_garch.hpp"
#include "ores.analytics.quant/math/nelder_mead.hpp"
#include "ores.analytics.quant/math/normal.hpp"
#include <algorithm>
#include <array>
#include <cmath>
#include <cstddef>
#include <limits>
#include <numbers>
#include <optional>

namespace ores::analytics::quant::math {

namespace {

/// The cost of a shape outside the admissible region, large enough that the simplex leaves it.
constexpr double inadmissible_shape_cost = 1e10;

}

std::expected<gjr_garch_model, std::string>
gjr_garch_model::make(const gjr_garch_shape& shape,
                      double long_run_variance,
                      double p_minus,
                      std::optional<long_run_component> long_run) {
    const auto finite = [](double v) {
        return std::isfinite(v);
    };
    if (!finite(shape.alpha) || !finite(shape.gamma) || !finite(shape.beta))
        return std::unexpected("the GJR-GARCH parameters must be finite");
    if (shape.alpha < 0.0)
        return std::unexpected("alpha must not be negative");
    if (shape.beta < 0.0)
        return std::unexpected("beta must not be negative");
    if (shape.alpha + shape.gamma < 0.0)
        return std::unexpected(
            "alpha + gamma must not be negative, or a fall would lower the variance");
    if (!(p_minus >= 0.0 && p_minus <= 1.0))
        return std::unexpected("p_minus must lie in [0, 1]");
    if (!(long_run_variance > 0.0) || !finite(long_run_variance))
        return std::unexpected("the long-run variance must be positive and finite");
    const double persistence = shape.alpha + shape.beta + shape.gamma * p_minus;
    if (!(persistence < 1.0))
        return std::unexpected("the persistence alpha + beta + gamma * p_minus must be below one");
    if (long_run) {
        if (!finite(long_run->persistence) || !finite(long_run->reaction))
            return std::unexpected("the long-run component's parameters must be finite");
        if (long_run->reaction < 0.0)
            return std::unexpected("the long-run component's reaction must not be negative");
        if (!(long_run->persistence > persistence && long_run->persistence < 1.0))
            return std::unexpected("the long-run component's persistence must lie above the "
                                   "short-run persistence and below one");
    }
    return gjr_garch_model(shape, long_run_variance, p_minus, long_run);
}

bool gjr_garch_model::admissible(const gjr_garch_shape& shape,
                                 double p_minus,
                                 std::optional<long_run_component> long_run) noexcept {
    const double persistence = shape.alpha + shape.beta + shape.gamma * p_minus;
    const bool short_run = std::isfinite(shape.alpha) && std::isfinite(shape.gamma) &&
                           std::isfinite(shape.beta) && shape.alpha >= 0.0 && shape.beta >= 0.0 &&
                           shape.alpha + shape.gamma >= 0.0 && p_minus >= 0.0 && p_minus <= 1.0 &&
                           persistence < 1.0;
    if (!short_run || !long_run)
        return short_run;
    return std::isfinite(long_run->reaction) && long_run->reaction >= 0.0 &&
           long_run->persistence > persistence && long_run->persistence < 1.0;
}

gjr_garch_model::gjr_garch_model(const gjr_garch_shape& shape,
                                 double long_run_variance,
                                 double p_minus,
                                 std::optional<long_run_component> long_run)
    : shape_(shape)
    , long_run_(long_run)
    , long_run_variance_(long_run_variance)
    , p_minus_(p_minus)
    , omega_(long_run_variance * (1.0 - (shape.alpha + shape.beta + shape.gamma * p_minus))) {}

garch_variance gjr_garch_model::next(const garch_variance& state, double shock) const noexcept {
    const double reaction = shock < 0.0 ? shape_.alpha + shape_.gamma : shape_.alpha;
    const double squared = shock * shock;
    if (!long_run_)
        return {.variance = omega_ + reaction * squared + shape_.beta * state.variance,
                .level = long_run_variance_};
    // A component may go negative in a sample, as Engle and Lee's form allows; a floor far
    // below any level a market reaches keeps the variance positive for the likelihood and the
    // process, and leaves every path that stays above it exactly as the recursion gives it.
    const double floor = 1e-4 * long_run_variance_;
    const double k = shape_.alpha + shape_.gamma * p_minus_;
    const double level =
        std::max(floor,
                 long_run_variance_ + long_run_->persistence * (state.level - long_run_variance_) +
                     long_run_->reaction * (squared - state.variance));
    const double deviation = (k + shape_.beta) * (state.variance - state.level) +
                             reaction * squared - k * state.variance;
    return {.variance = std::max(floor, level + deviation), .level = level};
}

std::vector<garch_variance>
filter(const gjr_garch_model& model, std::span<const double> shocks, double initial_variance) {
    std::vector<garch_variance> out;
    out.reserve(shocks.size() + 1);
    out.push_back({.variance = initial_variance, .level = model.long_run_variance()});
    for (const double shock : shocks)
        out.push_back(model.next(out.back(), shock));
    return out;
}

double
mean_cost(const gjr_garch_model& model, std::span<const double> shocks, double initial_variance) {
    if (shocks.empty())
        return 0.0;
    garch_variance state{.variance = initial_variance, .level = model.long_run_variance()};
    double total = 0.0;
    for (const double shock : shocks) {
        if (!(state.variance > 0.0))
            return std::numeric_limits<double>::infinity();
        total += std::log(state.variance) + shock * shock / state.variance;
        state = model.next(state, shock);
    }
    return total / (2.0 * static_cast<double>(shocks.size()));
}

mixture_moments moments_of(const mixture& m) {
    double mean = 0.0;
    for (std::size_t k = 0; k < m.means.size(); ++k)
        mean += m.weights[k] * m.means[k];
    double variance = 0.0;
    for (std::size_t k = 0; k < m.means.size(); ++k) {
        const double d = m.means[k] - mean;
        variance += m.weights[k] * (m.stdevs[k] * m.stdevs[k] + d * d);
    }
    return {.mean = mean, .variance = variance};
}

return_shape shape_of(const mixture& m) {
    const auto [mean, variance] = moments_of(m);
    if (!(variance > 0.0))
        return {.skewness = 0.0, .excess_kurtosis = 0.0};
    double third = 0.0;
    double fourth = 0.0;
    for (std::size_t k = 0; k < m.means.size(); ++k) {
        const double d = m.means[k] - mean;
        const double s2 = m.stdevs[k] * m.stdevs[k];
        third += m.weights[k] * (d * d * d + 3.0 * d * s2);
        fourth += m.weights[k] * (d * d * d * d + 6.0 * d * d * s2 + 3.0 * s2 * s2);
    }
    return {.skewness = third / std::pow(variance, 1.5),
            .excess_kurtosis = fourth / (variance * variance) - 3.0};
}

double unconditional_excess_kurtosis(const gjr_garch_model& model, double shock_kurtosis) noexcept {
    const auto& [alpha, gamma, beta] = model.shape();
    const double p = model.p_minus();
    const double persistence = model.persistence();
    const double m = beta * beta + 2.0 * beta * (alpha + p * gamma) +
                     shock_kurtosis * (alpha * alpha + p * (2.0 * alpha * gamma + gamma * gamma));
    if (!(m < 1.0))
        return std::numeric_limits<double>::infinity();
    return shock_kurtosis * (1.0 - persistence * persistence) / (1.0 - m) - 3.0;
}

gjr_garch_variance_motion variance_motion(const gjr_garch_model& model,
                                          const return_shape& shock_shape) noexcept {
    const auto& [alpha, gamma, beta] = model.shape();
    const double skew = shock_shape.skewness;
    const double root = std::sqrt(2.0 / std::numbers::pi);
    const double fourth = 3.0 + shock_shape.excess_kurtosis;
    const double negative_third = skew / 2.0 - root;
    const double negative_fourth = 1.5 - 2.0 * skew * root + shock_shape.excess_kurtosis / 2.0;
    const double mean = alpha + gamma * model.p_minus();
    const double variance = alpha * alpha * fourth +
                            (2.0 * alpha * gamma + gamma * gamma) * negative_fourth - mean * mean;
    // Only a shape with no reaction, alpha and gamma zero, leaves u without variance: a
    // variance that does not move, whose motion is none.
    if (!(variance > 0.0))
        return {};
    const double volatility = std::sqrt(variance);
    const double covariance = alpha * skew + gamma * negative_third;
    return {.volatility_of_variance = volatility,
            .correlation = std::clamp(covariance / volatility, -1.0, 1.0)};
}

component_garch_motion component_motion(const gjr_garch_model& model,
                                        const return_shape& shock_shape) noexcept {
    component_garch_motion out{.short_run = variance_motion(model, shock_shape)};
    if (!model.long_run() || !(model.long_run()->reaction > 0.0))
        return out;
    const auto& [alpha, gamma, beta] = model.shape();
    const double skew = shock_shape.skewness;
    const double square_spread = std::sqrt(2.0 + shock_shape.excess_kurtosis);
    out.long_run = {.volatility_of_variance = model.long_run()->reaction * square_spread,
                    .correlation = std::clamp(skew / square_spread, -1.0, 1.0)};
    if (!(out.short_run.volatility_of_variance > 0.0))
        return out;
    const double root = std::sqrt(2.0 / std::numbers::pi);
    const double fourth = 3.0 + shock_shape.excess_kurtosis;
    const double negative_fourth = 1.5 - 2.0 * skew * root + shock_shape.excess_kurtosis / 2.0;
    const double k = alpha + gamma * model.p_minus();
    const double covariance = alpha * fourth + gamma * negative_fourth - k;
    out.correlation =
        std::clamp(covariance / (out.short_run.volatility_of_variance * square_spread), -1.0, 1.0);
    return out;
}

double negative_second_moment(const mixture& m) {
    const auto [mean, variance] = moments_of(m);
    if (!(variance > 0.0))
        return 0.5;
    const double scale = std::sqrt(variance);
    double total = 0.0;
    double weight = 0.0;
    for (std::size_t k = 0; k < m.means.size(); ++k) {
        const double mu = (m.means[k] - mean) / scale;
        const double s = m.stdevs[k] / scale;
        weight += m.weights[k];
        if (s > 0.0)
            total += m.weights[k] *
                     ((mu * mu + s * s) * normal_cdf(-mu / s) - mu * s * normal_pdf(mu / s));
        else if (mu < 0.0)
            total += m.weights[k] * mu * mu;
    }
    return weight > 0.0 ? total / weight : 0.5;
}

double daily_negative_second_moment(const mixture& m, double ticks_per_day) {
    if (!(ticks_per_day > 1.0))
        return negative_second_moment(m);
    const auto [mean, variance] = moments_of(m);
    if (!(variance > 0.0))
        return 0.5;
    double third = 0.0;
    for (std::size_t k = 0; k < m.means.size(); ++k) {
        const double d = m.means[k] - mean;
        third += m.weights[k] * (d * d * d + 3.0 * d * m.stdevs[k] * m.stdevs[k]);
    }
    const double daily_skew = third / (variance * std::sqrt(variance)) / std::sqrt(ticks_per_day);
    const double p = 0.5 - daily_skew / (3.0 * std::sqrt(2.0 * std::numbers::pi));
    return std::clamp(p, 0.0, 1.0);
}

std::vector<gjr_garch_shape> default_fit_starts() {
    return {{.alpha = 0.05, .gamma = 0.0, .beta = 0.90},
            {.alpha = 0.10, .gamma = 0.0, .beta = 0.80},
            {.alpha = 0.03, .gamma = 0.0, .beta = 0.95},
            {.alpha = 0.04, .gamma = 0.06, .beta = 0.88},
            {.alpha = 0.08, .gamma = -0.06, .beta = 0.88}};
}

std::expected<gjr_garch_fit, std::string> fit_gjr_garch(std::span<const double> returns,
                                                        double p_minus,
                                                        std::span<const gjr_garch_shape> starts) {
    if (returns.size() < 3)
        return std::unexpected("a GJR-GARCH fit needs at least three returns");
    if (starts.empty())
        return std::unexpected("a GJR-GARCH fit needs at least one start");

    double mean = 0.0;
    for (const double r : returns)
        mean += r;
    mean /= static_cast<double>(returns.size());
    std::vector<double> shocks;
    shocks.reserve(returns.size());
    double variance = 0.0;
    for (const double r : returns) {
        shocks.push_back(r - mean);
        variance += (r - mean) * (r - mean);
    }
    variance /= static_cast<double>(returns.size());
    // Demeaning a constant series leaves rounding residue, not variance: a spread a
    // trillionth of the mean's size is no movement to fit.
    if (!std::isfinite(variance) || !(variance > 1e-24 + 1e-24 * mean * mean))
        return std::unexpected("the returns have no variance to fit");

    const auto cost_of = [&](const std::array<double, 3>& x) {
        const gjr_garch_shape shape{.alpha = x[0], .gamma = x[1], .beta = x[2]};
        if (!gjr_garch_model::admissible(shape, p_minus))
            return inadmissible_shape_cost;
        const auto model = gjr_garch_model::make(shape, variance, p_minus);
        if (!model)
            return inadmissible_shape_cost;
        const double c = mean_cost(*model, shocks, variance);
        return std::isfinite(c) ? c : inadmissible_shape_cost;
    };

    std::optional<gjr_garch_fit> best;
    int converged = 0;
    std::vector<double> reached;
    reached.reserve(starts.size());
    for (const auto& start : starts) {
        const auto result =
            nelder_mead<3>(cost_of, {start.alpha, start.gamma, start.beta}, {0.02, 0.02, 0.02});
        if (result.converged)
            ++converged;
        if (result.value >= inadmissible_shape_cost)
            continue;
        const auto model = gjr_garch_model::make(
            {.alpha = result.x[0], .gamma = result.x[1], .beta = result.x[2]}, variance, p_minus);
        if (!model)
            continue;
        reached.push_back(result.value);
        if (!best || result.value < best->cost)
            best = gjr_garch_fit{.model = *model, .cost = result.value, .starts_converged = 0};
    }
    if (!best)
        return std::unexpected("no start of the GJR-GARCH fit reached an admissible point");
    best->starts_converged = converged;
    best->starts_tried = static_cast<int>(starts.size());
    best->starts_agreed = std::ranges::all_of(
        reached, [&](double c) { return c - best->cost <= fit_starts_agreement; });
    return *best;
}

std::expected<gjr_garch_fit, std::string> fit_gjr_garch(std::span<const double> returns,
                                                        double p_minus) {
    const auto starts = default_fit_starts();
    return fit_gjr_garch(returns, p_minus, starts);
}

std::vector<component_fit_start> default_component_fit_starts() {
    return {{.shape = {.alpha = 0.03, .gamma = 0.03, .beta = 0.80},
             .long_run = {.persistence = 0.99, .reaction = 0.02}},
            {.shape = {.alpha = 0.04, .gamma = 0.0, .beta = 0.85},
             .long_run = {.persistence = 0.995, .reaction = 0.01}},
            {.shape = {.alpha = 0.02, .gamma = 0.06, .beta = 0.75},
             .long_run = {.persistence = 0.98, .reaction = 0.03}},
            {.shape = {.alpha = 0.05, .gamma = 0.02, .beta = 0.70},
             .long_run = {.persistence = 0.997, .reaction = 0.015}}};
}

std::expected<gjr_garch_fit, std::string> fit_component_garch(
    std::span<const double> returns, double p_minus, std::span<const component_fit_start> starts) {
    if (returns.size() < 3)
        return std::unexpected("a component GARCH fit needs at least three returns");
    if (starts.empty())
        return std::unexpected("a component GARCH fit needs at least one start");

    double mean = 0.0;
    for (const double r : returns)
        mean += r;
    mean /= static_cast<double>(returns.size());
    std::vector<double> shocks;
    shocks.reserve(returns.size());
    double variance = 0.0;
    for (const double r : returns) {
        shocks.push_back(r - mean);
        variance += (r - mean) * (r - mean);
    }
    variance /= static_cast<double>(returns.size());
    if (!std::isfinite(variance) || !(variance > 1e-24 + 1e-24 * mean * mean))
        return std::unexpected("the returns have no variance to fit");

    const auto model_at = [&](const std::array<double, 5>& x) -> std::optional<gjr_garch_model> {
        const gjr_garch_shape shape{.alpha = x[0], .gamma = x[1], .beta = x[2]};
        const long_run_component long_run{.persistence = x[3], .reaction = x[4]};
        if (!gjr_garch_model::admissible(shape, p_minus, long_run))
            return std::nullopt;
        const auto model = gjr_garch_model::make(shape, variance, p_minus, long_run);
        return model ? std::optional(*model) : std::nullopt;
    };
    const auto cost_of = [&](const std::array<double, 5>& x) {
        const auto model = model_at(x);
        if (!model)
            return inadmissible_shape_cost;
        const double c = mean_cost(*model, shocks, variance);
        return std::isfinite(c) ? c : inadmissible_shape_cost;
    };

    // The component model holds the GJR-GARCH as its case of no reaction, so a search started
    // there cannot end below the GJR-GARCH's likelihood: the one-component optimum, with a level
    // that barely reacts, is a start of its own.
    std::vector<component_fit_start> all(starts.begin(), starts.end());
    if (const auto one = fit_gjr_garch(returns, p_minus); one) {
        const double persistence = one->model.persistence();
        all.push_back({.shape = one->model.shape(),
                       .long_run = {.persistence = 0.5 * (persistence + 1.0), .reaction = 1e-3}});
    }

    std::optional<gjr_garch_fit> best;
    int converged = 0;
    std::vector<double> reached;
    reached.reserve(all.size());
    const std::array<double, 5> steps{0.02, 0.02, 0.02, 0.002, 0.005};
    for (const auto& start : all) {
        auto result = nelder_mead<5>(cost_of,
                                     {start.shape.alpha,
                                      start.shape.gamma,
                                      start.shape.beta,
                                      start.long_run.persistence,
                                      start.long_run.reaction},
                                     steps);
        // A simplex in five dimensions can collapse before the optimum, so the search restarts
        // once, with a fresh simplex, from where it stopped.
        if (result.value < inadmissible_shape_cost) {
            const auto again = nelder_mead<5>(cost_of, result.x, steps);
            if (again.value <= result.value)
                result = again;
        }
        if (result.converged)
            ++converged;
        if (result.value >= inadmissible_shape_cost)
            continue;
        const auto model = model_at(result.x);
        if (!model)
            continue;
        reached.push_back(result.value);
        if (!best || result.value < best->cost)
            best = gjr_garch_fit{.model = *model, .cost = result.value, .starts_converged = 0};
    }
    if (!best)
        return std::unexpected("no start of the component GARCH fit reached an admissible point");
    best->starts_converged = converged;
    best->starts_tried = static_cast<int>(all.size());
    best->starts_agreed = std::ranges::all_of(
        reached, [&](double c) { return c - best->cost <= fit_starts_agreement; });
    return *best;
}

std::expected<gjr_garch_fit, std::string> fit_component_garch(std::span<const double> returns,
                                                              double p_minus) {
    const auto starts = default_component_fit_starts();
    return fit_component_garch(returns, p_minus, starts);
}

}
