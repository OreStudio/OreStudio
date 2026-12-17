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
#ifndef ORES_ANALYTICS_QUANT_MATH_LEVENBERG_MARQUARDT_HPP
#define ORES_ANALYTICS_QUANT_MATH_LEVENBERG_MARQUARDT_HPP

#include <Eigen/Dense>
#include <algorithm>
#include <cmath>

namespace ores::analytics::quant::math {

/// Where a least-squares search stopped, what it found there, and why.
struct levenberg_marquardt_result final {
    Eigen::VectorXd x;
    /// The sum of the squared residuals at x.
    double value;
    int iterations;
    /// Whether the search stopped at a point no step improves, rather than running out of
    /// iterations. That is not a claim that the point is a minimum: a search whose every trial
    /// point has no finite residual also stops this way, where it started, and its value says so.
    bool converged;
};

/// The stopping rule of a least-squares search.
struct levenberg_marquardt_options final {
    /// The search stops when a step lowers the sum of squares by less than this, relative to it.
    double tolerance = 1e-12;
    /// The search also stops when a step lowers the sum of squares by less than this, whatever
    /// its size: a caller whose residuals carry a unit names the square of a residual it does not
    /// care about.
    double absolute_tolerance = 0.0;
    int max_iterations = 200;
    double initial_damping = 1e-3;
};

/**
 * @brief Minimise a sum of squared residuals by the Levenberg-Marquardt method.
 *
 * Each iteration solves the damped normal equations (J'J + lambda diag(J'J)) step = -J'r, with
 * Marquardt's scaling by the diagonal, so a parameter the residuals hardly feel is moved as
 * carefully as one they feel strongly (Marquardt, 1963, Journal of the Society for Industrial
 * and Applied Mathematics 11(2)). A step that lowers the sum of squares is taken and the damping
 * is relaxed; one that does not is discarded and the damping is raised, which turns the step
 * toward the gradient and shortens it. The caller supplies the Jacobian, because a caller that
 * knows which residuals a parameter reaches fills it with far fewer evaluations than a dense
 * difference would.
 *
 * @param residuals Called as residuals(x, r): writes the residuals at x into r.
 * @param jacobian Called as jacobian(x, r, J): writes dr/dx at x into J, given the residuals r
 * at x.
 * @param project Called as project(x): moves x into the admissible region, in place.
 * @param start The first point, which project is applied to.
 * @param residual_count The number of residuals.
 */
template <class Residuals, class Jacobian, class Project>
levenberg_marquardt_result levenberg_marquardt(Residuals&& residuals,
                                               Jacobian&& jacobian,
                                               Project&& project,
                                               Eigen::VectorXd start,
                                               Eigen::Index residual_count,
                                               const levenberg_marquardt_options& options = {}) {
    constexpr double relax = 1.0 / 3.0;
    constexpr double tighten = 4.0;
    constexpr double least_damping = 1e-12;
    constexpr double most_damping = 1e12;
    constexpr double least_scale = 1e-30;

    const Eigen::Index n = start.size();
    Eigen::VectorXd x = std::move(start);
    project(x);
    Eigen::VectorXd r(residual_count);
    Eigen::VectorXd trial_r(residual_count);
    Eigen::VectorXd trial_x(n);
    Eigen::MatrixXd j(residual_count, n);
    Eigen::MatrixXd normal(n, n);
    Eigen::MatrixXd damped(n, n);
    Eigen::VectorXd gradient(n);

    residuals(x, r);
    double value = r.squaredNorm();
    double damping = options.initial_damping;
    for (int iteration = 0; iteration < options.max_iterations; ++iteration) {
        jacobian(x, r, j);
        normal.noalias() = j.transpose() * j;
        gradient.noalias() = j.transpose() * r;
        bool stepped = false;
        while (damping <= most_damping) {
            damped = normal;
            for (Eigen::Index i = 0; i < n; ++i)
                damped(i, i) += damping * std::max(normal(i, i), least_scale);
            trial_x = x - damped.ldlt().solve(gradient);
            project(trial_x);
            residuals(trial_x, trial_r);
            const double trial_value = trial_r.squaredNorm();
            if (std::isfinite(trial_value) && trial_value < value) {
                const double gain = value - trial_value;
                x.swap(trial_x);
                r.swap(trial_r);
                value = trial_value;
                damping = std::max(damping * relax, least_damping);
                if (gain <= options.tolerance * value + options.absolute_tolerance)
                    return {std::move(x), value, iteration + 1, true};
                stepped = true;
                break;
            }
            damping *= tighten;
        }
        if (!stepped)
            return {std::move(x), value, iteration + 1, true};
    }
    return {std::move(x), value, options.max_iterations, false};
}

}

#endif
