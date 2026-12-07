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
#include "ores.analytics.quant/math/levenberg_marquardt.hpp"
#include <Eigen/Dense>
#include <algorithm>
#include <array>
#include <catch2/catch_approx.hpp>
#include <catch2/catch_test_macros.hpp>
#include <cmath>
#include <functional>
#include <limits>
#include <unsupported/Eigen/NonLinearOptimization>

using ores::analytics::quant::math::levenberg_marquardt;
using ores::analytics::quant::math::levenberg_marquardt_options;

namespace {

const auto anywhere = [](Eigen::VectorXd&) {
};

Eigen::VectorXd point(std::initializer_list<double> values) {
    Eigen::VectorXd x(static_cast<Eigen::Index>(values.size()));
    std::ranges::copy(values, x.data());
    return x;
}

/// A least-squares problem in the form both searches read.
struct problem final {
    std::function<void(const Eigen::VectorXd&, Eigen::VectorXd&)> residuals;
    std::function<void(const Eigen::VectorXd&, Eigen::MatrixXd&)> jacobian;
    Eigen::VectorXd start;
    Eigen::Index residual_count;
};

/// The problem as Eigen's port of MINPACK reads it.
struct minpack_problem final {
    const problem* p;
    int operator()(const Eigen::VectorXd& x, Eigen::VectorXd& r) const {
        p->residuals(x, r);
        return 0;
    }
    int df(const Eigen::VectorXd& x, Eigen::MatrixXd& j) const {
        p->jacobian(x, j);
        return 0;
    }
    [[nodiscard]] int inputs() const {
        return static_cast<int>(p->start.size());
    }
    [[nodiscard]] int values() const {
        return static_cast<int>(p->residual_count);
    }
};

/// Rosenbrock's function as two residuals.
problem rosenbrock() {
    return {.residuals =
                [](const Eigen::VectorXd& x, Eigen::VectorXd& r) {
                    r[0] = 10.0 * (x[1] - x[0] * x[0]);
                    r[1] = 1.0 - x[0];
                },
            .jacobian =
                [](const Eigen::VectorXd& x, Eigen::MatrixXd& j) {
                    j(0, 0) = -20.0 * x[0];
                    j(0, 1) = 10.0;
                    j(1, 0) = -1.0;
                    j(1, 1) = 0.0;
                },
            .start = point({-1.2, 1.0}),
            .residual_count = 2};
}

/// The curve a exp(b t) against six observations it cannot pass through, so the minimum leaves
/// residuals that are not zero.
problem decay() {
    static constexpr std::array<double, 6> observed{2.05, 1.18, 0.78, 0.42, 0.29, 0.15};
    return {.residuals =
                [](const Eigen::VectorXd& x, Eigen::VectorXd& r) {
                    for (Eigen::Index t = 0; t < 6; ++t)
                        r[t] = x[0] * std::exp(x[1] * static_cast<double>(t)) -
                               observed[static_cast<std::size_t>(t)];
                },
            .jacobian =
                [](const Eigen::VectorXd& x, Eigen::MatrixXd& j) {
                    for (Eigen::Index t = 0; t < 6; ++t) {
                        const double curve = std::exp(x[1] * static_cast<double>(t));
                        j(t, 0) = curve;
                        j(t, 1) = x[0] * static_cast<double>(t) * curve;
                    }
                },
            .start = point({1.0, -0.1}),
            .residual_count = 6};
}

void check_agrees_with_minpack(const problem& p) {
    const auto ours = levenberg_marquardt(
        p.residuals,
        [&](const Eigen::VectorXd& x, const Eigen::VectorXd&, Eigen::MatrixXd& j) {
            p.jacobian(x, j);
        },
        anywhere,
        p.start,
        p.residual_count);
    REQUIRE(ours.converged);

    minpack_problem reference{&p};
    Eigen::LevenbergMarquardt<minpack_problem> search(reference);
    Eigen::VectorXd theirs = p.start;
    search.minimize(theirs);
    Eigen::VectorXd left(p.residual_count);
    p.residuals(theirs, left);

    for (Eigen::Index i = 0; i < theirs.size(); ++i)
        CHECK(ours.x[i] == Catch::Approx(theirs[i]).margin(1e-6));
    CHECK(ours.value == Catch::Approx(left.squaredNorm()).margin(1e-10));
}

}

TEST_CASE("the search solves a linear least-squares problem", "[levenberg_marquardt]") {
    // The line through (0, 1), (1, 3) and (2, 5) is y = 1 + 2 t, which every point lies on.
    const auto residuals = [](const Eigen::VectorXd& x, Eigen::VectorXd& r) {
        for (Eigen::Index t = 0; t < 3; ++t)
            r[t] = x[0] + x[1] * static_cast<double>(t) - (1.0 + 2.0 * static_cast<double>(t));
    };
    const auto jacobian = [](const Eigen::VectorXd&, const Eigen::VectorXd&, Eigen::MatrixXd& j) {
        for (Eigen::Index t = 0; t < 3; ++t) {
            j(t, 0) = 1.0;
            j(t, 1) = static_cast<double>(t);
        }
    };
    const auto found = levenberg_marquardt(residuals, jacobian, anywhere, point({0.0, 0.0}), 3);
    CHECK(found.converged);
    CHECK(found.value == Catch::Approx(0.0).margin(1e-12));
    CHECK(found.x[0] == Catch::Approx(1.0).margin(1e-6));
    CHECK(found.x[1] == Catch::Approx(2.0).margin(1e-6));
}

TEST_CASE("the search follows Rosenbrock's valley to its minimum", "[levenberg_marquardt]") {
    const auto residuals = [](const Eigen::VectorXd& x, Eigen::VectorXd& r) {
        r[0] = 10.0 * (x[1] - x[0] * x[0]);
        r[1] = 1.0 - x[0];
    };
    const auto jacobian = [](const Eigen::VectorXd& x, const Eigen::VectorXd&, Eigen::MatrixXd& j) {
        j(0, 0) = -20.0 * x[0];
        j(0, 1) = 10.0;
        j(1, 0) = -1.0;
        j(1, 1) = 0.0;
    };
    const auto found = levenberg_marquardt(residuals, jacobian, anywhere, point({-1.2, 1.0}), 2);
    CHECK(found.converged);
    CHECK(found.x[0] == Catch::Approx(1.0).margin(1e-5));
    CHECK(found.x[1] == Catch::Approx(1.0).margin(1e-5));
}

TEST_CASE("the search stays in the region its projection admits", "[levenberg_marquardt]") {
    // The unconstrained minimum is at -1, outside the admissible half-line x >= 0.
    const auto residuals = [](const Eigen::VectorXd& x, Eigen::VectorXd& r) {
        r[0] = x[0] + 1.0;
    };
    const auto jacobian = [](const Eigen::VectorXd&, const Eigen::VectorXd&, Eigen::MatrixXd& j) {
        j(0, 0) = 1.0;
    };
    const auto at_least_zero = [](Eigen::VectorXd& x) {
        x[0] = std::max(x[0], 0.0);
    };
    const auto found = levenberg_marquardt(residuals, jacobian, at_least_zero, point({2.0}), 1);
    CHECK(found.converged);
    CHECK(found.x[0] == Catch::Approx(0.0).margin(1e-12));
    CHECK(found.value == Catch::Approx(1.0).epsilon(1e-12));
}

TEST_CASE("a parameter no residual feels is left where it started", "[levenberg_marquardt]") {
    const auto residuals = [](const Eigen::VectorXd& x, Eigen::VectorXd& r) {
        r[0] = x[0] - 3.0;
    };
    const auto jacobian = [](const Eigen::VectorXd&, const Eigen::VectorXd&, Eigen::MatrixXd& j) {
        j(0, 0) = 1.0;
        j(0, 1) = 0.0;
    };
    const auto found = levenberg_marquardt(residuals, jacobian, anywhere, point({0.0, 7.0}), 1);
    CHECK(found.converged);
    CHECK(found.x[0] == Catch::Approx(3.0).margin(1e-6));
    CHECK(found.x[1] == 7.0);
}

TEST_CASE("a search that runs out of iterations does not count as converged",
          "[levenberg_marquardt]") {
    const auto residuals = [](const Eigen::VectorXd& x, Eigen::VectorXd& r) {
        r[0] = 10.0 * (x[1] - x[0] * x[0]);
        r[1] = 1.0 - x[0];
    };
    const auto jacobian = [](const Eigen::VectorXd& x, const Eigen::VectorXd&, Eigen::MatrixXd& j) {
        j(0, 0) = -20.0 * x[0];
        j(0, 1) = 10.0;
        j(1, 0) = -1.0;
        j(1, 1) = 0.0;
    };
    const levenberg_marquardt_options one_step{.max_iterations = 1};
    const auto found =
        levenberg_marquardt(residuals, jacobian, anywhere, point({-1.2, 1.0}), 2, one_step);
    CHECK_FALSE(found.converged);
    CHECK(found.iterations == 1);
}

TEST_CASE("the search stops at a step smaller than its absolute tolerance",
          "[levenberg_marquardt]") {
    const auto p = rosenbrock();
    Eigen::VectorXd at_start(2);
    p.residuals(p.start, at_start);
    // Every step of this search lowers the sum of squares by less than the tolerance, so the
    // first one it takes is its last.
    const levenberg_marquardt_options coarse{.tolerance = 0.0, .absolute_tolerance = 1e6};
    const auto found = levenberg_marquardt(
        p.residuals,
        [&](const Eigen::VectorXd& x, const Eigen::VectorXd&, Eigen::MatrixXd& j) {
            p.jacobian(x, j);
        },
        anywhere,
        p.start,
        2,
        coarse);
    CHECK(found.converged);
    CHECK(found.iterations == 1);
    CHECK(found.value < at_start.squaredNorm());
}

TEST_CASE("a trial point with no finite residual is discarded and the damping raised",
          "[levenberg_marquardt]") {
    // The residual 1 / x - 1 has its root at 1 and no value at or below zero. From 3 the
    // undamped step lands at -3, and so does every step until the damping has been raised
    // several times.
    int refused = 0;
    const auto residuals = [&](const Eigen::VectorXd& x, Eigen::VectorXd& r) {
        if (x[0] <= 0.0) {
            ++refused;
            r[0] = std::numeric_limits<double>::quiet_NaN();
            return;
        }
        r[0] = 1.0 / x[0] - 1.0;
    };
    const auto jacobian = [](const Eigen::VectorXd& x, const Eigen::VectorXd&, Eigen::MatrixXd& j) {
        j(0, 0) = -1.0 / (x[0] * x[0]);
    };
    const auto found = levenberg_marquardt(residuals, jacobian, anywhere, point({3.0}), 1);
    CHECK(found.converged);
    CHECK(refused >= 3);
    CHECK(found.x[0] == Catch::Approx(1.0).margin(1e-6));
}

TEST_CASE("the search agrees with Eigen's port of MINPACK where the residuals vanish",
          "[levenberg_marquardt]") {
    check_agrees_with_minpack(rosenbrock());
}

TEST_CASE("the search agrees with Eigen's port of MINPACK where the residuals do not vanish",
          "[levenberg_marquardt]") {
    check_agrees_with_minpack(decay());
}
