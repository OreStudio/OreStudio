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
#include "ores.analytics.quant/math/gjr_garch.hpp"
#include "ores.platform/environment/environment.hpp"
#include "ores.synthetic.api/feeds/fixing_calibration.hpp"
#include "ores.synthetic.api/feeds/variance_calibration.hpp"
#include <algorithm>
#include <catch2/catch_approx.hpp>
#include <catch2/catch_test_macros.hpp>
#include <chrono>
#include <cmath>
#include <filesystem>
#include <format>
#include <fstream>
#include <iostream>
#include <numbers>
#include <random>
#include <string>
#include <vector>

namespace {

const std::string variance_calibration_tags("[feeds][variance_calibration]");

using Catch::Approx;
using namespace ores::synthetic::feed;

std::chrono::year_month_day variance_day(int offset) {
    using namespace std::chrono;
    return year_month_day{sys_days{2020y / January / 1} + days{offset}};
}

std::vector<std::chrono::year_month_day> variance_days(std::size_t n) {
    std::vector<std::chrono::year_month_day> out;
    for (std::size_t i = 0; i < n; ++i)
        out.push_back(variance_day(static_cast<int>(i)));
    return out;
}

/// Fixings whose daily log returns follow Engle and Lee's component GARCH with normal shocks:
/// a short run of alpha 0.04, gamma 0.08 and beta 0.8 around a level of persistence 0.995 and
/// reaction 0.03.
std::vector<std::string> component_fixings(std::size_t n, unsigned seed) {
    std::mt19937 rng(seed);
    std::normal_distribution<double> z(0.0, 1.0);
    constexpr double long_run = 4e-5;
    double variance = long_run;
    double level = long_run;
    double price = 1.1;
    std::vector<std::string> out{std::format("{:.10f}", price)};
    for (std::size_t i = 1; i < n; ++i) {
        const double shock = std::sqrt(variance) * z(rng);
        price *= std::exp(shock);
        out.push_back(std::format("{:.10f}", price));
        const double squared = shock * shock;
        const double next_level =
            long_run + 0.995 * (level - long_run) + 0.03 * (squared - variance);
        variance = next_level + 0.8 * (variance - level) +
                   (0.04 + (shock < 0.0 ? 0.08 : 0.0)) * squared - 0.08 * level;
        level = next_level;
    }
    return out;
}

/// Fixings of a pair whose daily log returns follow a GJR-GARCH(1,1) with normal shocks.
std::vector<std::string> gjr_garch_fixings(
    double alpha, double gamma, double beta, double long_run, std::size_t n, unsigned seed) {
    std::mt19937 rng(seed);
    std::normal_distribution<double> z(0.0, 1.0);
    const double omega = long_run * (1.0 - alpha - gamma / 2.0 - beta);
    double variance = long_run;
    double level = 1.1;
    std::vector<std::string> out{std::format("{:.10f}", level)};
    for (std::size_t i = 1; i < n; ++i) {
        const double shock = std::sqrt(variance) * z(rng);
        level *= std::exp(shock);
        out.push_back(std::format("{:.10f}", level));
        variance = omega + (alpha + (shock < 0.0 ? gamma : 0.0)) * shock * shock + beta * variance;
    }
    return out;
}

}

TEST_CASE("every date of the window is a point and a bad value is kept with its reason",
          variance_calibration_tags) {
    const std::vector<std::string> texts{"abc", "1.10", "-1", "1.21", "n/a", "1.331"};
    const auto points = capture_variance_points(variance_days(texts.size()), texts, false);
    REQUIRE(points.size() == texts.size());
    CHECK_FALSE(points[0].used);
    CHECK(points[0].exclusion_reason == "the value is not a number");
    CHECK_FALSE(points[0].value);
    CHECK_FALSE(points[1].used);
    CHECK(points[1].exclusion_reason == "the first readable point has no return");
    CHECK(points[2].exclusion_reason == "the value is not positive");
    CHECK(points[3].used);
    CHECK(points[3].exclusion_reason.empty());
    // The return skips the value that could not be used, so it runs from 1.10 to 1.21.
    CHECK(*points[3].log_return == Approx(std::log(1.1)).epsilon(1e-12));
    CHECK_FALSE(points[4].used);
    CHECK(points[5].used);
    CHECK(*points[5].log_return == Approx(std::log(1.1)).epsilon(1e-12));
    CHECK(points[5].date == variance_day(5));
}

TEST_CASE("an inverted item's returns are the pair's in market convention",
          variance_calibration_tags) {
    const std::vector<std::string> texts{"1.0", "1.1"};
    const auto direct = capture_variance_points(variance_days(2), texts, false);
    const auto inverted = capture_variance_points(variance_days(2), texts, true);
    CHECK(*direct[1].log_return == Approx(std::log(1.1)).epsilon(1e-12));
    CHECK(*inverted[1].log_return == Approx(-std::log(1.1)).epsilon(1e-12));
    CHECK(inverted[1].text == "1.1");
    CHECK(*inverted[1].value == Approx(1.1));
}

TEST_CASE("an input too short to fit is rejected with its reason and no shape",
          variance_calibration_tags) {
    const auto texts = gjr_garch_fixings(0.05, 0.04, 0.9, 4e-5, 100, 3);
    const auto points = capture_variance_points(variance_days(texts.size()), texts, false);
    const auto fit = fit_variance(points, 0.5);
    CHECK_FALSE(fit.fitted);
    CHECK(fit.returns_used == 99);
    CHECK(fit.reason == "the input holds 99 daily returns and a fit needs " +
                            std::to_string(minimum_garch_returns));
    CHECK_FALSE(fit.alpha);
    CHECK_FALSE(fit.persistence);
    CHECK_FALSE(fit.log_likelihood);
}

TEST_CASE("a fit recovers the shape that drew the fixings and states its evidence",
          variance_calibration_tags) {
    const auto texts = gjr_garch_fixings(0.05, 0.08, 0.86, 4e-5, 8'000, 17);
    const auto points = capture_variance_points(variance_days(texts.size()), texts, false);
    const double p_minus = 0.5;
    const auto fit = fit_variance(points, p_minus);
    REQUIRE(fit.fitted);
    CHECK(fit.reason.empty());
    CHECK(fit.returns_used == 7'999);
    CHECK(std::abs(*fit.alpha - 0.05) < 0.03);
    CHECK(std::abs(*fit.gamma - 0.08) < 0.04);
    CHECK(std::abs(*fit.beta - 0.86) < 0.04);
    // The persistence a calibration stores is the one its parameters make under p_minus.
    CHECK(*fit.persistence == Approx(*fit.alpha + *fit.gamma * p_minus + *fit.beta).epsilon(1e-12));
    CHECK(*fit.persistence < 1.0);
    CHECK(*fit.long_run_variance > 0.0);
    CHECK(*fit.starting_variance_ratio > 0.0);
    CHECK(std::isfinite(*fit.log_likelihood));
    CHECK(fit.starts > 0);
    CHECK(fit.starts_agreed);
    // A GJR-GARCH series gives the second component nothing to explain, so the fit keeps one.
    CHECK_FALSE(fit.long_run.has_value());
    CHECK(fit.components_reason.starts_with("one component: the likelihood ratio is "));
}

TEST_CASE("a fit keeps the long-run level of a series drawn with one", variance_calibration_tags) {
    const auto texts = component_fixings(8'000, 23);
    const auto points = capture_variance_points(variance_days(texts.size()), texts, false);
    const double p_minus = 0.5;
    const auto fit = fit_variance(points, p_minus);
    REQUIRE(fit.fitted);
    REQUIRE(fit.long_run.has_value());
    CHECK(std::abs(fit.long_run->persistence - 0.995) < 0.008);
    CHECK(std::abs(fit.long_run->reaction - 0.03) < 0.015);
    CHECK(fit.long_run->persistence > *fit.persistence);
    CHECK(fit.long_run->starting_level_ratio > 0.0);
    CHECK(fit.components_reason.starts_with("two components: the likelihood ratio is "));
}

TEST_CASE("the same input always gives the same fit", variance_calibration_tags) {
    const auto texts = gjr_garch_fixings(0.04, 0.05, 0.9, 4e-5, 1'500, 29);
    const auto points = capture_variance_points(variance_days(texts.size()), texts, false);
    const auto first = fit_variance(points, 0.5);
    const auto second = fit_variance(points, 0.5);
    REQUIRE(first.fitted);
    CHECK(*first.alpha == *second.alpha);
    CHECK(*first.gamma == *second.gamma);
    CHECK(*first.beta == *second.beta);
    CHECK(*first.log_likelihood == *second.log_likelihood);
}

TEST_CASE("an inverted item fits the asymmetry with the pair's sign", variance_calibration_tags) {
    // The fixings are drawn with falls exciting the variance; read inverted, those falls are
    // the pair's rises, so the pair's own gamma must not keep the item's sign.
    const auto texts = gjr_garch_fixings(0.03, 0.12, 0.84, 4e-5, 8'000, 41);
    const auto direct =
        fit_variance(capture_variance_points(variance_days(texts.size()), texts, false), 0.5);
    const auto inverted =
        fit_variance(capture_variance_points(variance_days(texts.size()), texts, true), 0.5);
    REQUIRE(direct.fitted);
    REQUIRE(inverted.fitted);
    CHECK(*direct.gamma > 0.05);
    CHECK(*inverted.gamma < *direct.gamma);
}

TEST_CASE("the likelihood a fit states is the Gaussian one of its returns at its shape",
          variance_calibration_tags) {
    namespace qm = ores::analytics::quant::math;
    const auto texts = gjr_garch_fixings(0.05, 0.06, 0.88, 4e-5, 1'000, 53);
    const auto points = capture_variance_points(variance_days(texts.size()), texts, false);
    const double p_minus = 0.5;
    const auto fit = fit_variance(points, p_minus);
    REQUIRE(fit.fitted);

    std::vector<double> returns;
    for (const auto& p : points)
        if (p.used)
            returns.push_back(*p.log_return);
    double mean = 0.0;
    for (const double r : returns)
        mean += r;
    mean /= static_cast<double>(returns.size());
    std::vector<double> shocks;
    for (const double r : returns)
        shocks.push_back(r - mean);
    std::optional<qm::long_run_component> component;
    if (fit.long_run)
        component = qm::long_run_component{.persistence = fit.long_run->persistence,
                                           .reaction = fit.long_run->reaction};
    const auto model =
        qm::gjr_garch_model::make({.alpha = *fit.alpha, .gamma = *fit.gamma, .beta = *fit.beta},
                                  *fit.long_run_variance,
                                  p_minus,
                                  component);
    REQUIRE(model.has_value());
    const auto variances = qm::filter(*model, shocks, *fit.long_run_variance);
    double expected = 0.0;
    for (std::size_t t = 0; t < shocks.size(); ++t)
        expected -= 0.5 * (std::log(2.0 * std::numbers::pi) + std::log(variances[t].variance) +
                           shocks[t] * shocks[t] / variances[t].variance);
    CHECK(*fit.log_likelihood == Approx(expected).epsilon(1e-9));
    // The first day's variance is the filter's forecast after the last return.
    CHECK(*fit.starting_variance_ratio ==
          Approx(variances.back().variance / *fit.long_run_variance).epsilon(1e-12));
}

namespace {

ores::synthetic::domain::fx_spot_generation_config eurusd_feed() {
    ores::synthetic::domain::fx_spot_generation_config cfg;
    cfg.base_currency_code = "EUR";
    cfg.quote_currency_code = "USD";
    cfg.ticks_per_hour = 3600;
    cfg.variance_model = "gjr_garch";
    return cfg;
}

std::vector<ores::synthetic::domain::gmm_component> one_component() {
    ores::synthetic::domain::gmm_component c;
    c.mean = 0.0;
    c.stdev = 0.0005;
    c.weight = 1.0;
    return {c};
}

ores::synthetic::domain::variance_calibration approved_fit() {
    ores::synthetic::domain::variance_calibration c;
    c.version = 2;
    c.base_currency_code = "EUR";
    c.quote_currency_code = "USD";
    c.method = "gjr_garch_qmle";
    c.alpha = 0.011;
    c.gamma = 0.023;
    c.beta = 0.932;
    c.starting_variance_ratio = 0.92;
    c.returns_used = 279;
    c.state = "approved";
    c.state_reason = "Starts agree.";
    return c;
}

}

TEST_CASE("a feed runs the shape of the approved calibration of its pair, and names it",
          variance_calibration_tags) {
    const auto run = calibrated_variance(eurusd_feed(), approved_fit(), one_component());
    REQUIRE(run.has_value());
    CHECK(run->shape.alpha == 0.011);
    CHECK(run->shape.gamma == 0.023);
    CHECK(run->shape.beta == 0.932);
    CHECK(run->record.calibration_version == 2);
    CHECK(run->record.fitted);
    CHECK(run->record.returns == 279);
    CHECK(run->record.initial_ratio == 0.92);
    // A single normal component is symmetric, so a day's p_minus is one half.
    CHECK(run->record.persistence == Approx(0.011 + 0.932 + 0.023 * 0.5).epsilon(1e-9));
    CHECK(run->record.note == "Fitted from 279 daily returns, approved: Starts agree.");
    CHECK_FALSE(run->long_run.has_value());
    CHECK_FALSE(run->record.long_run_persistence.has_value());
}

TEST_CASE("a feed runs the long-run component of its calibration and records where it starts",
          variance_calibration_tags) {
    auto c = approved_fit();
    c.long_run_persistence = 0.997;
    c.long_run_reaction = 0.02;
    c.starting_level_ratio = 1.3;
    const auto run = calibrated_variance(eurusd_feed(), c, one_component());
    REQUIRE(run.has_value());
    REQUIRE(run->long_run.has_value());
    CHECK(run->long_run->persistence == 0.997);
    CHECK(run->long_run->reaction == 0.02);
    CHECK(run->record.long_run_persistence == 0.997);
    CHECK(run->record.long_run_reaction == 0.02);
    CHECK(run->record.initial_level_ratio == 1.3);
    CHECK(run->record.note ==
          "Fitted from 279 daily returns, with a long-run level of its own, approved: Starts "
          "agree.");

    // A level no slower than the short run is no component, and the feed refuses it.
    c.long_run_persistence = 0.9;
    const auto refused = calibrated_variance(eurusd_feed(), c, one_component());
    REQUIRE_FALSE(refused.has_value());
    CHECK(refused.error().find("is not stationary under the feed's mixture") != std::string::npos);
}

TEST_CASE("a feed refuses to start on no calibration, another pair's, an unapproved or a "
          "shapeless one",
          variance_calibration_tags) {
    const auto feed = eurusd_feed();
    const auto mixture = one_component();
    const auto none = calibrated_variance(feed, std::nullopt, mixture);
    REQUIRE_FALSE(none.has_value());
    CHECK(none.error().find("names no variance calibration") != std::string::npos);

    auto other = approved_fit();
    other.base_currency_code = "GBP";
    const auto wrong_pair = calibrated_variance(feed, other, mixture);
    REQUIRE_FALSE(wrong_pair.has_value());
    CHECK(wrong_pair.error().find("is of GBP/USD, not of EUR/USD") != std::string::npos);

    for (const std::string state : {"proposed", "rejected", "superseded"}) {
        auto undecided = approved_fit();
        undecided.state = state;
        undecided.state_reason = "the reviewer said so";
        const auto refused = calibrated_variance(feed, undecided, mixture);
        REQUIRE_FALSE(refused.has_value());
        CHECK(refused.error().find("is " + state + " (the reviewer said so), not approved") !=
              std::string::npos);
    }

    auto shapeless = approved_fit();
    shapeless.beta = std::nullopt;
    const auto empty = calibrated_variance(feed, shapeless, mixture);
    REQUIRE_FALSE(empty.has_value());
    CHECK(empty.error().find("has no shape") != std::string::npos);
}

TEST_CASE("a fit within every rule passes, and the evidence states each check",
          variance_calibration_tags) {
    const variance_approval_rules rules{.by_policy = true};
    // EUR/USD's fit of 2026-11-03.
    const fit_evidence eurusd{.returns = 280,
                              .starts_agreed = true,
                              .alpha = 0.0114,
                              .gamma = 0.0229,
                              .persistence = 0.9551};

    CHECK(approval_failures(eurusd, rules).empty());
    CHECK(approval_evidence(eurusd, rules) ==
          "280 returns of at least 250, starts agree, persistence 0.9551 within 0.8 to 0.995, "
          "reaction 0.0229 of at least 0.01");
}

TEST_CASE("each rule a fit fails is named", variance_calibration_tags) {
    const variance_approval_rules rules{.by_policy = true};
    const fit_evidence pass{.returns = 280,
                            .starts_agreed = true,
                            .alpha = 0.0114,
                            .gamma = 0.0229,
                            .persistence = 0.9551};

    auto few = pass;
    few.returns = 249;
    CHECK(approval_failures(few, rules) == std::vector<std::string>{"249 returns, fewer than 250"});

    auto disagree = pass;
    disagree.starts_agreed = false;
    CHECK(approval_failures(disagree, rules) == std::vector<std::string>{"its starts disagree"});

    // EUR/GBP, near a unit root, and EUR/CHF, barely persistent, on 2026-11-03.
    auto high = pass;
    high.persistence = 0.9987;
    CHECK(approval_failures(high, rules) ==
          std::vector<std::string>{"persistence 0.9987 outside 0.8 to 0.995"});
    auto low = pass;
    low.persistence = 0.3616;
    CHECK(approval_failures(low, rules) ==
          std::vector<std::string>{"persistence 0.3616 outside 0.8 to 0.995"});

    // USD/CHF on 2026-11-03: alpha and gamma of about 1e-11, a variance that does not react.
    auto flat = pass;
    flat.alpha = 2.74e-12;
    flat.gamma = 2.96e-11;
    CHECK(approval_failures(flat, rules) ==
          std::vector<std::string>{"reaction 1.754e-11 below 0.01"});

    auto many = disagree;
    many.persistence = 1.0;
    CHECK(approval_failures(many, rules).size() == 2);
}

TEST_CASE("a policy that does not require agreeing starts passes a fit whose starts disagree",
          variance_calibration_tags) {
    const variance_approval_rules rules{.by_policy = true, .require_starts_agree = false};
    const fit_evidence disagree{.returns = 280,
                                .starts_agreed = false,
                                .alpha = 0.0114,
                                .gamma = 0.0229,
                                .persistence = 0.9551};
    CHECK(approval_failures(disagree, rules).empty());
    CHECK(approval_evidence(disagree, rules).find("starts agree") == std::string::npos);
}

TEST_CASE("the evidence of a fit is its shape, and a rejected fit has none",
          variance_calibration_tags) {
    variance_fit fit;
    fit.fitted = true;
    fit.alpha = 0.05;
    fit.gamma = 0.02;
    fit.persistence = 0.96;
    fit.returns_used = 300;
    fit.starts_agreed = true;
    const auto e = evidence_of(fit);
    CHECK(e.returns == 300);
    CHECK(e.starts_agreed);
    CHECK(e.alpha == 0.05);
    CHECK(e.gamma == 0.02);
    CHECK(e.persistence == 0.96);

    const auto none = evidence_of(variance_fit{});
    CHECK(none.persistence == 0.0);
    CHECK_FALSE(approval_failures(none, variance_approval_rules{}).empty());
}

TEST_CASE("a fit whose shape is not finite fails the rules", variance_calibration_tags) {
    const variance_approval_rules rules{.by_policy = true};
    const fit_evidence nan{.returns = 280,
                           .starts_agreed = true,
                           .alpha = 0.0114,
                           .gamma = 0.0229,
                           .persistence = std::nan("")};
    CHECK(approval_failures(nan, rules) == std::vector<std::string>{"its shape is not finite"});
}

TEST_CASE("fit the returns in ORES_FIT_RETURNS_DIR as a calibration run fits them",
          "[.evidence][variance_calibration]") {
    const auto dir = ores::platform::environment::environment::get_value("ORES_FIT_RETURNS_DIR");
    if (!dir)
        SKIP("ORES_FIT_RETURNS_DIR names no directory of returns");
    std::vector<std::filesystem::path> files;
    for (const auto& entry : std::filesystem::directory_iterator(*dir))
        if (entry.path().extension() == ".txt")
            files.push_back(entry.path());
    std::ranges::sort(files);
    for (const auto& file : files) {
        std::ifstream in(file);
        std::vector<std::string> texts{"1"};
        double log_price = 0.0;
        for (double r = 0.0; in >> r;) {
            log_price += r;
            texts.push_back(std::format("{:.15g}", std::exp(log_price)));
        }
        const auto points = capture_variance_points(variance_days(texts.size()), texts, false);
        const auto fit = fit_variance(points, 0.5);
        REQUIRE(fit.fitted);
        std::cout << std::format(
            "{} {} alpha {:.4f} gamma {:.4f} beta {:.4f} persistence {:.4f} rho {} phi {} "
            "agreed {} | {}\n",
            file.stem().string(),
            fit.returns_used,
            *fit.alpha,
            *fit.gamma,
            *fit.beta,
            *fit.persistence,
            fit.long_run ? std::format("{:.4f}", fit.long_run->persistence) : "-",
            fit.long_run ? std::format("{:.4f}", fit.long_run->reaction) : "-",
            fit.starts_agreed,
            fit.components_reason);
    }
}
