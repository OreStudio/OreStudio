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
 * this program; if not, write to the Free Software Foundation, Inc., 51 Franklin
 * Street, Fifth Floor, Boston, MA 02110-1301, USA.
 */
#include "ores.marketdata.service/app/build_health.hpp"
#include <algorithm>
#include <catch2/catch_approx.hpp>
#include <catch2/catch_test_macros.hpp>
#include <chrono>
#include <cmath>
#include <limits>
#include <string>
#include <unordered_map>
#include <utility>
#include <vector>

constexpr const char* curve_health_tags = "[curve_health]";

namespace {

using ores::marketdata::service::app::build_health;
using ores::marketdata::service::app::curve_health;
using ores::marketdata::service::app::curve_pillar;
using ores::marketdata::service::app::health_grade;

using where_list = std::vector<std::string>;

/**
 * A curve a market could state: it bends, every input reprices, every input is
 * an hour old, and each pillar moved by one of its own daily standard
 * deviations since the build before.
 */
std::vector<curve_pillar> healthy_curve() {
    const std::vector<std::pair<std::string, double>> shape{
        {"1M", 0.0410}, {"3M", 0.0425}, {"1Y", 0.0440}, {"5Y", 0.0432}, {"10Y", 0.0451}};
    const std::vector<double> years{1.0 / 12.0, 0.25, 1.0, 5.0, 10.0};
    std::vector<curve_pillar> pillars;
    for (std::size_t i = 0; i < shape.size(); ++i)
        pillars.push_back({.tenor = shape[i].first,
                           .year_fraction = years[i],
                           .discount_factor = 0.9,
                           .zero_rate = shape[i].second,
                           .forward_rate = shape[i].second,
                           .repricing_error = 1.0e-9,
                           .input_age_hours = 1.0,
                           .prior_zero_rate = shape[i].second - 0.0005,
                           .daily_volatility = 0.0005});
    return pillars;
}

const ores::marketdata::service::app::build_measure& curve_measure(const build_health& health,
                                                                   const std::string& code) {
    const auto found = std::ranges::find(
        health.measures, code, &ores::marketdata::service::app::build_measure::code);
    REQUIRE(found != health.measures.end());
    return *found;
}

bool has_curve_measure(const build_health& health, const std::string& code) {
    return std::ranges::find(
               health.measures, code, &ores::marketdata::service::app::build_measure::code) !=
           health.measures.end();
}

}

TEST_CASE("a curve a market could state is green on every measure", curve_health_tags) {
    const auto health = curve_health(healthy_curve());

    CHECK(health.grade == health_grade::green);
    CHECK(health.measures.size() == 11);
    for (const auto& measure : health.measures) {
        CHECK(measure.grade == health_grade::green);
        CHECK(measure.where.empty());
    }
}

TEST_CASE("an input that does not reprice makes a curve amber and names the pillar",
          curve_health_tags) {
    auto pillars = healthy_curve();
    pillars[2].repricing_error = -0.0003;
    const auto health = curve_health(pillars);

    CHECK(health.grade == health_grade::amber);
    const auto& measure = curve_measure(health, "repricing_error_worst");
    CHECK(measure.value == Catch::Approx(0.0003));
    CHECK(measure.where == where_list{"1Y"});
}

TEST_CASE("a forward below the floor makes a curve red", curve_health_tags) {
    auto pillars = healthy_curve();
    pillars[3].forward_rate = -0.05;
    pillars[3].expected_jump = true;
    const auto health = curve_health(pillars);

    CHECK(health.grade == health_grade::red);
    CHECK(curve_measure(health, "forward_floor").where == where_list{"5Y"});
}

TEST_CASE("a discount factor that is not positive makes a curve red", curve_health_tags) {
    auto pillars = healthy_curve();
    pillars[4].discount_factor = 0.0;
    const auto health = curve_health(pillars);

    CHECK(health.grade == health_grade::red);
    CHECK(curve_measure(health, "discount_factor_positive").where == where_list{"10Y"});
    CHECK(curve_measure(health, "forward_floor").grade == health_grade::green);
}

TEST_CASE("a negative forward above the floor is not a fault", curve_health_tags) {
    auto pillars = healthy_curve();
    for (auto& pillar : pillars) {
        pillar.zero_rate -= 0.046;
        pillar.forward_rate -= 0.046;
        pillar.prior_zero_rate = *pillar.prior_zero_rate - 0.046;
    }
    CHECK(curve_health(pillars).grade == health_grade::green);
}

TEST_CASE("a forward that jumps across a pillar makes a curve amber", curve_health_tags) {
    auto pillars = healthy_curve();
    pillars[2].forward_rate = 0.09;
    const auto health = curve_health(pillars);

    CHECK(health.grade == health_grade::amber);
    CHECK(curve_measure(health, "forward_jump_worst").where == where_list{"1Y", "5Y"});
}

TEST_CASE("a jump that is expected, as at the turn of a year, is not graded", curve_health_tags) {
    auto pillars = healthy_curve();
    pillars[1].forward_rate = 0.09;
    pillars[1].expected_jump = true;
    pillars[2].expected_jump = true;

    CHECK(curve_measure(curve_health(pillars), "forward_jump_worst").grade == health_grade::green);
}

TEST_CASE("a curve that is a straight line in time is amber and says so", curve_health_tags) {
    auto pillars = healthy_curve();
    for (auto& pillar : pillars) {
        pillar.zero_rate = 0.04 + 0.001 * pillar.year_fraction;
        pillar.forward_rate = pillar.zero_rate;
        pillar.prior_zero_rate = pillar.zero_rate - 0.0005;
    }
    const auto health = curve_health(pillars);

    CHECK(health.grade == health_grade::amber);
    CHECK(curve_measure(health, "shapes_without_information").where ==
          where_list{"straight in time"});
}

TEST_CASE("a curve that is a straight line in the order of its pillars is amber and says so",
          curve_health_tags) {
    auto pillars = healthy_curve();
    for (std::size_t i = 0; i < pillars.size(); ++i) {
        pillars[i].zero_rate = 0.04 + 0.001 * static_cast<double>(i);
        pillars[i].forward_rate = pillars[i].zero_rate;
        pillars[i].prior_zero_rate = pillars[i].zero_rate - 0.0005;
    }

    CHECK(curve_measure(curve_health(pillars), "shapes_without_information").where ==
          where_list{"straight in pillar order"});
}

TEST_CASE("a flat curve is amber and is named once", curve_health_tags) {
    auto pillars = healthy_curve();
    for (auto& pillar : pillars) {
        pillar.zero_rate = 0.04;
        pillar.forward_rate = 0.04;
        pillar.prior_zero_rate = 0.0395;
    }
    const auto health = curve_health(pillars);
    const auto& measure = curve_measure(health, "shapes_without_information");

    CHECK(measure.grade == health_grade::amber);
    CHECK(measure.where == where_list{"flat"});
}

TEST_CASE("a curve of two pillars is not tested for its shape", curve_health_tags) {
    auto pillars = healthy_curve();
    pillars.resize(2);

    const auto health = curve_health(pillars);
    CHECK_FALSE(has_curve_measure(health, "shapes_without_information"));
    CHECK(has_curve_measure(health, "forward_jump_worst"));
}

TEST_CASE("a curve of one pillar is not tested for a jump of its forward", curve_health_tags) {
    auto pillars = healthy_curve();
    pillars.resize(1);
    const auto health = curve_health(pillars);

    CHECK_FALSE(has_curve_measure(health, "forward_jump_worst"));
    CHECK(health.grade == health_grade::green);
}

TEST_CASE("a curve with no pillar is red", curve_health_tags) {
    const auto health = curve_health({});

    CHECK(health.grade == health_grade::red);
    CHECK(curve_measure(health, "pillars_quoted").grade == health_grade::red);
}

TEST_CASE("a curve whose pillars all lack a quote is red", curve_health_tags) {
    const std::vector<curve_pillar> pillars{{.tenor = "1M", .quoted = false},
                                            {.tenor = "3M", .quoted = false}};
    const auto health = curve_health(pillars);

    CHECK(health.grade == health_grade::red);
    CHECK(curve_measure(health, "pillars_quoted").where == where_list{"1M", "3M"});
}

TEST_CASE("a number that is not finite is a breach and never green", curve_health_tags) {
    const double nan = std::numeric_limits<double>::quiet_NaN();

    auto forward = healthy_curve();
    forward[1].forward_rate = nan;
    const auto no_forward = curve_health(forward);
    CHECK(no_forward.grade == health_grade::red);
    CHECK(curve_measure(no_forward, "forward_floor").where == where_list{"3M"});
    CHECK(curve_measure(no_forward, "forward_jump_worst").grade == health_grade::amber);

    auto factor = healthy_curve();
    factor[1].discount_factor = nan;
    CHECK(curve_measure(curve_health(factor), "discount_factor_positive").grade ==
          health_grade::red);

    auto error = healthy_curve();
    error[1].repricing_error = nan;
    CHECK(curve_measure(curve_health(error), "repricing_error_worst").grade == health_grade::amber);

    auto zero = healthy_curve();
    zero[1].zero_rate = nan;
    CHECK(curve_measure(curve_health(zero), "move_worst").grade == health_grade::amber);
}

TEST_CASE("an input observed after the as-of is counted and not read as fresh", curve_health_tags) {
    auto pillars = healthy_curve();
    pillars[2].input_age_hours = -5.0;
    const auto health = curve_health(pillars);

    CHECK(health.grade == health_grade::amber);
    CHECK(curve_measure(health, "inputs_after_the_as_of").where == where_list{"1Y"});
}

TEST_CASE("a pillar with no quote makes a curve amber and takes no part in the other measures",
          curve_health_tags) {
    auto pillars = healthy_curve();
    pillars[1] = {.tenor = "3M", .quoted = false, .discount_factor = 0.0};
    const auto health = curve_health(pillars);

    CHECK(health.grade == health_grade::amber);
    const auto& measure = curve_measure(health, "pillars_quoted");
    CHECK(measure.value == 4.0);
    CHECK(measure.limit == 5.0);
    CHECK(measure.where == where_list{"3M"});
    CHECK(curve_measure(health, "forward_floor").grade == health_grade::green);
}

TEST_CASE("an old input makes a curve amber, and the newest input is stated beside the oldest",
          curve_health_tags) {
    auto pillars = healthy_curve();
    pillars[4].input_age_hours = 72.0;
    const auto health = curve_health(pillars);

    CHECK(health.grade == health_grade::amber);
    const auto& oldest = curve_measure(health, "input_age_oldest");
    CHECK(oldest.value == 72.0);
    CHECK(oldest.where == where_list{"10Y"});
    const auto& newest = curve_measure(health, "input_age_newest");
    CHECK(newest.value == 1.0);
    CHECK(newest.grade == health_grade::green);
}

TEST_CASE("a pillar that moved by many of its own standard deviations makes a curve amber",
          curve_health_tags) {
    auto pillars = healthy_curve();
    pillars[0].prior_zero_rate = pillars[0].zero_rate - 0.005;
    const auto health = curve_health(pillars);

    CHECK(health.grade == health_grade::amber);
    const auto& measure = curve_measure(health, "move_worst");
    CHECK(measure.value > 9.9);
    CHECK(measure.where == where_list{"1M"});
}

TEST_CASE("a pillar that did not move at all makes a curve amber", curve_health_tags) {
    auto pillars = healthy_curve();
    pillars[3].prior_zero_rate = pillars[3].zero_rate;
    const auto health = curve_health(pillars);

    CHECK(health.grade == health_grade::amber);
    CHECK(curve_measure(health, "pillars_unmoved").where == where_list{"5Y"});
}

TEST_CASE("a measure whose facts no pillar holds is left out and not read as green",
          curve_health_tags) {
    auto pillars = healthy_curve();
    for (auto& pillar : pillars) {
        pillar.repricing_error.reset();
        pillar.input_age_hours.reset();
        pillar.prior_zero_rate.reset();
        pillar.daily_volatility.reset();
    }
    const auto health = curve_health(pillars);

    CHECK(health.measures.size() == 5);
    CHECK_FALSE(has_curve_measure(health, "repricing_error_worst"));
    CHECK_FALSE(has_curve_measure(health, "input_age_oldest"));
    CHECK_FALSE(has_curve_measure(health, "move_worst"));
    CHECK_FALSE(has_curve_measure(health, "pillars_unmoved"));
}

TEST_CASE("a pillar with a history and no volatility is tested for no move only",
          curve_health_tags) {
    auto pillars = healthy_curve();
    for (auto& pillar : pillars)
        pillar.daily_volatility.reset();
    const auto health = curve_health(pillars);

    CHECK_FALSE(has_curve_measure(health, "move_worst"));
    CHECK(curve_measure(health, "pillars_unmoved").grade == health_grade::green);
}

TEST_CASE("the analytics of a curve state its pillars, with the age of each input",
          curve_health_tags) {
    using namespace std::chrono_literals;
    ores::marketdata::messaging::get_curve_analytics_response analytics;
    analytics.as_of = std::chrono::system_clock::time_point{} + 100h;
    analytics.market_pillars = {{.tenor = "1Y", .rate = 0.044, .as_of = analytics.as_of - 3h}};
    analytics.bootstrapped = {{.tenor = "1Y",
                               .year_fraction = 1.0,
                               .discount_factor = 0.957,
                               .zero_rate = 0.0439,
                               .implied_forward = 0.0441,
                               .prior_zero_rate = 0.0437},
                              {.tenor = "2Y",
                               .year_fraction = 2.0,
                               .discount_factor = 0.915,
                               .zero_rate = 0.0444,
                               .implied_forward = 0.0449}};

    const auto pillars = ores::marketdata::service::app::curve_pillars_of(analytics);

    REQUIRE(pillars.size() == 2);
    CHECK(pillars[0].tenor == "1Y");
    CHECK(pillars[0].forward_rate == 0.0441);
    CHECK(pillars[0].input_age_hours == 3.0);
    CHECK(pillars[0].prior_zero_rate == 0.0437);
    CHECK_FALSE(pillars[0].repricing_error.has_value());
    CHECK_FALSE(pillars[1].input_age_hours.has_value());
    CHECK_FALSE(pillars[1].prior_zero_rate.has_value());

    const auto health = curve_health(pillars);
    CHECK(health.grade == health_grade::green);
    CHECK_FALSE(has_curve_measure(health, "repricing_error_worst"));
    CHECK_FALSE(has_curve_measure(health, "move_worst"));
    CHECK(has_curve_measure(health, "input_age_oldest"));
}

TEST_CASE("the pillars of a build state the rates, and the age of each input it knows",
          curve_health_tags) {
    using namespace std::chrono;
    using ores::analytics::quant::service::bootstrapped_point;
    using ores::analytics::quant::service::day_count_convention_code;
    const year_month_day start{2026y / 1 / 1};
    const auto as_of = sys_days{start} + hours{12};
    const std::vector<bootstrapped_point> points{
        {.point_id = "1Y", .date = 2027y / 1 / 1, .discount_factor = std::exp(-0.04)},
        {.point_id = "2Y", .date = 2028y / 1 / 1, .discount_factor = std::exp(-0.10)},
        {.point_id = "3Y", .date = 2029y / 1 / 1, .discount_factor = 0.0}};
    const std::unordered_map<std::string, system_clock::time_point> observed{
        {"1Y", as_of - hours{2}}};

    const auto pillars = ores::marketdata::service::app::curve_pillars_of(
        points, observed, day_count_convention_code::A365F, start, as_of);

    REQUIRE(pillars.size() == 3);
    CHECK(pillars[0].tenor == "1Y");
    CHECK(std::abs(pillars[0].zero_rate - 0.04) < 1.0e-12);
    CHECK(std::abs(pillars[0].forward_rate - 0.04) < 1.0e-12);
    REQUIRE(pillars[0].input_age_hours);
    CHECK(std::abs(*pillars[0].input_age_hours - 2.0) < 1.0e-9);

    CHECK(std::abs(pillars[1].zero_rate - 0.05) < 1.0e-12);
    CHECK(std::abs(pillars[1].forward_rate - 0.06) < 1.0e-12);
    CHECK_FALSE(pillars[1].input_age_hours);

    CHECK(pillars[2].discount_factor == 0.0);
    const auto health = curve_health(pillars);
    CHECK(curve_measure(health, "discount_factor_positive").grade == health_grade::red);
}
