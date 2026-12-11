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
#include "ores.analytics.quant/domain/market_board.hpp"
#include <catch2/catch_approx.hpp>
#include <catch2/catch_test_macros.hpp>
#include <chrono>
#include <cmath>
#include <stdexcept>
#include <string>
#include <vector>

using namespace ores::analytics::quant::domain;

namespace {

using board_clock = std::chrono::system_clock;

const std::chrono::year_month_day board_spot_date{
    std::chrono::year{2026}, std::chrono::November, std::chrono::day{16}};

std::chrono::year_month_day board_day(int offset) {
    return std::chrono::year_month_day(std::chrono::sys_days(board_spot_date) +
                                       std::chrono::days(offset));
}

/// A curve of three points on a flat three percent rate, so every factor is a number
/// a reader can check by hand.
std::vector<curve_point> board_curve() {
    std::vector<curve_point> points;
    for (const int offset : {0, 90, 365}) {
        const double years = static_cast<double>(offset) / 365.0;
        points.push_back({.date = board_day(offset), .discount_factor = std::exp(-0.03 * years)});
    }
    return points;
}

}

TEST_CASE("a member asked for twice is one member", "[market_board]") {
    market_board board;
    const auto first = board.member_of(market_member_kind::curve, "USD");
    const auto again = board.member_of(market_member_kind::curve, "USD");
    const auto other = board.member_of(market_member_kind::curve, "EUR");
    const auto pair = board.member_of(market_member_kind::spot, "EURUSD");

    CHECK(first == again);
    CHECK(first != other);
    CHECK(other != pair);
    CHECK(board.size() == 3);
}

TEST_CASE("a curve publishes its points and reads them back", "[market_board]") {
    market_board board;
    const auto id = board.member_of(market_member_kind::curve, "USD");
    const auto points = board_curve();
    const auto at = board_clock::time_point(std::chrono::seconds(1'000));

    board.publish_curve(id, board_spot_date, points, at);
    const auto view = board.view(id);

    CHECK(view.kind == market_member_kind::curve);
    CHECK(view.code == "USD");
    CHECK(view.published);
    CHECK(view.published_at == at);
    CHECK(view.spot_date == board_spot_date);
    REQUIRE(view.points.size() == points.size());
    for (std::size_t i = 0; i < points.size(); ++i) {
        CHECK(view.points[i].date == points[i].date);
        CHECK(view.points[i].discount_factor ==
              Catch::Approx(points[i].discount_factor).epsilon(1e-15));
    }
    CHECK(view.spot == 0.0);
}

TEST_CASE("a republish replaces the values and the timestamp", "[market_board]") {
    market_board board;
    const auto id = board.member_of(market_member_kind::curve, "USD");
    const auto at = board_clock::time_point(std::chrono::seconds(1'000));

    board.publish_curve(id, board_spot_date, board_curve(), at);

    const std::vector<curve_point> shorter{{.date = board_day(30), .discount_factor = 0.9}};
    const auto later = at + std::chrono::seconds(60);
    board.publish_curve(id, board_spot_date, shorter, later);

    const auto view = board.view(id);
    CHECK(view.published_at == later);
    REQUIRE(view.points.size() == 1);
    CHECK(view.points.front().date == board_day(30));
    CHECK(view.points.front().discount_factor == Catch::Approx(0.9).epsilon(1e-15));
}

TEST_CASE("a spot publishes its level and reads it back", "[market_board]") {
    market_board board;
    const auto id = board.member_of(market_member_kind::spot, "EURUSD");
    const auto at = board_clock::time_point(std::chrono::seconds(2'000));

    CHECK_FALSE(board.view(id).published);

    board.publish_spot(id, 1.0842, at);
    const auto view = board.view(id);
    CHECK(view.kind == market_member_kind::spot);
    CHECK(view.code == "EURUSD");
    CHECK(view.published);
    CHECK(view.published_at == at);
    CHECK(view.spot == Catch::Approx(1.0842).epsilon(1e-15));
    CHECK(view.points.empty());
}

TEST_CASE("a member nobody published reads as not published", "[market_board]") {
    market_board board;
    const auto id = board.member_of(market_member_kind::curve, "USD");
    const auto view = board.view(id);
    CHECK_FALSE(view.published);
    CHECK(view.points.empty());
}

TEST_CASE("finding a member never creates one", "[market_board]") {
    market_board board;
    const auto id = board.member_of(market_member_kind::curve, "USD");

    CHECK(*board.find(market_member_kind::curve, "USD") == id);
    CHECK_FALSE(board.find(market_member_kind::spot, "USD").has_value());
    CHECK_FALSE(board.find(market_member_kind::curve, "EUR").has_value());
    CHECK(board.size() == 1);
}

TEST_CASE("a member refuses the kind it is not", "[market_board]") {
    market_board board;
    const auto curve = board.member_of(market_member_kind::curve, "USD");
    const auto spot = board.member_of(market_member_kind::spot, "EURUSD");
    const auto at = board_clock::time_point(std::chrono::seconds(1'000));

    CHECK_THROWS_AS(board.publish_spot(curve, 1.0, at), std::invalid_argument);
    CHECK_THROWS_AS(board.publish_curve(spot, board_spot_date, board_curve(), at),
                    std::invalid_argument);
    CHECK_THROWS_AS(board.view(7), std::invalid_argument);
    CHECK_THROWS_AS(board.publish_spot(7, 1.0, at), std::invalid_argument);
}

TEST_CASE("a board with no room refuses to be built", "[market_board]") {
    CHECK_THROWS_AS(market_board{0}, std::invalid_argument);
}

TEST_CASE("a full board refuses another member", "[market_board]") {
    market_board board{2};
    static_cast<void>(board.member_of(market_member_kind::curve, "USD"));
    static_cast<void>(board.member_of(market_member_kind::curve, "EUR"));
    CHECK_THROWS_AS(board.member_of(market_member_kind::curve, "GBP"), std::length_error);
}

TEST_CASE("a publish reuses the member's storage once the size holds", "[market_board]") {
    // The claim the surface feed's tick depends on: after the first publish of a curve
    // of this size, a republish of the same size writes into the same buffer rather than
    // allocating a new one.
    market_board board;
    const auto id = board.member_of(market_member_kind::curve, "USD");
    const auto points = board_curve();
    const auto at = board_clock::time_point(std::chrono::seconds(1'000));

    board.publish_curve(id, board_spot_date, points, at);
    const auto first = board.view(id).points.data();

    for (int tick = 0; tick < 100; ++tick) {
        board.publish_curve(id, board_spot_date, points, at + std::chrono::seconds(tick));
        CHECK(board.view(id).points.data() == first);
    }
}

TEST_CASE("adding a member leaves the ones before it where they were", "[market_board]") {
    // An id is stable for the life of the board, which is what lets a feed keep it.
    market_board board;
    const auto usd = board.member_of(market_member_kind::curve, "USD");
    const auto at = board_clock::time_point(std::chrono::seconds(1'000));
    board.publish_curve(usd, board_spot_date, board_curve(), at);

    for (int i = 0; i < 32; ++i)
        static_cast<void>(
            board.member_of(market_member_kind::curve, std::string("CCY") + std::to_string(i)));

    const auto view = board.view(usd);
    CHECK(view.code == "USD");
    REQUIRE(view.points.size() == 3);
    CHECK(view.points.front().date == board_spot_date);
}

TEST_CASE("an index rate publishes its rate and reads it back", "[market_board]") {
    market_board board;
    const auto id = board.member_of(market_member_kind::index_rate,
                                    "oresmd://ir/USD?type=fixing&index=ibor&name=SOFR");
    const auto spot = board.member_of(market_member_kind::spot, "EURUSD");
    const auto at = board_clock::time_point(std::chrono::seconds(3'000));

    board.publish_rate(id, 0.0431, at);
    const auto view = board.view(id);
    CHECK(view.kind == market_member_kind::index_rate);
    CHECK(view.published);
    CHECK(view.published_at == at);
    CHECK(view.spot == Catch::Approx(0.0431).epsilon(1e-15));
    CHECK_THROWS_AS(board.publish_rate(spot, 0.04, at), std::invalid_argument);
    CHECK_THROWS_AS(board.publish_spot(id, 0.04, at), std::invalid_argument);
}

TEST_CASE("a volatility state publishes its factors and reads them back", "[market_board]") {
    market_board board;
    const auto id = board.member_of(market_member_kind::volatility_state, "synthetic.spot.eurusd");
    const auto at = board_clock::time_point(std::chrono::seconds(1'000));
    const volatility_state state{.factors = {{{.variance = 0.03,
                                               .long_run_variance = 0.008,
                                               .reversion = 12.0,
                                               .volatility_of_variance = 1.1,
                                               .correlation = -0.4},
                                              {.variance = 0.01,
                                               .long_run_variance = 0.002,
                                               .reversion = 1.0,
                                               .volatility_of_variance = 0.6,
                                               .correlation = -0.2}}},
                                 .factor_count = 2,
                                 .skewness = -0.1,
                                 .excess_kurtosis = 0.5};

    CHECK_FALSE(board.view(id).published);
    board.publish_volatility_state(id, state, at);
    const auto view = board.view(id);

    CHECK(view.kind == market_member_kind::volatility_state);
    CHECK(view.published);
    CHECK(view.published_at == at);
    CHECK(view.volatility == state);
}

TEST_CASE("a volatility state is not a spot of the same name", "[market_board]") {
    market_board board;
    const auto spot = board.member_of(market_member_kind::spot, "EURUSD");
    const auto state = board.member_of(market_member_kind::volatility_state, "EURUSD");
    const auto at = board_clock::time_point(std::chrono::seconds(1'000));

    CHECK(spot != state);
    CHECK_THROWS_AS(board.publish_volatility_state(spot, {}, at), std::invalid_argument);
    CHECK_THROWS_AS(board.publish_spot(state, 1.0, at), std::invalid_argument);
}

TEST_CASE("a latent surface publishes its slices and its law's and reads them back",
          "[market_board]") {
    market_board board;
    const auto id = board.member_of(market_member_kind::latent_surface, "USD-SOFR");
    CHECK_FALSE(board.view(id).published);
    CHECK(board.view(id).surface.empty());

    const std::vector<latent_surface_point> surface{
        {.years = 1.0,
         .theta = 1e-4,
         .rho = -0.2,
         .psi = 4e-3,
         .law_theta = 1.1e-4,
         .law_rho = -0.25,
         .law_psi = 4.5e-3},
        {.years = 2.0, .theta = 2e-4, .rho = -0.1, .psi = 5e-3, .law_theta = 1.9e-4}};
    const auto at = board_clock::time_point(std::chrono::seconds(1'000));
    board.publish_latent_surface(id, 2.0, surface, at);
    const auto view = board.view(id);
    CHECK(view.published);
    CHECK(view.published_at == at);
    CHECK(view.term_years == 2.0);
    REQUIRE(view.surface.size() == 2);
    CHECK(view.surface[1].years == 2.0);
    CHECK(view.surface[0].law_theta == 1.1e-4);
    CHECK(view.surface[0].law_rho == -0.25);
    CHECK(view.surface[0].law_psi == 4.5e-3);

    const auto curve = board.member_of(market_member_kind::curve, "USD-SOFR");
    CHECK_THROWS_AS(board.publish_latent_surface(curve, 2.0, surface, at), std::invalid_argument);
}
