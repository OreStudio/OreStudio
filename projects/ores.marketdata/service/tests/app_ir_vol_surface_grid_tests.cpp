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
#include "ores.marketdata.api/datum/oresmd_uri_codec.hpp"
#include "ores.marketdata.service/app/ir_vol_surface_grid.hpp"
#include <catch2/catch_test_macros.hpp>
#include <string>
#include <vector>

namespace {

using namespace ores::marketdata::service::app;

/// The blueprint's grid: nine expiries by four terms by five strike levels is too much to write
/// by hand, so two of each is enough to state the order and the slices.
const std::string expiries = "1Y,6M";
const std::string terms = "10Y,5Y";
const std::string levels = "-2,-1,ATM,+1,+2";

/// A surface of every cell of the grid, each cell stating its levels at a volatility that names
/// the cell and the level, so a point out of order is a point with the wrong number.
std::vector<ir_vol_grid_point> full_surface() {
    std::vector<ir_vol_grid_point> points;
    const std::vector<std::string> cells[] = {
        {"6M", "5Y"}, {"6M", "10Y"}, {"1Y", "5Y"}, {"1Y", "10Y"}};
    for (const auto& cell : cells)
        for (const auto& level : {"-2", "-1", "ATM", "+1", "+2"})
            points.push_back(
                {.expiry = cell[0], .term = cell[1], .level = level, .volatility = 0.01});
    return points;
}

}

TEST_CASE("a_surface_is_ordered_on_its_blueprints_grid", "[ir_vol_grid]") {
    auto points = full_surface();
    // The store answers in whatever order it holds the rows, so the grid is what orders them.
    std::swap(points.front(), points.back());
    const auto grid = ir_vol_surface_grid_of(points, expiries, terms, levels, "", "");
    const std::string why = grid.has_value() ? std::string{} : grid.error();
    INFO(why);
    REQUIRE(grid.has_value());

    CHECK(grid->expiries == std::vector<std::string>{"6M", "1Y"});
    CHECK(grid->terms == std::vector<std::string>{"5Y", "10Y"});
    CHECK(grid->levels == std::vector<std::string>{"-2", "-1", "ATM", "+1", "+2"});
    REQUIRE(grid->points.size() == 20);
    // Shortest expiry first, then shortest term, then the ladder from its lowest level.
    CHECK(grid->points.front().expiry == "6M");
    CHECK(grid->points.front().term == "5Y");
    CHECK(grid->points.front().level == "-2");
    CHECK(grid->points[4].level == "+2");
    CHECK(grid->points[5].term == "10Y");
    CHECK(grid->points.back().expiry == "1Y");
    CHECK(grid->points.back().term == "10Y");
}

TEST_CASE("a_slice_keeps_one_expiry_or_one_term_across_the_rest", "[ir_vol_grid]") {
    const auto by_expiry =
        ir_vol_surface_grid_of(full_surface(), expiries, terms, levels, "1Y", "");
    const std::string why = by_expiry.has_value() ? std::string{} : by_expiry.error();
    INFO(why);
    REQUIRE(by_expiry.has_value());
    CHECK(by_expiry->expiries == std::vector<std::string>{"1Y"});
    CHECK(by_expiry->terms == std::vector<std::string>{"5Y", "10Y"});
    CHECK(by_expiry->points.size() == 10);
    // Every point of the slice stands at the expiry the slice kept, and its
    // other two coordinates name the axis values, not positions on them.
    for (const auto& point : by_expiry->points)
        CHECK(point.expiry == "1Y");

    const auto by_term = ir_vol_surface_grid_of(full_surface(), expiries, terms, levels, "", "5Y");
    REQUIRE(by_term.has_value());
    CHECK(by_term->expiries == std::vector<std::string>{"6M", "1Y"});
    CHECK(by_term->terms == std::vector<std::string>{"5Y"});
    CHECK(by_term->points.size() == 10);
    for (const auto& point : by_term->points)
        CHECK(point.term == "5Y");

    const auto one_cell =
        ir_vol_surface_grid_of(full_surface(), expiries, terms, levels, "6M", "10Y");
    REQUIRE(one_cell.has_value());
    CHECK(one_cell->points.size() == 5);
    for (const auto& point : one_cell->points) {
        CHECK(point.expiry == "6M");
        CHECK(point.term == "10Y");
    }
}

TEST_CASE("a_surface_the_grid_does_not_hold_is_refused", "[ir_vol_grid]") {
    // An expiry the blueprint does not list is not a slice of its surface.
    const auto unknown_expiry =
        ir_vol_surface_grid_of(full_surface(), expiries, terms, levels, "3Y", "");
    REQUIRE_FALSE(unknown_expiry.has_value());
    CHECK(unknown_expiry.error().find("no expiry 3Y") != std::string::npos);

    // A point that is not on the grid is a surface of another blueprint, not a point to guess at.
    auto stray = full_surface();
    stray.push_back({.expiry = "1Y", .term = "2Y", .level = "ATM", .volatility = 0.01});
    const auto off_grid = ir_vol_surface_grid_of(stray, expiries, terms, levels, "", "");
    REQUIRE_FALSE(off_grid.has_value());
    CHECK(off_grid.error().find("not on the blueprint's grid") != std::string::npos);

    // A slice with no point in it states nothing rather than an empty surface.
    std::vector<ir_vol_grid_point> only_6m;
    for (const auto& point : full_surface())
        if (point.expiry == "6M")
            only_6m.push_back(point);
    const auto empty = ir_vol_surface_grid_of(only_6m, expiries, terms, levels, "1Y", "");
    REQUIRE_FALSE(empty.has_value());
    CHECK(empty.error().find("no point of the slice") != std::string::npos);
}

TEST_CASE("a_pass_through_surface_is_ordered_on_maturities_and_absolute_strikes", "[ir_vol_grid]") {
    const std::vector<ir_vol_grid_point> caps{
        {.expiry = "5Y", .term = "1M", .level = "0.02", .volatility = 0.012},
        {.expiry = "1Y", .term = "1M", .level = "0.02", .volatility = 0.011},
        {.expiry = "1Y", .term = "1M", .level = "0.01", .volatility = 0.010}};
    const auto grid =
        ir_vol_surface_grid_of(caps, "5Y,1Y", "1M", "0.02,0.01", "", "", "pass_through");
    const std::string why = grid.has_value() ? std::string{} : grid.error();
    INFO(why);
    REQUIRE(grid.has_value());
    CHECK(grid->expiries == std::vector<std::string>{"1Y", "5Y"});
    CHECK(grid->levels == std::vector<std::string>{"0.01", "0.02"});
    REQUIRE(grid->points.size() == 3);
    CHECK(grid->points[0].volatility == 0.010);
    CHECK(grid->points[2].volatility == 0.012);

    // The same strikes read as distances from the money are refused.
    CHECK_FALSE(ir_vol_surface_grid_of(caps, "5Y,1Y", "1M", "0.02,0.01", "", "").has_value());
}

namespace {

const std::string output_series_uri =
    "oresmd://ir/USD?type=series&instrument=swaption&quote=rate_nvol&quote_tag=SURFACE-USD";

const std::string marked_address =
    "oresmd://ir/USD?type=quote&instrument=swaption&quote=rate_nvol&quote_tag=SURFACE-USD"
    "&expiry=1Y&term=5Y&dimension=Smile&strike_level=-1";

ores::marketdata::datum::market_datum output_series() {
    return *ores::marketdata::datum::oresmd_uri_codec::read(output_series_uri);
}

const ir_vol_surface_axes axes{
    .expiries = expiries, .terms = terms, .levels = levels, .smile_model = "normal_essvi"};

}

TEST_CASE("an_override_names_a_point_of_the_surfaces_grid", "[ir_vol_grid]") {
    const auto marked = marked_point_of(marked_address, output_series(), axes, 0.0123);
    const std::string why = marked.has_value() ? std::string{} : marked.error();
    INFO(why);
    REQUIRE(marked.has_value());
    CHECK(marked->address == marked_address);
    CHECK(marked->point.expiry == "1Y");
    CHECK(marked->point.term == "5Y");
    CHECK(marked->point.level == "-1");
    CHECK(marked->point.volatility == 0.0123);

    const auto atm = marked_point_of(
        "oresmd://ir/USD?type=quote&instrument=swaption&quote=rate_nvol&quote_tag=SURFACE-USD"
        "&expiry=6M&term=10Y&dimension=ATM",
        output_series(),
        axes,
        0.01);
    REQUIRE(atm.has_value());
    CHECK(atm->point.level == "ATM");
}

TEST_CASE("an_override_off_the_surface_is_refused", "[ir_vol_grid]") {
    // A quote of the source series is not a point of the surface.
    CHECK_FALSE(marked_point_of("oresmd://ir/USD?type=quote&instrument=swaption&quote=rate_nvol"
                                "&expiry=1Y&term=5Y&dimension=Smile&strike_level=-1",
                                output_series(),
                                axes,
                                0.01)
                    .has_value());
    // An expiry, a term or a level the grid does not name.
    for (const auto* point : {"&expiry=2Y&term=5Y&dimension=Smile&strike_level=-1",
                              "&expiry=1Y&term=7Y&dimension=Smile&strike_level=-1",
                              "&expiry=1Y&term=5Y&dimension=Smile&strike_level=3"}) {
        INFO(point);
        CHECK_FALSE(marked_point_of("oresmd://ir/USD?type=quote&instrument=swaption&quote=rate_nvol"
                                    "&quote_tag=SURFACE-USD" +
                                        std::string(point),
                                    output_series(),
                                    axes,
                                    0.01)
                        .has_value());
    }
    CHECK_FALSE(marked_point_of("not an address", output_series(), axes, 0.01).has_value());
}

TEST_CASE("a_pin_names_a_cell_of_the_grid_and_a_parameter_of_its_smile", "[ir_vol_grid]") {
    const auto pin = pin_of("parameter=rho&term=5Y&expiry=1Y", axes, -0.3);
    const std::string why = pin.has_value() ? std::string{} : pin.error();
    INFO(why);
    REQUIRE(pin.has_value());
    CHECK(pin->expiry == "1Y");
    CHECK(pin->term == "5Y");
    CHECK(pin->parameter == "rho");
    CHECK(pin->target == "expiry=1Y&term=5Y&parameter=rho");
    CHECK(pin_of("expiry=1Y&term=5Y&parameter=psi", axes, 0.002).has_value());

    CHECK_FALSE(pin_of("expiry=2Y&term=5Y&parameter=rho", axes, 0.1).has_value());
    CHECK_FALSE(pin_of("expiry=1Y&term=5Y&parameter=theta", axes, 0.1).has_value());
    CHECK_FALSE(pin_of("expiry=1Y&term=5Y&parameter=rho", axes, 1.2).has_value());
    CHECK_FALSE(pin_of("expiry=1Y&term=5Y&parameter=psi", axes, 0.0).has_value());
    CHECK_FALSE(pin_of("expiry=1Y&term=5Y", axes, 0.1).has_value());
    CHECK_FALSE(pin_of("expiry=1Y&expiry=6M&parameter=rho", axes, 0.1).has_value());
    CHECK_FALSE(pin_of("10Y 2Y rho", axes, 0.1).has_value());

    const ir_vol_surface_axes caps{
        .expiries = expiries, .terms = terms, .levels = levels, .smile_model = "pass_through"};
    CHECK_FALSE(pin_of("expiry=1Y&term=5Y&parameter=rho", caps, 0.1).has_value());
}
