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
#include "ores.analytics.quant/domain/i_yield_curve_process.hpp"
#include "ores.synthetic.api/feeds/ir_curve_template_resolver.hpp"
#include <catch2/catch_approx.hpp>
#include <catch2/catch_test_macros.hpp>
#include <cmath>
#include <stdexcept>

namespace {

class xccy_flat_process final : public ores::analytics::quant::domain::i_yield_curve_process {
public:
    double next() override {
        return rate;
    }
    double current() const override {
        return rate;
    }
    double discount_factor(std::size_t ticks_ahead) const override {
        return std::exp(-rate * static_cast<double>(ticks_ahead) / 365.0);
    }

private:
    static constexpr double rate = 0.03;
};

ores::synthetic::feed::ir_curve_resolved_entry xccy_one_year(double basis) {
    ores::synthetic::feed::ir_curve_resolved_entry e;
    e.point_id = "12M";
    e.start_tenor_code = "SPOT";
    e.curve_role = "XCCY_BASIS";
    e.instrument_code = "XCCY";
    e.ticks_ahead_start = 2;
    e.ticks_ahead_end = 367;
    e.fixed_leg_schedule = {{184, 182.0 / 365.0}, {367, 183.0 / 365.0}};
    e.xccy_basis = basis;
    return e;
}

}

TEST_CASE("a cross-currency basis quote is zero when the currency has no basis against USD",
          "[ir_curve_xccy_basis]") {
    const xccy_flat_process process;
    CHECK(ores::synthetic::feed::price_ir_curve_entry(process, xccy_one_year(0.0)) ==
          Catch::Approx(0.0).margin(1e-15));
}

TEST_CASE("a cross-currency basis quote values the currency leg at zero on the collateral curve",
          "[ir_curve_xccy_basis]") {
    const xccy_flat_process process;
    CHECK(ores::synthetic::feed::price_ir_curve_entry(process, xccy_one_year(0.002)) ==
          Catch::Approx(0.002031241126953831).epsilon(1e-12));
    CHECK(ores::synthetic::feed::price_ir_curve_entry(process, xccy_one_year(-0.002)) < 0.0);
}

TEST_CASE("a cross-currency basis entry with no payment is refused", "[ir_curve_xccy_basis]") {
    const xccy_flat_process process;
    auto e = xccy_one_year(0.002);
    e.fixed_leg_schedule.clear();
    CHECK_THROWS_AS(ores::synthetic::feed::price_ir_curve_entry(process, e), std::invalid_argument);
}
