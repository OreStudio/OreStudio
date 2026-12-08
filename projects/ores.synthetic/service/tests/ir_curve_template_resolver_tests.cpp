/* -*- mode: c++; tab-width: 4; indent-tabs-mode: nil; c-basic-offset: 4 -*-
 *
 * Copyright (C) 2026 Marco Craveiro <marco.craveiro@gmail.com>
 *
 * This program is free software; you can redistribute it and/or modify it
 * under the terms of the GNU General Public License as published by the Free
 * Software Foundation; either version 3 of the License, or (at your option)
 * any later version.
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
#include "ores.synthetic.api/feeds/ir_curve_template_resolver.hpp"
#include <catch2/catch_approx.hpp>
#include <catch2/catch_test_macros.hpp>
#include <stdexcept>
#include <string>
#include <utility>
#include <vector>

namespace {

using ores::refdata::domain::instrument_code;
using ores::refdata::domain::payment_frequency;
using ores::refdata::domain::tenor;
using ores::refdata::domain::tenor_convention;
using ores::refdata::domain::tenor_convention_resolution;
using ores::synthetic::domain::ir_curve_template_entry;
using ores::synthetic::feed::ir_curve_refdata_context;
using ores::synthetic::feed::resolve;

tenor make_tenor(const std::string& code, const std::string& unit, int multiplier) {
    tenor t;
    t.code = code;
    t.kind = "PERIOD";
    t.unit = unit;
    t.multiplier = multiplier;
    return t;
}

tenor_convention_resolution make_resolution(const std::string& tenor_code) {
    tenor_convention_resolution r;
    r.convention_code = "RATES_SPOT_FORWARD";
    r.tenor_code = tenor_code;
    return r;
}

instrument_code make_instrument_code(const std::string& code, const std::string& curve_role) {
    instrument_code ic;
    ic.code = code;
    ic.curve_role = curve_role;
    return ic;
}

payment_frequency make_quarterly() {
    payment_frequency pf;
    pf.code = "Quarterly";
    pf.period_unit = "MONTH";
    pf.period_multiplier = 3;
    return pf;
}

ir_curve_template_entry
make_entry(int seq, const std::string& start, const std::string& end, const std::string& instr) {
    ir_curve_template_entry e;
    e.sequence_index = seq;
    e.start_tenor_code = start;
    e.end_tenor_code = end;
    e.instrument_code = instr;
    return e;
}

// SPOT (zero-duration), 3M, 6M, 2Y catalog + RATES_SPOT_FORWARD convention/resolutions,
// horizon == spot == 2026-01-01 (T+0, per the resolver's own documented simplification).
ir_curve_refdata_context make_context() {
    ir_curve_refdata_context ctx;

    ctx.tenors_by_code.emplace("SPOT", make_tenor("SPOT", "DAY", 0));
    ctx.tenors_by_code.emplace("3M", make_tenor("3M", "MONTH", 3));
    ctx.tenors_by_code.emplace("6M", make_tenor("6M", "MONTH", 6));
    ctx.tenors_by_code.emplace("2Y", make_tenor("2Y", "YEAR", 2));

    ctx.convention.code = "RATES_SPOT_FORWARD";
    ctx.convention.measured_from = "SPOT";
    ctx.convention.resolution_algorithm = "ANCHOR_OFFSET";

    for (const auto& code : {"SPOT", "3M", "6M", "2Y"})
        ctx.resolutions_by_tenor.emplace(code, make_resolution(code));

    ctx.instrument_codes_by_code.emplace("DEPO", make_instrument_code("DEPO", "DEPOSIT"));
    ctx.instrument_codes_by_code.emplace("FRA", make_instrument_code("FRA", "FRA"));
    ctx.instrument_codes_by_code.emplace("SWAP", make_instrument_code("SWAP", "SWAP"));

    ctx.payment_frequencies_by_code.emplace("Quarterly", make_quarterly());

    ctx.horizon = std::chrono::year{2026} / std::chrono::January / 1;
    ctx.spot = ctx.horizon;

    return ctx;
}

// The FOMC raw-grid template in its production shape (USD, tenor 'FOMC'):
// SPOT->1F DEPO, 1F->2F..7F->8F FRA, 8F->1Y IRS, resolved under
// RATES_SPOT_FOMC -- a SCHEDULE_STEP convention whose 1F..8F rows walk the
// FOMC_MEETING schedule (the meeting dates supplied as schedule_dates, in
// ascending order as the walk requires) and whose 1Y split tenor is a
// membership-only row resolving on the calendar axis (spot + one year).
std::vector<std::chrono::year_month_day> fomc_2026_meeting_dates() {
    using namespace std::chrono;
    return {2026y / January / 28d,
            2026y / March / 18d,
            2026y / April / 29d,
            2026y / June / 17d,
            2026y / July / 29d,
            2026y / September / 16d,
            2026y / October / 28d,
            2026y / December / 9d};
}

tenor make_fomc_tenor(const std::string& code, int meeting_ordinal) {
    tenor t;
    t.code = code;
    t.kind = "SPECIAL";
    t.unit = "NONE";
    t.multiplier = meeting_ordinal;
    return t;
}

ir_curve_refdata_context make_fomc_context() {
    using namespace std::chrono;
    ir_curve_refdata_context ctx;

    ctx.schedule_dates = fomc_2026_meeting_dates();
    ctx.tenors_by_code.emplace("SPOT", make_tenor("SPOT", "DAY", 0));
    for (int n = 1; n <= 8; ++n) {
        const auto code = std::to_string(n) + "F";
        ctx.tenors_by_code.emplace(code, make_fomc_tenor(code, n));
        tenor_convention_resolution r;
        r.convention_code = "RATES_SPOT_FOMC";
        r.tenor_code = code;
        r.offset_unit = "DAY";
        r.offset_multiplier = 0;
        r.schedule_code = "FOMC_MEETING";
        r.schedule_step_count = n;
        ctx.resolutions_by_tenor.emplace(code, std::move(r));
    }
    ctx.tenors_by_code.emplace("1Y", make_tenor("1Y", "YEAR", 1));
    ctx.resolutions_by_tenor.emplace("1Y", make_resolution("1Y")); // membership only

    ctx.convention.code = "RATES_SPOT_FOMC";
    ctx.convention.measured_from = "SPOT";
    ctx.convention.resolution_algorithm = "SCHEDULE_STEP";

    ctx.instrument_codes_by_code.emplace("DEPO", make_instrument_code("DEPO", "DEPOSIT"));
    ctx.instrument_codes_by_code.emplace("FRA", make_instrument_code("FRA", "FRA"));
    ctx.instrument_codes_by_code.emplace("IRS", make_instrument_code("IRS", "SWAP"));

    ctx.payment_frequencies_by_code.emplace("Quarterly", make_quarterly());

    ctx.horizon = 2026y / January / 2d;
    ctx.spot = ctx.horizon;

    return ctx;
}

std::vector<ir_curve_template_entry> make_fomc_entries() {
    std::vector<ir_curve_template_entry> out;
    out.push_back(make_entry(0, "SPOT", "1F", "DEPO"));
    for (int n = 1; n <= 7; ++n)
        out.push_back(make_entry(n, std::to_string(n) + "F", std::to_string(n + 1) + "F", "FRA"));
    out.push_back(make_entry(8, "8F", "1Y", "IRS"));
    return out;
}

}

TEST_CASE("resolve derives ticks and year_fraction for a Deposit (point) entry",
          "[ir_curve_template_resolver]") {
    const auto ctx = make_context();
    const auto out = resolve({make_entry(0, "SPOT", "3M", "DEPO")}, ctx, "Quarterly");

    REQUIRE(out.size() == 1);
    CHECK(out[0].curve_role == "DEPOSIT");
    CHECK(out[0].point_id == "3M");
    CHECK(out[0].ticks_ahead_start == 0);
    CHECK(out[0].ticks_ahead_end == 90); // 2026-01-01 -> 2026-04-01
    CHECK(out[0].year_fraction == Catch::Approx(90.0 / 365.0));
    CHECK(out[0].fixed_leg_schedule.empty());
}

TEST_CASE("resolve derives a genuine [start, end) window for an FRA (interval) entry",
          "[ir_curve_template_resolver]") {
    const auto ctx = make_context();
    const auto out = resolve({make_entry(0, "3M", "6M", "FRA")}, ctx, "Quarterly");

    REQUIRE(out.size() == 1);
    CHECK(out[0].curve_role == "FRA");
    CHECK(out[0].ticks_ahead_start == 90);                      // 2026-01-01 -> 2026-04-01
    CHECK(out[0].ticks_ahead_end == 181);                       // 2026-01-01 -> 2026-07-01
    CHECK(out[0].year_fraction == Catch::Approx(91.0 / 365.0)); // 2026-04-01 -> 2026-07-01
    CHECK(out[0].fixed_leg_schedule.empty());
}

TEST_CASE("resolve builds a quarterly fixed-leg schedule for a 2Y Swap entry",
          "[ir_curve_template_resolver]") {
    const auto ctx = make_context();
    const auto out = resolve({make_entry(0, "SPOT", "2Y", "SWAP")}, ctx, "Quarterly");

    REQUIRE(out.size() == 1);
    CHECK(out[0].curve_role == "SWAP");
    CHECK(out[0].ticks_ahead_start == 0);
    REQUIRE(out[0].fixed_leg_schedule.size() == 8); // 2Y / 3M

    // The schedule steps forward monotonically and lands exactly on the entry's own maturity.
    std::size_t previous = 0;
    double total_accrual = 0.0;
    for (const auto& step : out[0].fixed_leg_schedule) {
        CHECK(step.ticks_ahead > previous);
        previous = step.ticks_ahead;
        total_accrual += step.accrual_fraction;
    }
    CHECK(out[0].fixed_leg_schedule.back().ticks_ahead == out[0].ticks_ahead_end);
    CHECK(total_accrual == Catch::Approx(out[0].year_fraction));
}

TEST_CASE("resolve sorts output by sequence_index regardless of input order",
          "[ir_curve_template_resolver]") {
    const auto ctx = make_context();
    const auto out = resolve({make_entry(2, "SPOT", "2Y", "SWAP"),
                              make_entry(0, "SPOT", "3M", "DEPO"),
                              make_entry(1, "3M", "6M", "FRA")},
                             ctx,
                             "Quarterly");

    REQUIRE(out.size() == 3);
    CHECK(out[0].sequence_index == 0);
    CHECK(out[1].sequence_index == 1);
    CHECK(out[2].sequence_index == 2);
}

TEST_CASE("resolve throws on an unknown tenor code", "[ir_curve_template_resolver]") {
    const auto ctx = make_context();
    CHECK_THROWS_AS(resolve({make_entry(0, "SPOT", "9M", "DEPO")}, ctx, "Quarterly"),
                    std::invalid_argument);
}

TEST_CASE("resolve throws on an unknown instrument code", "[ir_curve_template_resolver]") {
    const auto ctx = make_context();
    CHECK_THROWS_AS(resolve({make_entry(0, "SPOT", "3M", "NOPE")}, ctx, "Quarterly"),
                    std::invalid_argument);
}

TEST_CASE("resolve throws on an unknown fixed-leg payment frequency for a Swap entry",
          "[ir_curve_template_resolver]") {
    const auto ctx = make_context();
    CHECK_THROWS_AS(resolve({make_entry(0, "SPOT", "2Y", "SWAP")}, ctx, "Monthly"),
                    std::invalid_argument);
}

TEST_CASE("resolve maps the FOMC template onto the meeting-dated point ids 1F..8F and the 1Y "
          "split",
          "[ir_curve_template_resolver]") {
    const auto ctx = make_fomc_context();
    const auto out = resolve(make_fomc_entries(), ctx, "Quarterly");

    REQUIRE(out.size() == 9);
    // SPOT->1F: the deposit pillar's point id is the first meeting.
    CHECK(out[0].curve_role == "DEPOSIT");
    CHECK(out[0].point_id == "1F");
    CHECK(out[0].ticks_ahead_start == 0);
    CHECK(out[0].ticks_ahead_end == 26); // 2026-01-02 -> 2026-01-28
    // 1F->2F, ..., 7F->8F: each FRA pillar ends at the next meeting.
    const std::vector<std::size_t> expected_end = {75, 117, 166, 208, 257, 299, 341};
    for (int n = 1; n <= 7; ++n) {
        CHECK(out[n].curve_role == "FRA");
        CHECK(out[n].point_id == std::to_string(n + 1) + "F");
        CHECK(out[n].ticks_ahead_end == expected_end[n - 1]); // 2026-03-18, ..., 2026-12-09
    }
    // 8F->1Y: the split pillar is the swap grid's first tenor, spot + 1 year.
    CHECK(out[8].curve_role == "SWAP");
    CHECK(out[8].point_id == "1Y");
    CHECK(out[8].ticks_ahead_start == 341); // 2026-12-09 (the 8th meeting)
    CHECK(out[8].ticks_ahead_end == 365);   // 2027-01-02 (the calendar-axis fallback)
}

TEST_CASE("resolve chains each FOMC interval start onto the previous meeting",
          "[ir_curve_template_resolver]") {
    const auto ctx = make_fomc_context();
    const auto out = resolve(make_fomc_entries(), ctx, "Quarterly");

    REQUIRE(out.size() == 9);
    // The FOMC-to-FOMC fixing windows fall out of the entry order: each
    // interval opens at the previous interval's maturity (a meeting date).
    for (int i = 1; i <= 8; ++i)
        CHECK(out[i].ticks_ahead_start == out[i - 1].ticks_ahead_end);
}

TEST_CASE("resolve builds a quarterly fixed-leg schedule for the 8F->1Y split swap",
          "[ir_curve_template_resolver]") {
    const auto ctx = make_fomc_context();
    const auto out = resolve(make_fomc_entries(), ctx, "Quarterly");

    REQUIRE(out.size() == 9);
    const auto& r = out[8];
    REQUIRE(r.curve_role == "SWAP");
    // The schedule anchors at spot and steps quarterly to the 1Y maturity
    // (1Y / 3M); its accruals span spot -> maturity, unlike the entry's own
    // year_fraction, which spans 8F -> 1Y (the final meeting to maturity).
    REQUIRE(r.fixed_leg_schedule.size() == 4);
    std::size_t previous = 0;
    for (const auto& step : r.fixed_leg_schedule) {
        CHECK(step.ticks_ahead > previous);
        previous = step.ticks_ahead;
    }
    CHECK(r.fixed_leg_schedule.back().ticks_ahead == r.ticks_ahead_end);
}

TEST_CASE("the index tenor of a curve is 1D for an overnight index and for the FOMC variant, "
          "and the config's own period for a term index",
          "[ir_curve_template_resolver]") {
    ores::synthetic::domain::ir_curve_generation_config cfg;
    cfg.currency_code = "USD";
    cfg.index_family = "sofr";

    cfg.tenor = "";
    CHECK(ores::synthetic::feed::ir_curve_index_tenor(cfg) == "1D");

    cfg.tenor = "FOMC";
    CHECK(ores::synthetic::feed::ir_curve_index_tenor(cfg) == "1D");

    cfg.currency_code = "EUR";
    cfg.index_family = "euribor";
    cfg.tenor = "6M";
    CHECK(ores::synthetic::feed::ir_curve_index_tenor(cfg) == "6M");
}

TEST_CASE("only the discounting curve on the overnight index discounts its currency",
          "[ir_curve_template_resolver]") {
    using ores::synthetic::feed::ir_curve_discounts_its_currency;
    ores::synthetic::domain::ir_curve_generation_config cfg;
    cfg.currency_code = "USD";
    cfg.index_family = "sofr";

    cfg.role = "self_discounting";
    CHECK(ir_curve_discounts_its_currency(cfg));
    cfg.role = "discount";
    CHECK(ir_curve_discounts_its_currency(cfg));

    // The meeting-dated short end shares the overnight index and stops after a year.
    cfg.role = "self_discounting";
    cfg.tenor = "FOMC";
    CHECK_FALSE(ir_curve_discounts_its_currency(cfg));

    cfg.index_family = "libor";
    cfg.role = "projection";
    cfg.tenor = "6M";
    CHECK_FALSE(ir_curve_discounts_its_currency(cfg));
}

TEST_CASE("the process of a currency is its discounting curve's, the one that starts first",
          "[ir_curve_template_resolver]") {
    using ores::synthetic::feed::process_curve_of;
    const auto curve = [](std::string name, std::string ccy) {
        ores::synthetic::domain::ir_curve_generation_config cfg;
        cfg.source_name = std::move(name);
        cfg.currency_code = std::move(ccy);
        cfg.role = "discount";
        cfg.rate_source = "process";
        cfg.enabled = true;
        return cfg;
    };
    std::vector<ores::synthetic::domain::ir_curve_generation_config> curves{
        curve("usd-by-hand", "USD"), curve("usd-auto", "USD"), curve("eur", "EUR")};
    curves[1].auto_start = true;

    const auto* usd = process_curve_of(curves, "USD");
    REQUIRE(usd != nullptr);
    CHECK(usd->source_name == "usd-auto");

    const auto* eur = process_curve_of(curves, "EUR");
    REQUIRE(eur != nullptr);
    CHECK(eur->source_name == "eur");
}

TEST_CASE("a currency whose curves run no process, or project, or are disabled has no process",
          "[ir_curve_template_resolver]") {
    using ores::synthetic::feed::process_curve_of;
    ores::synthetic::domain::ir_curve_generation_config cfg;
    cfg.currency_code = "USD";
    cfg.role = "discount";
    cfg.rate_source = "process";
    cfg.enabled = true;

    auto projection = cfg;
    projection.role = "projection";
    auto disabled = cfg;
    disabled.enabled = false;
    auto stated = cfg;
    stated.rate_source = "stated";
    const std::vector<ores::synthetic::domain::ir_curve_generation_config> curves{
        projection, disabled, stated};

    CHECK(process_curve_of(curves, "USD") == nullptr);
    CHECK(process_curve_of(curves, "JPY") == nullptr);
    CHECK(process_curve_of({}, "USD") == nullptr);
}

TEST_CASE("only the FOMC variant resolves its tenors under the meeting-dated convention",
          "[ir_curve_template_resolver]") {
    ores::synthetic::domain::ir_curve_generation_config cfg;
    cfg.index_family = "sofr";

    cfg.tenor = "";
    CHECK(ores::synthetic::feed::ir_curve_tenor_convention_code(cfg) == "RATES_SPOT_FORWARD");

    cfg.tenor = "FOMC";
    CHECK(ores::synthetic::feed::ir_curve_tenor_convention_code(cfg) == "RATES_SPOT_FOMC");

    cfg.tenor = "6M";
    CHECK(ores::synthetic::feed::ir_curve_tenor_convention_code(cfg) == "RATES_SPOT_FORWARD");
}
