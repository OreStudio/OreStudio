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
#include "ores.analytics.quant/domain/business_day_calendar_set.hpp"
#include "ores.analytics.quant/domain/business_day_mask.hpp"
#include "ores.analytics.quant/domain/calendar_ruleset.hpp"
#include "ores.analytics.quant/domain/date_convention.hpp"
#include "ores.analytics.quant/service/calendar_rule_engine.hpp"
#include "ores.analytics.quant/service/fixing_dates.hpp"
#include "ores.analytics.quant/service/quantlib_calendar_rulesets.hpp"
#include "ores.analytics.quant/service/schedule_construction.hpp"
#include <algorithm>
#include <bitset>
#include <catch2/catch_test_macros.hpp>
#include <chrono>
#include <cstddef>
#include <cstdint>
#include <cstdlib>
#include <iostream>
#include <limits>
#include <memory>
#include <new>
#include <span>
#include <vector>

/*
 * The cost of the schedule engine over a batch of thousands of legs: the time
 * of each stage, the memory a leg takes, and the count of allocations, which
 * must not grow with the batch. The figures are printed by the case hidden
 * under "[.benchmark]". The other cases assert them, so that a change which
 * brings back work or an allocation for each leg fails the suite.
 */

namespace {

/// The allocations of this thread, counted by the replaced operator new. A
/// stage that worked on another thread would not be counted here.
thread_local std::size_t schedule_cost_allocations = 0;

}

/*
 * Every allocation of the test binary passes here. A count is the one proof
 * that a stage allocates nothing: the stages write through iterators, so they
 * take no allocator a test could replace. The memory comes from malloc, so a
 * sanitizer still finds a leak or an overflow, and no longer finds a new that
 * is freed by the wrong form of delete.
 */
void* operator new(std::size_t size) {
    ++schedule_cost_allocations;
    if (void* const memory = std::malloc(size != 0 ? size : 1))
        return memory;
    throw std::bad_alloc{};
}

void operator delete(void* memory) noexcept {
    std::free(memory);
}

void operator delete(void* memory, std::size_t) noexcept {
    std::free(memory);
}

namespace {

using ores::analytics::quant::domain::business_day_calendar_set;
using ores::analytics::quant::domain::business_day_convention;
using ores::analytics::quant::domain::business_day_mask;
using ores::analytics::quant::domain::calendar_date_row;
using ores::analytics::quant::domain::date_generation_rule;
using ores::analytics::quant::domain::date_horizon;
using ores::analytics::quant::domain::date_period;
using ores::analytics::quant::domain::fixing_observation;
using ores::analytics::quant::domain::period_unit;
using ores::analytics::quant::service::adjust_schedule_dates;
using ores::analytics::quant::service::calendar_rule_engine;
using ores::analytics::quant::service::contract_schedule_dates;
using ores::analytics::quant::service::derive_fixing_dates;
using ores::analytics::quant::service::fixing_rule_columns;
using ores::analytics::quant::service::generate_schedule_dates;
using ores::analytics::quant::service::no_date;
using ores::analytics::quant::service::quantlib_calendar_rulesets;
using ores::analytics::quant::service::schedule_adjustment_columns;
using ores::analytics::quant::service::schedule_date_bound;
using ores::analytics::quant::service::schedule_rule_columns;

using namespace std::chrono;

constexpr date_horizon schedule_cost_horizon{sys_days{year{2020} / January / 1},
                                             sys_days{year{2045} / December / 31}};

/// TARGET as a mask over the years the batch uses.
const std::vector<business_day_mask>& schedule_cost_calendars() {
    static const std::vector<business_day_mask> masks = [] {
        const std::vector rulesets = {quantlib_calendar_rulesets::target()};
        const auto holidays = calendar_rule_engine::instantiate_holidays_batch(
            rulesets,
            year_month_day{schedule_cost_horizon.first},
            year_month_day{schedule_cost_horizon.last});
        std::vector<calendar_date_row> rows;
        for (const auto& holiday : holidays)
            rows.push_back({holiday.calendar_index, holiday.date});
        const auto set =
            business_day_calendar_set::from_rows(rows, 1, {rulesets.front().weekend_mask});
        return std::vector{business_day_mask::from_calendar(set, 0, schedule_cost_horizon)};
    }();
    return masks;
}

/// The time each stage of one run took, and what the run produced.
struct schedule_cost_run final {
    nanoseconds generate{};
    nanoseconds adjust{};
    nanoseconds contract{};
    nanoseconds fixings{};
    std::size_t dates{};
    std::size_t fixing_dates{};
    std::size_t allocations{};
};

/**
 * A batch of floating swap legs of ten years with a quarterly period, and the
 * columns its dates are written to. The effective dates are spread over a
 * year, so that the legs roll on different days.
 */
class schedule_cost_batch final {
public:
    explicit schedule_cost_batch(std::size_t legs)
        : effective_(legs)
        , termination_(legs)
        , stub_(legs, no_date)
        , tenor_(legs, date_period{period_unit::month, 3})
        , rule_(legs, date_generation_rule::forward)
        , flags_(std::make_unique<bool[]>(legs))
        , convention_(legs, business_day_convention::modified_following)
        , calendar_(legs, 0)
        , observation_(legs, fixing_observation::per_period)
        , lag_days_(legs, 2)
        , fixing_convention_(legs, business_day_convention::preceding)
        , ends_(legs)
        , fixing_ends_(legs) {
        const sys_days first{year{2025} / January / 15};
        for (std::size_t leg = 0; leg < legs; ++leg) {
            effective_[leg] = first + days{static_cast<int>(leg % 365)};
            termination_[leg] = sys_days{year_month_day{effective_[leg]} + years{10}};
        }
        const auto bound = schedule_date_bound(rules());
        dates_.resize(bound);
        regular_ = std::make_unique<bool[]>(bound);
        fixing_dates_.resize(bound);
    }

    [[nodiscard]] std::size_t legs() const noexcept {
        return effective_.size();
    }

    /// The bytes of the output columns that one leg takes.
    [[nodiscard]] double output_bytes_per_leg(const schedule_cost_run& run) const noexcept {
        const auto bytes = run.dates * (sizeof(sys_days) + sizeof(bool)) +
                           run.fixing_dates * sizeof(sys_days) + 2 * legs() * sizeof(std::size_t);
        return static_cast<double>(bytes) / static_cast<double>(legs());
    }

    /// Runs the four stages once over the batch.
    [[nodiscard]] schedule_cost_run run() {
        const auto& calendars = schedule_cost_calendars();
        const auto legs = rules();
        const schedule_adjustment_columns adjustments{convention_, convention_, calendar_};
        const std::span<bool> regular{regular_.get(), dates_.size()};
        schedule_cost_run result;

        const auto allocations_before = schedule_cost_allocations;
        auto stage_start = steady_clock::now();
        const auto lap = [&stage_start] {
            const auto now = steady_clock::now();
            const auto taken = duration_cast<nanoseconds>(now - stage_start);
            stage_start = now;
            return taken;
        };

        const auto generated = generate_schedule_dates(
            legs, adjustments, calendars, dates_.begin(), regular.begin(), ends_.begin());
        result.generate = lap();

        adjust_schedule_dates(
            legs, adjustments, calendars, std::span{dates_}.first(generated.date_count), ends_);
        result.adjust = lap();

        result.dates = contract_schedule_dates(std::span{dates_}.first(generated.date_count),
                                               regular.first(generated.date_count),
                                               ends_);
        result.contract = lap();

        const fixing_rule_columns fixing_rules{observation_,
                                               lag_days_,
                                               fixing_convention_,
                                               std::span<const bool>{flags_.get(), this->legs()},
                                               calendar_};
        const auto fixings =
            derive_fixing_dates(std::span<const sys_days>{dates_}.first(result.dates),
                                ends_,
                                fixing_rules,
                                calendars,
                                fixing_dates_.data(),
                                fixing_ends_.data());
        result.fixings = lap();
        result.fixing_dates = fixings.date_count;
        result.allocations = schedule_cost_allocations - allocations_before;
        return result;
    }

private:
    [[nodiscard]] schedule_rule_columns rules() const {
        return {effective_,
                termination_,
                tenor_,
                rule_,
                std::span<const bool>{flags_.get(), effective_.size()},
                stub_,
                stub_};
    }

    std::vector<sys_days> effective_, termination_, stub_;
    std::vector<date_period> tenor_;
    std::vector<date_generation_rule> rule_;
    /// All false: no leg keeps the end of month, and none fixes in arrears.
    std::unique_ptr<bool[]> flags_;
    std::vector<business_day_convention> convention_;
    std::vector<std::uint32_t> calendar_;
    std::vector<fixing_observation> observation_;
    std::vector<int> lag_days_;
    std::vector<business_day_convention> fixing_convention_;
    std::vector<sys_days> dates_, fixing_dates_;
    std::unique_ptr<bool[]> regular_;
    std::vector<std::size_t> ends_, fixing_ends_;
};

/// The fastest of several runs, stage by stage: the least disturbed by the
/// machine. The allocations are the most of any run, so that one run which
/// allocates is not hidden.
schedule_cost_run schedule_cost_best_of(schedule_cost_batch& batch, int runs) {
    auto best = batch.run();
    for (int i = 1; i < runs; ++i) {
        const auto next = batch.run();
        best.generate = std::min(best.generate, next.generate);
        best.adjust = std::min(best.adjust, next.adjust);
        best.contract = std::min(best.contract, next.contract);
        best.fixings = std::min(best.fixings, next.fixings);
        best.allocations = std::max(best.allocations, next.allocations);
    }
    return best;
}

constexpr std::size_t schedule_cost_legs = 10'000;

#if !defined(NDEBUG) || defined(__SANITIZE_ADDRESS__) || defined(__SANITIZE_THREAD__)
constexpr bool schedule_cost_is_optimised = false;
#elif defined(__has_feature)
#    if __has_feature(address_sanitizer) || __has_feature(thread_sanitizer) || \
        __has_feature(memory_sanitizer)
constexpr bool schedule_cost_is_optimised = false;
#    else
constexpr bool schedule_cost_is_optimised = true;
#    endif
#else
constexpr bool schedule_cost_is_optimised = true;
#endif

}

TEST_CASE("the stages of the schedule engine are measured over a batch of legs",
          "[.benchmark][schedule]") {
    schedule_cost_batch batch(schedule_cost_legs);
    const auto best = schedule_cost_best_of(batch, 9);

    const auto report = [&](const char* stage, nanoseconds taken) {
        const auto per_leg = static_cast<double>(taken.count()) / static_cast<double>(batch.legs());
        std::cout << "schedule engine: " << stage << ": " << per_leg << " ns a leg, "
                  << 1e9 / per_leg << " legs a second\n";
    };
    report("generate", best.generate);
    report("adjust", best.adjust);
    report("contract", best.contract);
    report("fixing dates", best.fixings);
    report("all stages", best.generate + best.adjust + best.contract + best.fixings);
    std::cout << "schedule engine: " << batch.legs() << " legs, " << best.dates
              << " schedule dates, " << best.fixing_dates << " fixing dates, "
              << batch.output_bytes_per_leg(best) << " bytes of output a leg, " << best.allocations
              << " allocations\n";

    CHECK(best.dates == batch.legs() * 41);
    CHECK(best.fixing_dates == batch.legs() * 40);
}

TEST_CASE("the schedule engine allocates nothing for a batch of legs", "[schedule][cost]") {
    // The count is live: the columns of a batch are allocated.
    const auto before = schedule_cost_allocations;
    schedule_cost_batch small(1'000);
    REQUIRE(schedule_cost_allocations > before);
    schedule_cost_batch large(schedule_cost_legs);
    // The calendars are built by the first call.
    (void)schedule_cost_calendars();

    CHECK(small.run().allocations == 0);
    CHECK(large.run().allocations == 0);
}

/*
 * The bounds are fifty times the cost measured on the release preset: 860 ns
 * a leg to generate, 320 ns to adjust, 21 ns to contract and 400 ns to derive
 * the fixing dates, for a leg of 41 dates. The margin is that wide because
 * the suite runs beside other work on the machine. It is narrow enough for
 * its purpose: a read, a lock or a search of a calendar for each leg costs
 * more than these bounds. A build that is not optimised, or that runs under a
 * sanitizer, has another cost, which was not measured, so the case is
 * skipped there.
 */
TEST_CASE("each stage of the schedule engine stays within its cost for a leg", "[schedule][cost]") {
    if (!schedule_cost_is_optimised)
        SKIP("the bounds were measured on an optimised build with no sanitizer");

    schedule_cost_batch batch(2'000);
    const auto best = schedule_cost_best_of(batch, 5);
    const auto per_leg = [&](nanoseconds taken) {
        return static_cast<double>(taken.count()) / static_cast<double>(batch.legs());
    };

    CHECK(per_leg(best.generate) < 43'000.0);
    CHECK(per_leg(best.adjust) < 16'000.0);
    CHECK(per_leg(best.contract) < 1'100.0);
    CHECK(per_leg(best.fixings) < 20'000.0);
}
