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
#include "ores.analytics.quant/service/business_day_adjustment.hpp"
#include "ores.analytics.quant/service/calendar_arithmetic.hpp"
#include "ores.analytics.quant/service/calendar_rule_engine.hpp"
#include "ores.analytics.quant/service/quantlib_calendar_rulesets.hpp"
#include <array>
#include <catch2/catch_test_macros.hpp>
#include <iterator>
#include <list>
#include <vector>

namespace {

using ores::analytics::quant::domain::business_day_calendar_set;
using ores::analytics::quant::domain::business_day_convention;
using ores::analytics::quant::domain::business_day_mask;
using ores::analytics::quant::domain::calendar_date_row;
using ores::analytics::quant::domain::calendar_ruleset;
using ores::analytics::quant::domain::date_horizon;
using ores::analytics::quant::domain::horizon_exceeded;
using ores::analytics::quant::service::adjust;
using ores::analytics::quant::service::calendar_arithmetic;
using ores::analytics::quant::service::calendar_rule_engine;
using ores::analytics::quant::service::quantlib_calendar_rulesets;

using namespace std::chrono;

constexpr std::size_t target_mask_index = 0;
constexpr std::size_t united_states_mask_index = 1;
constexpr std::size_t south_africa_mask_index = 2;

constexpr std::array conventions = {
    business_day_convention::unadjusted,
    business_day_convention::following,
    business_day_convention::modified_following,
    business_day_convention::preceding,
    business_day_convention::modified_preceding,
    business_day_convention::nearest,
    business_day_convention::half_month_modified_following,
};

/// TARGET, United States settlement and South Africa, with the holidays of
/// 2013 to 2028: the three calendars this component transcribes from QuantLib
/// that close on something other than weekends.
business_day_calendar_set three_quantlib_calendars() {
    const std::vector<calendar_ruleset> rulesets = {
        quantlib_calendar_rulesets::target(),
        quantlib_calendar_rulesets::united_states_settlement(),
        quantlib_calendar_rulesets::south_africa(),
    };
    const auto holidays = calendar_rule_engine::instantiate_holidays_batch(
        rulesets, year{2013} / January / 1, year{2028} / December / 31);

    std::vector<calendar_date_row> rows;
    rows.reserve(holidays.size());
    for (const auto& holiday : holidays)
        rows.push_back({holiday.calendar_index, holiday.date});

    std::vector<std::bitset<7>> weekend_masks;
    for (const auto& ruleset : rulesets)
        weekend_masks.push_back(ruleset.weekend_mask);

    return business_day_calendar_set::from_rows(rows, rulesets.size(), std::move(weekend_masks));
}

constexpr date_horizon whole{sys_days{year{2013} / January / 1},
                             sys_days{year{2028} / December / 31}};

/// The days a roll cannot carry out of @c whole: every date at least a month
/// inside it.
constexpr date_horizon inner{sys_days{year{2014} / January / 1},
                             sys_days{year{2027} / December / 31}};

std::vector<sys_days> every_day_of(date_horizon horizon) {
    std::vector<sys_days> result;
    result.reserve(horizon.day_count());
    for (auto d = horizon.first; d <= horizon.last; d += days{1})
        result.push_back(d);
    return result;
}

} // namespace

TEST_CASE("a mask answers every day of its horizon as the calendar set does",
          "[business_day_mask]") {
    const auto calendars = three_quantlib_calendars();

    for (const auto index :
         {target_mask_index, united_states_mask_index, south_africa_mask_index}) {
        const auto mask = business_day_mask::from_calendar(calendars, index, whole);
        std::size_t disagreements = 0;
        for (const auto d : every_day_of(whole)) {
            if (mask.is_business_day(d) != calendars.is_business_day(index, year_month_day{d}))
                ++disagreements;
        }
        CHECK(disagreements == 0);
    }
}

TEST_CASE("a mask holds one bit per day and no bit past its last day", "[business_day_mask]") {
    const auto calendars = three_quantlib_calendars();
    const date_horizon ten_days{sys_days{year{2026} / January / 1},
                                sys_days{year{2026} / January / 10}};

    const auto mask = business_day_mask::from_calendar(calendars, target_mask_index, ten_days);

    REQUIRE(mask.words().size() == 1);
    // Thursday 1 January is a TARGET holiday; the 3rd, 4th and 10th are a
    // weekend. The business days are the 2nd and the 5th to the 9th.
    CHECK(mask.words()[0] == 0b0111110010U);
}

TEST_CASE("the scans agree with a day-by-day walk where a horizon ends on a word boundary",
          "[business_day_mask]") {
    const auto calendars = three_quantlib_calendars();
    const auto first = sys_days{year{2026} / March / 1};

    // 64 days fill one word exactly, 65 put one day alone in a second word,
    // and 128 fill two.
    for (const auto day_count : {64, 65, 128}) {
        const date_horizon horizon{first, first + days{day_count - 1}};
        const auto mask = business_day_mask::from_calendar(calendars, target_mask_index, horizon);
        REQUIRE(mask.words().size() == static_cast<std::size_t>((day_count + 63) / 64));

        const auto open = [&](sys_days d) {
            return calendars.is_business_day(target_mask_index, year_month_day{d});
        };
        std::size_t disagreements = 0;
        for (const auto d : every_day_of(horizon)) {
            auto forwards = d;
            while (forwards <= horizon.last && !open(forwards))
                forwards += days{1};
            auto backwards = d;
            while (backwards >= horizon.first && !open(backwards))
                backwards -= days{1};

            if (forwards > horizon.last) {
                CHECK_THROWS_AS(mask.next_business_day(d), horizon_exceeded);
            } else if (mask.next_business_day(d) != forwards) {
                ++disagreements;
            }
            if (backwards < horizon.first) {
                CHECK_THROWS_AS(mask.previous_business_day(d), horizon_exceeded);
            } else if (mask.previous_business_day(d) != backwards) {
                ++disagreements;
            }
        }
        CHECK(disagreements == 0);
    }
}

TEST_CASE("a joint calendar is open only where every member is open", "[business_day_mask]") {
    const auto calendars = three_quantlib_calendars();
    const std::array members = {
        business_day_mask::from_calendar(calendars, target_mask_index, whole),
        business_day_mask::from_calendar(calendars, united_states_mask_index, whole),
    };

    const auto joint = business_day_mask::joint(members);

    std::size_t disagreements = 0;
    for (const auto d : every_day_of(whole)) {
        const bool both = calendars.is_business_day(target_mask_index, year_month_day{d}) &&
                          calendars.is_business_day(united_states_mask_index, year_month_day{d});
        if (joint.is_business_day(d) != both)
            ++disagreements;
    }
    CHECK(disagreements == 0);

    // Thanksgiving closes New York and not TARGET; 1 May closes TARGET and
    // not New York. The joint calendar closes on both.
    CHECK_FALSE(joint.is_business_day(sys_days{year{2026} / November / 26}));
    CHECK_FALSE(joint.is_business_day(sys_days{year{2026} / May / 1}));
}

TEST_CASE("a joint calendar refuses members of different horizons", "[business_day_mask]") {
    const auto calendars = three_quantlib_calendars();
    const std::array members = {
        business_day_mask::from_calendar(calendars, target_mask_index, whole),
        business_day_mask::from_calendar(calendars, united_states_mask_index, inner),
    };

    CHECK_THROWS_AS(business_day_mask::joint(members), std::invalid_argument);
    CHECK_THROWS_AS(business_day_mask::joint({}), std::invalid_argument);
}

TEST_CASE("a mask rebuilt from its words answers as the mask they came from",
          "[business_day_mask]") {
    const auto calendars = three_quantlib_calendars();
    const auto mask = business_day_mask::from_calendar(calendars, target_mask_index, whole);
    const std::vector<std::uint64_t> words(mask.words().begin(), mask.words().end());

    const auto rebuilt = business_day_mask::from_words(whole, words);

    CHECK(rebuilt.horizon() == whole);
    std::size_t disagreements = 0;
    for (const auto d : every_day_of(whole)) {
        if (rebuilt.is_business_day(d) != mask.is_business_day(d))
            ++disagreements;
    }
    CHECK(disagreements == 0);
    const auto christmas = sys_days{year{2026} / December / 25};
    CHECK(rebuilt.next_business_day(christmas) == mask.next_business_day(christmas));
}

TEST_CASE("a mask refuses words that do not fit its horizon", "[business_day_mask]") {
    const auto calendars = three_quantlib_calendars();
    const auto mask = business_day_mask::from_calendar(calendars, target_mask_index, whole);
    const std::vector<std::uint64_t> words(mask.words().begin(), mask.words().end());

    auto short_by_one = words;
    short_by_one.pop_back();
    CHECK_THROWS_AS(business_day_mask::from_words(whole, short_by_one), std::invalid_argument);

    auto long_by_one = words;
    long_by_one.push_back(0);
    CHECK_THROWS_AS(business_day_mask::from_words(whole, long_by_one), std::invalid_argument);

    // Ten days fill ten bits of one word; the eleventh bit is past the horizon.
    const date_horizon ten_days{whole.first, whole.first + days{9}};
    CHECK_NOTHROW(business_day_mask::from_words(ten_days, {0x3FF}));
    CHECK_THROWS_AS(business_day_mask::from_words(ten_days, {0x7FF}), std::invalid_argument);

    const date_horizon backwards{whole.last, whole.first};
    CHECK_THROWS_AS(business_day_mask::from_words(backwards, words), std::invalid_argument);
}

TEST_CASE("a batch adjusted against a mask matches the single-date arithmetic for every "
          "convention",
          "[business_day_mask][adjust]") {
    const auto calendars = three_quantlib_calendars();
    const auto dates = every_day_of(inner);

    for (const auto index :
         {target_mask_index, united_states_mask_index, south_africa_mask_index}) {
        const auto mask = business_day_mask::from_calendar(calendars, index, whole);
        for (const auto convention : conventions) {
            std::vector<sys_days> adjusted(dates.size());
            const auto [in, out] = adjust(dates, adjusted.begin(), convention, mask);
            REQUIRE(in == dates.end());
            REQUIRE(out == adjusted.end());

            std::size_t disagreements = 0;
            for (std::size_t i = 0; i < dates.size(); ++i) {
                const auto expected = calendar_arithmetic::adjust(
                    year_month_day{dates[i]}, convention, index, calendars);
                if (year_month_day{adjusted[i]} != expected)
                    ++disagreements;
            }
            CHECK(disagreements == 0);
        }
    }
}

TEST_CASE("a modified roll that would leave the month turns back", "[business_day_mask][adjust]") {
    const auto calendars = three_quantlib_calendars();
    const auto mask = business_day_mask::from_calendar(calendars, target_mask_index, whole);
    const std::array dates = {sys_days{year{2026} / January / 31},
                              sys_days{year{2026} / February / 1}};
    std::array<sys_days, 2> out{};

    // Saturday 31 January and Sunday 1 February 2026.
    adjust(dates, out.begin(), business_day_convention::following, mask);
    CHECK(year_month_day{out[0]} == year{2026} / February / 2);
    CHECK(year_month_day{out[1]} == year{2026} / February / 2);

    adjust(dates, out.begin(), business_day_convention::modified_following, mask);
    CHECK(year_month_day{out[0]} == year{2026} / January / 30);
    CHECK(year_month_day{out[1]} == year{2026} / February / 2);

    adjust(dates, out.begin(), business_day_convention::preceding, mask);
    CHECK(year_month_day{out[0]} == year{2026} / January / 30);
    CHECK(year_month_day{out[1]} == year{2026} / January / 30);

    adjust(dates, out.begin(), business_day_convention::modified_preceding, mask);
    CHECK(year_month_day{out[0]} == year{2026} / January / 30);
    CHECK(year_month_day{out[1]} == year{2026} / February / 2);
}

TEST_CASE("adjust reads any input range and writes through any output iterator",
          "[business_day_mask][adjust]") {
    const auto calendars = three_quantlib_calendars();
    const auto mask = business_day_mask::from_calendar(calendars, target_mask_index, whole);
    const std::list<sys_days> dates = {sys_days{year{2026} / January / 31},
                                       sys_days{year{2026} / February / 3}};
    std::vector<sys_days> out;

    adjust(dates, std::back_inserter(out), business_day_convention::following, mask);

    REQUIRE(out.size() == 2);
    CHECK(year_month_day{out[0]} == year{2026} / February / 2);
    CHECK(year_month_day{out[1]} == year{2026} / February / 3);
}

TEST_CASE("a date outside the horizon is refused and the horizon is named",
          "[business_day_mask][adjust]") {
    const auto calendars = three_quantlib_calendars();
    // Monday 5 to Friday 9 January 2026.
    const date_horizon week{sys_days{year{2026} / January / 5}, sys_days{year{2026} / January / 9}};
    const auto mask = business_day_mask::from_calendar(calendars, target_mask_index, week);
    std::array<sys_days, 1> out{};

    const std::array outside = {sys_days{year{2026} / January / 12}};
    try {
        adjust(outside, out.begin(), business_day_convention::following, mask);
        FAIL("a date past the horizon was adjusted");
    } catch (const horizon_exceeded& e) {
        CHECK(e.date() == outside[0]);
        CHECK(e.horizon() == week);
        CHECK(std::string{e.what()} ==
              "The date 2026-01-12 is outside the calendar horizon 2026-01-05 to 2026-01-09");
    }

    CHECK_THROWS_AS(mask.is_business_day(sys_days{year{2026} / January / 4}), horizon_exceeded);
}

TEST_CASE("a roll that would leave the horizon is refused, not truncated",
          "[business_day_mask][adjust]") {
    const auto calendars = three_quantlib_calendars();
    // Monday 5 to Saturday 10 January 2026: the last day is not a business
    // day and the next one is past the horizon.
    const date_horizon ends_on_saturday{sys_days{year{2026} / January / 5},
                                        sys_days{year{2026} / January / 10}};
    const auto mask =
        business_day_mask::from_calendar(calendars, target_mask_index, ends_on_saturday);
    const std::array saturday = {sys_days{year{2026} / January / 10}};
    std::array<sys_days, 1> out{};

    CHECK_THROWS_AS(adjust(saturday, out.begin(), business_day_convention::following, mask),
                    horizon_exceeded);

    adjust(saturday, out.begin(), business_day_convention::preceding, mask);
    CHECK(year_month_day{out[0]} == year{2026} / January / 9);
}

TEST_CASE("a mask refuses a calendar the set does not hold and a horizon that ends before it "
          "starts",
          "[business_day_mask]") {
    const auto calendars = three_quantlib_calendars();

    CHECK_THROWS_AS(business_day_mask::from_calendar(calendars, 3, whole), std::out_of_range);
    CHECK_THROWS_AS(
        business_day_mask::from_calendar(calendars, target_mask_index, {whole.last, whole.first}),
        std::invalid_argument);
}
