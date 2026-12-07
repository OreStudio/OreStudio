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
#include "ores.analytics.quant/domain/calendar_ruleset.hpp"
#include "ores.analytics.quant/service/calendar_rule_engine.hpp"
#include "ores.analytics.quant/service/quantlib_calendar_rulesets.hpp"
#include "test_helpers.hpp"
#include <algorithm>
#include <catch2/catch_test_macros.hpp>
#include <vector>

using namespace std::chrono;
using ores::analytics::quant::domain::calendar_ruleset;
using ores::analytics::quant::domain::instantiated_holiday;
using ores::analytics::quant::service::calendar_rule_engine;
using ores::analytics::quant::service::quantlib_calendar_rulesets;


TEST_CASE("WeekendsOnly has no holidays at all, over any range", "[quantlib_calendar_rulesets]") {
    const std::vector<calendar_ruleset> calendars = {quantlib_calendar_rulesets::weekends_only()};
    const auto holidays = calendar_rule_engine::instantiate_holidays_batch(
        calendars, year{2000} / January / 1, year{2030} / December / 31);
    CHECK(dates_for(0, holidays).empty());
}

TEST_CASE("US Settlement holiday list 2004-2005 matches QuantLib's testUSSettlement dataset",
          "[quantlib_calendar_rulesets][united_states]") {
    const std::vector<calendar_ruleset> calendars = {
        quantlib_calendar_rulesets::united_states_settlement()};
    const auto holidays = calendar_rule_engine::instantiate_holidays_batch(
        calendars, year{2004} / January / 1, year{2005} / December / 31);
    const auto actual = dates_for(0, holidays);

    const std::vector<year_month_day> expected = {
        year{2004} / January / 1,   year{2004} / January / 19,  year{2004} / February / 16,
        year{2004} / May / 31,      year{2004} / July / 5,      year{2004} / September / 6,
        year{2004} / October / 11,  year{2004} / November / 11, year{2004} / November / 25,
        year{2004} / December / 24,

        year{2004} / December / 31, year{2005} / January / 17,  year{2005} / February / 21,
        year{2005} / May / 30,      year{2005} / July / 4,      year{2005} / September / 5,
        year{2005} / October / 10,  year{2005} / November / 11, year{2005} / November / 24,
        year{2005} / December / 26,
    };

    REQUIRE(actual.size() == expected.size());
    CHECK(actual == expected);
}

TEST_CASE("US Settlement holiday list 1961 (pre-Uniform Monday Holiday Act) matches QuantLib",
          "[quantlib_calendar_rulesets][united_states]") {
    const std::vector<calendar_ruleset> calendars = {
        quantlib_calendar_rulesets::united_states_settlement()};
    const auto holidays = calendar_rule_engine::instantiate_holidays_batch(
        calendars, year{1961} / January / 1, year{1961} / December / 31);
    const auto actual = dates_for(0, holidays);

    const std::vector<year_month_day> expected = {
        year{1961} / January / 2,
        year{1961} / February / 22,
        year{1961} / May / 30,
        year{1961} / July / 4,
        year{1961} / September / 4,
        year{1961} / November / 10,
        year{1961} / November / 23,
        year{1961} / December / 25,
    };

    REQUIRE(actual.size() == expected.size());
    CHECK(actual == expected);
}

namespace {

/// Every weekday the United States government bond calendar closes on from
/// 2020 to 2060, as year, month and day in one number. The list is the one
/// QuantLib itself generates: the rows of UnitedStates.GovernmentBond in
/// projects/ores.sql/populate/refdata/refdata_calendar_exceptions_seed_populate.sql,
/// which projects/ores.ore/scripts/quantlib_calendars/generate.sh writes.
constexpr int government_bond_closings[] = {
    20200101, 20200120, 20200217, 20200410, 20200525, 20200703, 20200907, 20201012, 20201111,
    20201126, 20201225, 20210101, 20210118, 20210215, 20210531, 20210705, 20210906, 20211011,
    20211111, 20211125, 20211224, 20220117, 20220221, 20220415, 20220530, 20220620, 20220704,
    20220905, 20221010, 20221111, 20221124, 20221226, 20230102, 20230116, 20230220, 20230529,
    20230619, 20230704, 20230904, 20231009, 20231123, 20231225, 20240101, 20240115, 20240219,
    20240329, 20240527, 20240619, 20240704, 20240902, 20241014, 20241111, 20241128, 20241225,
    20250101, 20250120, 20250217, 20250418, 20250526, 20250619, 20250704, 20250901, 20251013,
    20251111, 20251127, 20251225, 20260101, 20260119, 20260216, 20260525, 20260619, 20260703,
    20260907, 20261012, 20261111, 20261126, 20261225, 20270101, 20270118, 20270215, 20270326,
    20270531, 20270618, 20270705, 20270906, 20271011, 20271111, 20271125, 20271224, 20280117,
    20280221, 20280414, 20280529, 20280619, 20280704, 20280904, 20281009, 20281123, 20281225,
    20290101, 20290115, 20290219, 20290330, 20290528, 20290619, 20290704, 20290903, 20291008,
    20291112, 20291122, 20291225, 20300101, 20300121, 20300218, 20300419, 20300527, 20300619,
    20300704, 20300902, 20301014, 20301111, 20301128, 20301225, 20310101, 20310120, 20310217,
    20310411, 20310526, 20310619, 20310704, 20310901, 20311013, 20311111, 20311127, 20311225,
    20320101, 20320119, 20320216, 20320326, 20320531, 20320618, 20320705, 20320906, 20321011,
    20321111, 20321125, 20321224, 20330117, 20330221, 20330415, 20330530, 20330620, 20330704,
    20330905, 20331010, 20331111, 20331124, 20331226, 20340102, 20340116, 20340220, 20340529,
    20340619, 20340704, 20340904, 20341009, 20341123, 20341225, 20350101, 20350115, 20350219,
    20350323, 20350528, 20350619, 20350704, 20350903, 20351008, 20351112, 20351122, 20351225,
    20360101, 20360121, 20360218, 20360411, 20360526, 20360619, 20360704, 20360901, 20361013,
    20361111, 20361127, 20361225, 20370101, 20370119, 20370216, 20370525, 20370619, 20370703,
    20370907, 20371012, 20371111, 20371126, 20371225, 20380101, 20380118, 20380215, 20380423,
    20380531, 20380618, 20380705, 20380906, 20381011, 20381111, 20381125, 20381224, 20390117,
    20390221, 20390408, 20390530, 20390620, 20390704, 20390905, 20391010, 20391111, 20391124,
    20391226, 20400102, 20400116, 20400220, 20400330, 20400528, 20400619, 20400704, 20400903,
    20401008, 20401112, 20401122, 20401225, 20410101, 20410121, 20410218, 20410419, 20410527,
    20410619, 20410704, 20410902, 20411014, 20411111, 20411128, 20411225, 20420101, 20420120,
    20420217, 20420526, 20420619, 20420704, 20420901, 20421013, 20421111, 20421127, 20421225,
    20430101, 20430119, 20430216, 20430327, 20430525, 20430619, 20430703, 20430907, 20431012,
    20431111, 20431126, 20431225, 20440101, 20440118, 20440215, 20440415, 20440530, 20440620,
    20440704, 20440905, 20441010, 20441111, 20441124, 20441226, 20450102, 20450116, 20450220,
    20450529, 20450619, 20450704, 20450904, 20451009, 20451123, 20451225, 20460101, 20460115,
    20460219, 20460323, 20460528, 20460619, 20460704, 20460903, 20461008, 20461112, 20461122,
    20461225, 20470101, 20470121, 20470218, 20470412, 20470527, 20470619, 20470704, 20470902,
    20471014, 20471111, 20471128, 20471225, 20480101, 20480120, 20480217, 20480525, 20480619,
    20480703, 20480907, 20481012, 20481111, 20481126, 20481225, 20490101, 20490118, 20490215,
    20490416, 20490531, 20490618, 20490705, 20490906, 20491011, 20491111, 20491125, 20491224,
    20500117, 20500221, 20500408, 20500530, 20500620, 20500704, 20500905, 20501010, 20501111,
    20501124, 20501226, 20510102, 20510116, 20510220, 20510331, 20510529, 20510619, 20510704,
    20510904, 20511009, 20511123, 20511225, 20520101, 20520115, 20520219, 20520419, 20520527,
    20520619, 20520704, 20520902, 20521014, 20521111, 20521128, 20521225, 20530101, 20530120,
    20530217, 20530526, 20530619, 20530704, 20530901, 20531013, 20531111, 20531127, 20531225,
    20540101, 20540119, 20540216, 20540327, 20540525, 20540619, 20540703, 20540907, 20541012,
    20541111, 20541126, 20541225, 20550101, 20550118, 20550215, 20550416, 20550531, 20550618,
    20550705, 20550906, 20551011, 20551111, 20551125, 20551224, 20560117, 20560221, 20560331,
    20560529, 20560619, 20560704, 20560904, 20561009, 20561123, 20561225, 20570101, 20570115,
    20570219, 20570420, 20570528, 20570619, 20570704, 20570903, 20571008, 20571112, 20571122,
    20571225, 20580101, 20580121, 20580218, 20580412, 20580527, 20580619, 20580704, 20580902,
    20581014, 20581111, 20581128, 20581225, 20590101, 20590120, 20590217, 20590328, 20590526,
    20590619, 20590704, 20590901, 20591013, 20591111, 20591127, 20591225, 20600101, 20600119,
    20600216, 20600416, 20600531, 20600618, 20600705, 20600906, 20601011, 20601111, 20601125,
    20601224,
};

} // namespace

TEST_CASE("US government bond holidays 2020-2060 match the list QuantLib generates",
          "[quantlib_calendar_rulesets][united_states]") {
    const std::vector<calendar_ruleset> calendars = {
        quantlib_calendar_rulesets::united_states_government_bond()};
    const auto holidays = calendar_rule_engine::instantiate_holidays_batch(
        calendars, year{2020} / January / 1, year{2060} / December / 31);
    const auto actual = dates_for(0, holidays);

    std::vector<year_month_day> expected;
    for (const int closing : government_bond_closings) {
        expected.push_back(year{closing / 10000} /
                           month{static_cast<unsigned>(closing / 100 % 100)} /
                           day{static_cast<unsigned>(closing % 100)});
    }

    REQUIRE(actual.size() == expected.size());
    CHECK(actual == expected);
}

TEST_CASE("US government bond closes on Good Friday except in a payrolls week since 1996",
          "[quantlib_calendar_rulesets][united_states]") {
    const std::vector<calendar_ruleset> calendars = {
        quantlib_calendar_rulesets::united_states_government_bond()};
    const auto holidays = calendar_rule_engine::instantiate_holidays_batch(
        calendars, year{1994} / January / 1, year{1997} / December / 31);
    const auto actual = dates_for(0, holidays);
    const auto closed = [&](year_month_day d) {
        return std::ranges::find(actual, d) != actual.end();
    };

    // 1 April 1994 is in the first week of April and before the rule.
    CHECK(closed(year{1994} / April / 1));
    CHECK(closed(year{1995} / April / 14));
    // 5 April 1996 is the first Good Friday the rule keeps open.
    CHECK_FALSE(closed(year{1996} / April / 5));
    CHECK(closed(year{1997} / March / 28));
}
