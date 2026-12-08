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
#include "ores.platform/filesystem/file.hpp"
#include "ores.testing/project_root.hpp"
#include "ores.trading.core/service/schedule_rule_mapping.hpp"
#include <boost/json.hpp>
#include <array>
#include <bitset>
#include <catch2/catch_test_macros.hpp>
#include <map>
#include <memory>
#include <string>
#include <vector>

namespace {

using ores::analytics::quant::domain::business_day_calendar_set;
using ores::analytics::quant::domain::business_day_convention;
using ores::analytics::quant::domain::business_day_mask;
using ores::analytics::quant::domain::calendar_date_row;
using ores::analytics::quant::domain::date_generation_rule;
using ores::analytics::quant::domain::date_horizon;
using ores::analytics::quant::domain::date_period;
using ores::analytics::quant::domain::period_unit;
using ores::analytics::quant::service::construct_schedules;
using ores::analytics::quant::service::no_date;
using ores::analytics::quant::service::schedule_date_bound;
using ores::trading::domain::instrument_schedule;
using ores::trading::service::map_schedule_rules;
using ores::trading::service::null_calendar_code;
using ores::trading::service::parse_ore_bool;
using ores::trading::service::parse_ore_business_day_convention;
using ores::trading::service::parse_ore_date_generation_rule;
using ores::trading::service::parse_ore_period;
using namespace std::chrono;

/// A schedule that states a rule and the three values no rule can lack.
instrument_schedule
schedule_rule_row(year_month_day start, year_month_day end, const std::string& tenor) {
    instrument_schedule row;
    row.schedule_kind = "rules";
    row.start_date = start;
    row.end_date = end;
    row.tenor = tenor;
    return row;
}

instrument_schedule schedule_rule_semi_annual_row() {
    return schedule_rule_row(year{2026} / January / 15, year{2028} / January / 15, "6M");
}

/// The one refusal of a batch of one schedule.
std::string schedule_rule_refusal_of(const instrument_schedule& row) {
    const std::array rows{row};
    const auto batch = map_schedule_rules(rows);
    REQUIRE(batch.size() == 0);
    REQUIRE(batch.refusals.size() == 1);
    CHECK(batch.refusals.front().row == 0);
    return batch.refusals.front().reason;
}

/// One family of the renderings ORE accepts: each canonical form, and every
/// rendering that means it.
using schedule_rule_family = std::map<std::string, std::vector<std::string>>;

/// A family as the repository states it once, in ore_renderings.json.
schedule_rule_family schedule_rule_family_of(const std::string& name) {
    const auto path =
        ores::testing::project_root::resolve("projects/ores.sql/utility/ore_renderings.json");
    const auto text = ores::platform::filesystem::file::read_content(path);
    const auto document = boost::json::parse(text);

    schedule_rule_family family;
    for (const auto& [form, renderings] : document.at("tables").at(name).as_object()) {
        auto& texts = family[std::string{form}];
        for (const auto& rendering : renderings.as_array())
            texts.emplace_back(rendering.as_string());
    }
    return family;
}

bool schedule_rule_names(const std::string& reason, const std::string& text) {
    return reason.find(text) != std::string::npos;
}

} // namespace

TEST_CASE("schedule_rule_convention_reads_every_spelling_of_ore", "[service]") {
    using enum business_day_convention;
    const std::vector<std::pair<std::string, business_day_convention>> spellings = {
        {"F", following},
        {"Following", following},
        {"FOLLOWING", following},
        {"MF", modified_following},
        {"ModifiedFollowing", modified_following},
        {"Modified Following", modified_following},
        {"MODIFIEDF", modified_following},
        {"MODFOLLOWING", modified_following},
        {"P", preceding},
        {"Preceding", preceding},
        {"PRECEDING", preceding},
        {"MP", modified_preceding},
        {"ModifiedPreceding", modified_preceding},
        {"Modified Preceding", modified_preceding},
        {"MODIFIEDP", modified_preceding},
        {"U", unadjusted},
        {"Unadjusted", unadjusted},
        {"INDIFF", unadjusted},
        {"NONE", unadjusted},
        {"NotApplicable", unadjusted},
        {"HalfMonthModifiedFollowing", half_month_modified_following},
        {"HMMF", half_month_modified_following},
        {"Half Month Modified Following", half_month_modified_following},
        {"HALFMONTHMF", half_month_modified_following},
        {"HalfMonthMF", half_month_modified_following},
        {"NEAREST", nearest},
    };
    for (const auto& [text, convention] : spellings) {
        INFO(text);
        CHECK(parse_ore_business_day_convention(text) == convention);
    }
    CHECK_FALSE(parse_ore_business_day_convention("following"));
    CHECK_FALSE(parse_ore_business_day_convention(""));
}

TEST_CASE("schedule_rule_convention_reads_every_rendering_the_repository_states", "[service]") {
    using enum business_day_convention;
    const std::map<std::string, business_day_convention> canonical = {
        {"Following", following},
        {"ModifiedFollowing", modified_following},
        {"Preceding", preceding},
        {"ModifiedPreceding", modified_preceding},
        {"HalfMonthModifiedFollowing", half_month_modified_following},
        {"NEAREST", nearest},
        {"Unadjusted", unadjusted},
    };

    const auto family = schedule_rule_family_of("business_day_conventions");
    CHECK(family.size() == canonical.size());
    for (const auto& [form, renderings] : family) {
        REQUIRE(canonical.contains(form));
        for (const auto& rendering : renderings) {
            INFO(rendering);
            CHECK(parse_ore_business_day_convention(rendering) == canonical.at(form));
        }
    }
}

TEST_CASE("schedule_rule_rule_reads_five_of_the_rules_the_repository_states", "[service]") {
    const std::map<std::string, date_generation_rule> generated = {
        {"Backward", date_generation_rule::backward},
        {"Forward", date_generation_rule::forward},
        {"Zero", date_generation_rule::zero},
        {"ThirdWednesday", date_generation_rule::third_wednesday},
        {"LastWednesday", date_generation_rule::last_wednesday},
    };

    const auto family = schedule_rule_family_of("date_rules");
    std::size_t read = 0;
    for (const auto& [form, renderings] : family) {
        for (const auto& rendering : renderings) {
            INFO(rendering);
            const auto rule = parse_ore_date_generation_rule(rendering);
            if (!generated.contains(form)) {
                CHECK_FALSE(rule);
                continue;
            }
            CHECK(rule == generated.at(form));
            ++read;
        }
    }
    CHECK(read == generated.size());
}

TEST_CASE("schedule_rule_rule_reads_the_rules_the_engine_generates", "[service]") {
    CHECK(parse_ore_date_generation_rule("Backward") == date_generation_rule::backward);
    CHECK(parse_ore_date_generation_rule("Forward") == date_generation_rule::forward);
    CHECK(parse_ore_date_generation_rule("Zero") == date_generation_rule::zero);
    CHECK(parse_ore_date_generation_rule("ThirdWednesday") ==
          date_generation_rule::third_wednesday);
    CHECK(parse_ore_date_generation_rule("LastWednesday") == date_generation_rule::last_wednesday);
    CHECK_FALSE(parse_ore_date_generation_rule("CDS2015"));
    CHECK_FALSE(parse_ore_date_generation_rule("EighthBusinessDay"));
    CHECK_FALSE(parse_ore_date_generation_rule("backward"));
}

TEST_CASE("schedule_rule_period_reads_one_count_and_one_unit", "[service]") {
    CHECK(parse_ore_period("6M") == date_period{period_unit::month, 6});
    CHECK(parse_ore_period("3m") == date_period{period_unit::month, 3});
    CHECK(parse_ore_period("1Y") == date_period{period_unit::year, 1});
    CHECK(parse_ore_period("2W") == date_period{period_unit::week, 2});
    CHECK(parse_ore_period("10d") == date_period{period_unit::day, 10});

    for (const auto* text :
         {"", "M", "6", "0M", "-3M", "1Y6M", "6X", "6 M", " 6M", "6.5M", "99999999999M"}) {
        INFO(text);
        CHECK_FALSE(parse_ore_period(text));
    }
}

TEST_CASE("schedule_rule_flag_reads_every_spelling_of_ore", "[service]") {
    for (const auto* text : {"Y", "YES", "TRUE", "True", "true", "1"}) {
        INFO(text);
        CHECK(parse_ore_bool(text) == true);
    }
    for (const auto* text : {"N", "NO", "FALSE", "False", "false", "0"}) {
        INFO(text);
        CHECK(parse_ore_bool(text) == false);
    }
    CHECK_FALSE(parse_ore_bool("yes"));
    CHECK_FALSE(parse_ore_bool(""));
}

TEST_CASE("schedule_rule_mapping_gives_an_unstated_value_the_default_of_ore", "[service]") {
    auto row = schedule_rule_semi_annual_row();
    row.convention = "";
    const std::array rows{row};

    const auto batch = map_schedule_rules(rows);

    REQUIRE(batch.size() == 1);
    CHECK(batch.refusals.empty());
    CHECK(batch.source[0] == 0);
    CHECK(batch.effective[0] == sys_days{year{2026} / January / 15});
    CHECK(batch.termination[0] == sys_days{year{2028} / January / 15});
    CHECK(batch.tenor[0] == date_period{period_unit::month, 6});
    CHECK(batch.rule[0] == date_generation_rule::forward);
    CHECK_FALSE(batch.end_of_month[0]);
    CHECK(batch.first_date[0] == no_date);
    CHECK(batch.next_to_last_date[0] == no_date);
    CHECK(batch.convention[0] == business_day_convention::modified_following);
    CHECK(batch.termination_convention[0] == business_day_convention::modified_following);
    REQUIRE(batch.calendar_codes.size() == 1);
    CHECK(batch.calendar_codes[0] == null_calendar_code);
    CHECK(batch.calendar[0] == 0);
}

TEST_CASE("schedule_rule_mapping_reads_every_stated_value", "[service]") {
    auto row = schedule_rule_semi_annual_row();
    row.calendar = "TARGET";
    row.convention = "F";
    row.term_convention = "Unadjusted";
    row.rule = "Backward";
    row.end_of_month = "true";
    row.first_date = year{2026} / March / 31;
    row.last_date = year{2027} / September / 30;
    row.remove_first_date = false;
    row.adjust_end_date_to_previous_month_end = "N";
    const std::array rows{row};

    const auto batch = map_schedule_rules(rows);

    REQUIRE(batch.size() == 1);
    CHECK(batch.rule[0] == date_generation_rule::backward);
    CHECK(batch.end_of_month[0]);
    CHECK(batch.first_date[0] == sys_days{year{2026} / March / 31});
    CHECK(batch.next_to_last_date[0] == sys_days{year{2027} / September / 30});
    CHECK(batch.convention[0] == business_day_convention::following);
    CHECK(batch.termination_convention[0] == business_day_convention::unadjusted);
    CHECK(batch.calendar_codes == std::vector<std::string>{"TARGET"});
}

TEST_CASE("schedule_rule_mapping_gives_the_termination_the_convention_stated", "[service]") {
    auto row = schedule_rule_semi_annual_row();
    row.convention = "P";
    const std::array rows{row};

    const auto batch = map_schedule_rules(rows);

    REQUIRE(batch.size() == 1);
    CHECK(batch.termination_convention[0] == business_day_convention::preceding);
}

TEST_CASE("schedule_rule_mapping_gives_legs_of_one_calendar_one_index", "[service]") {
    auto target = schedule_rule_semi_annual_row();
    target.calendar = "TARGET";
    auto joint = schedule_rule_semi_annual_row();
    joint.calendar = "TARGET,US";
    const std::array rows{target, joint, schedule_rule_semi_annual_row(), target};

    const auto batch = map_schedule_rules(rows);

    REQUIRE(batch.size() == 4);
    CHECK(batch.calendar_codes ==
          std::vector<std::string>{"TARGET", "TARGET,US", std::string{null_calendar_code}});
    CHECK(batch.calendar == std::vector<std::uint32_t>{0, 1, 2, 0});
}

TEST_CASE("schedule_rule_mapping_leaves_out_a_refused_schedule_and_reads_the_rest", "[service]") {
    auto dates = schedule_rule_semi_annual_row();
    dates.schedule_kind = "dates";
    auto credit = schedule_rule_semi_annual_row();
    credit.rule = "CDS2015";
    auto quarterly = schedule_rule_semi_annual_row();
    quarterly.tenor = "3M";
    const std::array rows{dates, schedule_rule_semi_annual_row(), credit, quarterly};

    const auto batch = map_schedule_rules(rows);

    REQUIRE(batch.size() == 2);
    CHECK(batch.source == std::vector<std::size_t>{1, 3});
    CHECK(batch.tenor[1] == date_period{period_unit::month, 3});
    REQUIRE(batch.refusals.size() == 2);
    CHECK(batch.refusals[0].row == 0);
    CHECK(schedule_rule_names(batch.refusals[0].reason, "dates"));
    CHECK(batch.refusals[1].row == 2);
    CHECK(schedule_rule_names(batch.refusals[1].reason, "CDS2015"));
    CHECK(batch.rules().size() == 2);
    CHECK(batch.adjustments().calendar.size() == 2);
}

TEST_CASE("schedule_rule_mapping_refuses_a_schedule_that_lacks_a_value", "[service]") {
    auto no_start = schedule_rule_semi_annual_row();
    no_start.start_date.reset();
    CHECK(schedule_rule_names(schedule_rule_refusal_of(no_start), "no start date"));

    auto no_end = schedule_rule_semi_annual_row();
    no_end.end_date.reset();
    CHECK(schedule_rule_names(schedule_rule_refusal_of(no_end), "no end date"));

    auto no_tenor = schedule_rule_semi_annual_row();
    no_tenor.tenor = "";
    CHECK(schedule_rule_names(schedule_rule_refusal_of(no_tenor), "no tenor"));

    auto zero = schedule_rule_semi_annual_row();
    zero.rule = "Zero";
    zero.tenor.reset();
    CHECK(schedule_rule_names(schedule_rule_refusal_of(zero), "no tenor"));

    auto no_period = schedule_rule_semi_annual_row();
    no_period.end_date = no_period.start_date;
    CHECK(schedule_rule_names(schedule_rule_refusal_of(no_period), "does not end after"));
}

TEST_CASE("schedule_rule_mapping_names_the_text_it_cannot_read", "[service]") {
    auto tenor = schedule_rule_semi_annual_row();
    tenor.tenor = "1Y6M";
    CHECK(schedule_rule_names(schedule_rule_refusal_of(tenor), "'1Y6M'"));

    auto convention = schedule_rule_semi_annual_row();
    convention.convention = "Sideways";
    CHECK(schedule_rule_names(schedule_rule_refusal_of(convention), "'Sideways'"));

    auto termination = schedule_rule_semi_annual_row();
    termination.term_convention = "Upwards";
    CHECK(schedule_rule_names(schedule_rule_refusal_of(termination), "'Upwards'"));

    auto padded = schedule_rule_semi_annual_row();
    padded.convention = "MF ";
    CHECK(schedule_rule_names(schedule_rule_refusal_of(padded), "'MF '"));

    auto flag = schedule_rule_semi_annual_row();
    flag.end_of_month = "maybe";
    CHECK(schedule_rule_names(schedule_rule_refusal_of(flag), "'maybe'"));
}

TEST_CASE("schedule_rule_mapping_refuses_what_the_engine_does_not_do", "[service]") {
    auto month_end = schedule_rule_semi_annual_row();
    month_end.end_of_month_convention = "MF";
    CHECK(schedule_rule_names(schedule_rule_refusal_of(month_end), "end-of-month convention"));

    auto first = schedule_rule_semi_annual_row();
    first.remove_first_date = true;
    CHECK(schedule_rule_names(schedule_rule_refusal_of(first), "first date"));

    auto last = schedule_rule_semi_annual_row();
    last.remove_last_date = true;
    CHECK(schedule_rule_names(schedule_rule_refusal_of(last), "last date"));

    auto previous = schedule_rule_semi_annual_row();
    previous.adjust_end_date_to_previous_month_end = "Y";
    CHECK(schedule_rule_names(schedule_rule_refusal_of(previous), "previous month end"));
}

TEST_CASE("schedule_rule_mapping_gives_the_engine_columns_it_constructs_from", "[service]") {
    auto row = schedule_rule_row(year{2026} / February / 14, year{2026} / November / 14, "3M");
    row.convention = "F";
    row.calendar = "WeekendsOnly";
    const std::array rows{row};
    const auto batch = map_schedule_rules(rows);
    REQUIRE(batch.size() == 1);

    const auto set = business_day_calendar_set::from_rows(
        std::span<const calendar_date_row>{}, 1, {std::bitset<7>{0b1000001}});
    const date_horizon horizon{sys_days{year{2025} / January / 1},
                               sys_days{year{2027} / December / 31}};
    const std::array calendars{business_day_mask::from_calendar(set, 0, horizon)};

    const auto bound = schedule_date_bound(batch.rules());
    std::vector<sys_days> dates(bound);
    const auto regular = std::make_unique<bool[]>(bound);
    std::array<std::size_t, 1> ends{};
    const auto count = construct_schedules(batch.rules(),
                                           batch.adjustments(),
                                           calendars,
                                           dates,
                                           std::span<bool>{regular.get(), bound},
                                           ends);

    // 14 February and 14 November 2026 are Saturdays.
    REQUIRE(count == 4);
    CHECK(dates[0] == sys_days{year{2026} / February / 16});
    CHECK(dates[1] == sys_days{year{2026} / May / 14});
    CHECK(dates[2] == sys_days{year{2026} / August / 14});
    CHECK(dates[3] == sys_days{year{2026} / November / 16});
}
