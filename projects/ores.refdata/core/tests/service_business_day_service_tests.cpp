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
 *
 */
#include "ores.analytics.quant/domain/business_day_mask.hpp"
#include "ores.refdata.core/service/business_day_service.hpp"
#include <array>
#include <catch2/catch_test_macros.hpp>
#include <chrono>
#include <map>
#include <stdexcept>
#include <string>
#include <vector>

namespace {

using ores::analytics::quant::domain::business_day_mask;
using ores::analytics::quant::domain::date_horizon;
using ores::refdata::domain::calendar_date;
using ores::refdata::messaging::business_day_calendar;
using ores::refdata::service::business_day_service;
using namespace std::chrono;

/// Every day from @p first to @p last, closed at weekends and on @p holidays.
std::vector<calendar_date>
business_day_rows(sys_days first, sys_days last, const std::vector<sys_days>& holidays = {}) {
    std::vector<calendar_date> rows;
    for (auto day = first; day <= last; ++day) {
        calendar_date row;
        row.date = year_month_day{day};
        const weekday week_day{day};
        row.is_business_day = week_day != Saturday && week_day != Sunday &&
                              std::ranges::find(holidays, day) == holidays.end();
        rows.push_back(row);
    }
    return rows;
}

constexpr sys_days business_day_first{year{2026} / January / 1};
constexpr sys_days business_day_last{year{2026} / December / 31};
constexpr sys_days business_day_may_day{year{2026} / May / 1};
constexpr sys_days business_day_thanksgiving{year{2026} / November / 26};

/// A source of two calendars over 2026 and one that starts in July, which
/// counts the reads of each code.
struct business_day_fixture final {
    std::map<std::string, std::vector<calendar_date>> calendars{
        {"EUR", business_day_rows(business_day_first, business_day_last, {business_day_may_day})},
        {"USD",
         business_day_rows(business_day_first, business_day_last, {business_day_thanksgiving})},
        {"LATE", business_day_rows(sys_days{year{2026} / July / 1}, business_day_last)},
    };
    std::map<std::string, int> reads;
    /// The names of ORE and the calendar each stands for; empty for none.
    std::map<std::string, std::string> names{
        {"Europe", "EUR"},
        {"Both", "EUR,USD"},
        {"Nowhere", ""},
        {"Missing", "GONE"},
        {"USD", "EUR"},
    };
    int name_reads = 0;

    business_day_service service_with_names() {
        return business_day_service{[this](const std::string& code) {
                                        ++reads[code];
                                        const auto found = calendars.find(code);
                                        return found == calendars.end() ?
                                                   std::vector<calendar_date>{} :
                                                   found->second;
                                    },
                                    [this] {
                                        ++name_reads;
                                        std::vector<ores::refdata::domain::calendar_name> rows;
                                        for (const auto& [name, expression] : names) {
                                            auto& row = rows.emplace_back();
                                            row.code = name;
                                            row.calendar_expression = expression;
                                        }
                                        return rows;
                                    }};
    }

    business_day_service service() {
        return business_day_service{[this](const std::string& code) {
            ++reads[code];
            const auto found = calendars.find(code);
            return found == calendars.end() ? std::vector<calendar_date>{} : found->second;
        }};
    }
};

business_day_mask business_day_mask_of(const business_day_calendar& answer) {
    REQUIRE(answer.resolved);
    return business_day_mask::from_words(
        date_horizon{sys_days{answer.horizon_first}, sys_days{answer.horizon_last}}, answer.words);
}

} // namespace

TEST_CASE("business_days_answers_a_calendar_as_the_mask_of_its_days", "[service]") {
    business_day_fixture fixture;
    const std::array<std::string, 1> expressions{"EUR"};

    const auto answers = fixture.service().business_days(expressions);

    REQUIRE(answers.size() == 1);
    CHECK(answers[0].expression == "EUR");
    CHECK(answers[0].reason.empty());
    const auto mask = business_day_mask_of(answers[0]);
    CHECK(mask.horizon() == date_horizon{business_day_first, business_day_last});

    std::size_t disagreements = 0;
    for (const auto& row : fixture.calendars.at("EUR")) {
        if (mask.is_business_day(sys_days{row.date}) != row.is_business_day)
            ++disagreements;
    }
    CHECK(disagreements == 0);
    CHECK_FALSE(mask.is_business_day(business_day_may_day));
    CHECK(mask.is_business_day(business_day_thanksgiving));
}

TEST_CASE("business_days_closes_a_join_where_a_member_closes", "[service]") {
    business_day_fixture fixture;
    const std::array<std::string, 1> expressions{"EUR, USD"};

    const auto answers = fixture.service().business_days(expressions);

    REQUIRE(answers.size() == 1);
    const auto mask = business_day_mask_of(answers[0]);
    CHECK_FALSE(mask.is_business_day(business_day_may_day));
    CHECK_FALSE(mask.is_business_day(business_day_thanksgiving));
    CHECK(mask.is_business_day(sys_days{year{2026} / June / 1}));
}

TEST_CASE("business_days_answers_a_join_over_the_days_all_members_hold", "[service]") {
    business_day_fixture fixture;
    const std::array<std::string, 1> expressions{"EUR,LATE"};

    const auto answers = fixture.service().business_days(expressions);

    REQUIRE(answers.size() == 1);
    const auto mask = business_day_mask_of(answers[0]);
    CHECK(mask.horizon() == date_horizon{sys_days{year{2026} / July / 1}, business_day_last});
}

TEST_CASE("business_days_never_closes_the_null_calendar", "[service]") {
    business_day_fixture fixture;
    const std::array<std::string, 2> expressions{"NullCalendar", "NullCalendar,EUR"};

    const auto answers = fixture.service().business_days(expressions);

    REQUIRE(answers.size() == 2);
    const auto alone = business_day_mask_of(answers[0]);
    CHECK(alone.horizon().first == sys_days{year{1900} / January / 1});
    CHECK(alone.horizon().last == sys_days{year{2199} / December / 31});
    // 3 January 2026 is a Saturday.
    CHECK(alone.is_business_day(sys_days{year{2026} / January / 3}));
    CHECK(alone.is_business_day(business_day_may_day));

    const auto joined = business_day_mask_of(answers[1]);
    CHECK(joined.horizon() == date_horizon{business_day_first, business_day_last});
    CHECK_FALSE(joined.is_business_day(business_day_may_day));
    CHECK(fixture.reads.count("NullCalendar") == 0);
}

TEST_CASE("business_days_refuses_one_expression_and_answers_the_rest", "[service]") {
    business_day_fixture fixture;
    const std::array<std::string, 5> expressions{"UK", "EUR", "EUR,UK", "", "EUR,,USD"};

    const auto answers = fixture.service().business_days(expressions);

    REQUIRE(answers.size() == 5);
    CHECK_FALSE(answers[0].resolved);
    CHECK(answers[0].reason.find("'UK'") != std::string::npos);
    CHECK(answers[0].words.empty());
    CHECK(answers[1].resolved);
    CHECK_FALSE(answers[2].resolved);
    CHECK(answers[2].reason.find("'UK'") != std::string::npos);
    CHECK_FALSE(answers[3].resolved);
    CHECK(answers[3].reason.find("names no calendar") != std::string::npos);
    CHECK_FALSE(answers[4].resolved);
}

TEST_CASE("business_days_refuses_a_calendar_whose_days_have_a_gap", "[service]") {
    business_day_fixture fixture;
    auto& rows = fixture.calendars.at("EUR");
    rows.erase(rows.begin() + 40);
    const std::array<std::string, 1> expressions{"EUR"};

    const auto answers = fixture.service().business_days(expressions);

    REQUIRE(answers.size() == 1);
    CHECK_FALSE(answers[0].resolved);
    CHECK(answers[0].reason.find("do not cover every day") != std::string::npos);
}

TEST_CASE("business_days_refuses_a_join_whose_members_share_no_day", "[service]") {
    business_day_fixture fixture;
    fixture.calendars["EARLY"] =
        business_day_rows(sys_days{year{2025} / January / 1}, sys_days{year{2025} / March / 31});
    const std::array<std::string, 1> expressions{"EARLY,LATE"};

    const auto answers = fixture.service().business_days(expressions);

    REQUIRE(answers.size() == 1);
    CHECK_FALSE(answers[0].resolved);
    CHECK(answers[0].reason.find("share no day") != std::string::npos);
}

TEST_CASE("business_days_reads_a_calendar_once_for_the_request", "[service]") {
    business_day_fixture fixture;
    const std::array<std::string, 4> expressions{"EUR", "EUR,\tUSD", " EUR ", "UK"};

    const auto answers = fixture.service().business_days(expressions);

    REQUIRE(answers.size() == 4);
    CHECK(answers[1].resolved);
    CHECK(answers[2].resolved);
    CHECK(fixture.reads.at("EUR") == 1);
    CHECK(fixture.reads.at("USD") == 1);
    CHECK(fixture.reads.at("UK") == 1);
}

TEST_CASE("business_days_refuses_a_request_of_too_many_expressions", "[service]") {
    business_day_fixture fixture;
    const std::vector<std::string> at_the_cap(ores::refdata::service::max_business_day_expressions,
                                              "EUR");
    auto past_the_cap = at_the_cap;
    past_the_cap.emplace_back("EUR");

    CHECK(fixture.service().business_days(at_the_cap).size() == at_the_cap.size());
    CHECK_THROWS_AS(fixture.service().business_days(past_the_cap), std::invalid_argument);
}

TEST_CASE("business_days_answers_a_name_with_the_calendar_it_stands_for", "[service]") {
    business_day_fixture f;
    const std::vector<std::string> expressions{"Europe", "EUR"};

    const auto answers = f.service_with_names().business_days(expressions);

    REQUIRE(answers.size() == 2);
    REQUIRE(answers[0].resolved);
    CHECK(answers[0].expression == "Europe");
    CHECK(answers[0].words == answers[1].words);
    CHECK(answers[0].horizon_first == answers[1].horizon_first);
}

TEST_CASE("business_days_answers_a_name_of_a_joint_calendar_as_the_join", "[service]") {
    business_day_fixture f;
    const std::vector<std::string> expressions{"Both", "EUR,USD", "Both,LATE"};

    const auto answers = f.service_with_names().business_days(expressions);

    REQUIRE(answers[0].resolved);
    CHECK(answers[0].words == answers[1].words);
    REQUIRE(answers[2].resolved);
    CHECK(answers[2].horizon_first == year{2026} / July / 1);
}

TEST_CASE("business_days_names_the_calendars_an_answer_was_read_from", "[service]") {
    business_day_fixture f;
    const std::vector<std::string> expressions{
        "USD,EUR", "Europe", "Both,EUR", "NullCalendar", "NullCalendar,EUR", "Nowhere"};

    const auto answers = f.service_with_names().business_days(expressions);

    using codes = std::vector<std::string>;
    CHECK(answers[0].calendar_codes == codes{"EUR", "USD"});
    CHECK(answers[1].calendar_codes == codes{"EUR"});
    CHECK(answers[2].calendar_codes == codes{"EUR", "USD"});
    CHECK(answers[3].calendar_codes.empty());
    CHECK(answers[4].calendar_codes == codes{"EUR"});
    REQUIRE_FALSE(answers[5].resolved);
    CHECK(answers[5].calendar_codes.empty());
}

TEST_CASE("business_days_reads_a_code_before_a_name_of_the_same_spelling", "[service]") {
    business_day_fixture f;
    const std::vector<std::string> expressions{"USD", "EUR"};

    const auto answers = f.service_with_names().business_days(expressions);

    REQUIRE(answers[0].resolved);
    CHECK(answers[0].words != answers[1].words);
    CHECK(f.name_reads == 0);
}

TEST_CASE("business_days_reads_the_names_once_for_the_request", "[service]") {
    business_day_fixture f;
    const std::vector<std::string> expressions{"Europe", "Both", "Europe,Both", "Unknown"};

    const auto answers = f.service_with_names().business_days(expressions);

    CHECK(f.name_reads == 1);
    CHECK(f.reads["EUR"] == 1);
    CHECK_FALSE(answers[3].resolved);
    CHECK(answers[3].reason.find("'Unknown'") != std::string::npos);
}

TEST_CASE("business_days_refuses_a_name_that_stands_for_no_calendar", "[service]") {
    business_day_fixture f;
    const std::vector<std::string> expressions{"Nowhere", "Missing", "EUR"};

    const auto answers = f.service_with_names().business_days(expressions);

    CHECK_FALSE(answers[0].resolved);
    CHECK(answers[0].reason.find("'Nowhere'") != std::string::npos);
    CHECK(answers[0].reason.find("no calendar the platform defines") != std::string::npos);
    CHECK_FALSE(answers[1].resolved);
    CHECK(answers[1].reason.find("'Missing'") != std::string::npos);
    CHECK(answers[1].reason.find("'GONE'") != std::string::npos);
    CHECK(answers[2].resolved);
}

TEST_CASE("business_days_reads_a_joint_calendar_as_ore_writes_it", "[service]") {
    business_day_fixture f;
    const std::vector<std::string> expressions{"JoinHolidays(EUR, USD)",
                                               "JoinBusinessDays(Europe,USD)",
                                               "EUR,USD",
                                               "JoinHolidays(EUR",
                                               " JoinHolidays (EUR,USD) "};

    const auto answers = f.service_with_names().business_days(expressions);

    REQUIRE(answers[0].resolved);
    CHECK(answers[0].expression == "JoinHolidays(EUR, USD)");
    CHECK(answers[0].words == answers[2].words);
    REQUIRE(answers[1].resolved);
    CHECK(answers[1].words == answers[2].words);
    CHECK_FALSE(answers[3].resolved);
    REQUIRE(answers[4].resolved);
    CHECK(answers[4].words == answers[2].words);
}
