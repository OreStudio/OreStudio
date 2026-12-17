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
#include "ores.logging/logger.hpp"
#include "ores.refdata.api/domain/calendar_date.hpp"
#include "ores.refdata.api/domain/calendar_exception.hpp"
#include "ores.refdata.api/domain/calendar_rule.hpp"
#include "ores.refdata.api/generators/calendar_generator.hpp"
#include "ores.refdata.api/generators/country_generator.hpp"
#include "ores.refdata.api/generators/currency_generator.hpp"
#include "ores.refdata.core/repository/calendar_date_repository.hpp"
#include "ores.refdata.core/repository/calendar_exception_repository.hpp"
#include "ores.refdata.core/repository/calendar_name_repository.hpp"
#include "ores.refdata.core/repository/calendar_repository.hpp"
#include "ores.refdata.core/repository/calendar_rule_repository.hpp"
#include "ores.refdata.core/repository/country_repository.hpp"
#include "ores.refdata.core/repository/currency_calendar_repository.hpp"
#include "ores.refdata.core/repository/currency_repository.hpp"
#include "ores.refdata.core/service/calendar_day_service.hpp"
#include "ores.refdata.core/service/calendar_materialisation_service.hpp"
#include "ores.testing/make_generation_context.hpp"
#include "ores.testing/scoped_database_helper.hpp"
#include "ores.utility/generation/generation_context.hpp"
#include "ores.utility/streaming/std_vector.hpp" // IWYU pragma: keep.
#include "test_suite.hpp"
#include <boost/uuid/random_generator.hpp>
#include <boost/uuid/uuid_io.hpp>
#include <catch2/catch_test_macros.hpp>
#include <chrono>
#include <stdexcept>
#include <string>
#include <string_view>
#include <vector>

using namespace ores::logging;
using namespace ores::refdata::generators;

using ores::refdata::domain::calendar_exception;
using ores::refdata::domain::calendar_rule;
using ores::refdata::service::calendar_day_service;
using ores::refdata::repository::calendar_date_repository;
using ores::refdata::repository::calendar_exception_repository;
using ores::refdata::repository::calendar_repository;
using ores::refdata::repository::calendar_rule_repository;
using ores::refdata::repository::country_repository;
using ores::refdata::service::calendar_materialisation_service;
using ores::testing::scoped_database_helper;

namespace {

void service_calendar_materialisation_service_write_zz_country_sentinel(
    scoped_database_helper& h, ores::utility::generation::generation_context& gctx) {
    country_repository cty_repo;
    cty_repo.write(h.context(), {generate_country_sentinel(gctx)});
}

// Nth occurrence of a weekday in June of a given year. The weekday is never a
// Saturday or Sunday for the callers that use Monday: such a date is a
// business day whatever the year, so fixtures built this way stay
// deterministic (unlike a fixed month/day, whose weekday -- and thus
// business-day status -- depends on which year "next year" happens to be at
// test-run time).
std::chrono::year_month_day
nth_weekday_of_june(std::chrono::year y, std::chrono::weekday w, unsigned occurrence) {
    using namespace std::chrono;
    const year_month_weekday ymw{y, June, weekday_indexed{w, occurrence}};
    return year_month_day{sys_days{ymw}};
}

std::chrono::year_month_day nth_monday_of_june(std::chrono::year y, unsigned occurrence) {
    return nth_weekday_of_june(y, std::chrono::Monday, occurrence);
}

calendar_rule make_first_monday_of_june_rule(scoped_database_helper& h,
                                             const std::string& calendar_code) {
    static boost::uuids::random_generator gen;
    calendar_rule r;
    r.id = gen();
    r.tenant_id = h.tenant_id();
    r.calendar_code = calendar_code;
    r.kind = "nth_weekday_of_month";
    r.month = 6;
    r.weekday = 1; // Monday, std::chrono::weekday's c_encoding.
    r.occurrence = 1;
    r.shift = "none";
    r.modified_by = h.db_user();
    r.performed_by = h.db_user();
    r.change_reason_code = "system.test";
    r.change_commentary = "Synthetic test data";
    return r;
}

calendar_exception make_exception(scoped_database_helper& h,
                                  const std::string& calendar_code,
                                  std::chrono::year_month_day date,
                                  bool is_business_day) {
    static boost::uuids::random_generator gen;
    calendar_exception e;
    e.id = gen();
    e.tenant_id = h.tenant_id();
    e.calendar_code = calendar_code;
    e.exception_date = date;
    e.is_business_day = is_business_day;
    e.description = "Synthetic test exception";
    e.modified_by = h.db_user();
    e.performed_by = h.db_user();
    e.change_reason_code = "system.test";
    e.change_commentary = "Synthetic test data";
    return e;
}

} // namespace

TEST_CASE("regenerate_base_less_calendar_applies_rules_and_exceptions",
          "[service][calendar_materialisation]") {
    auto lg(make_logger(test_suite));

    scoped_database_helper h;
    calendar_repository cal_repo;
    calendar_rule_repository rule_repo;
    calendar_exception_repository exc_repo;
    calendar_date_repository date_repo(h.context());
    calendar_materialisation_service service(h.context());

    auto gctx = ores::testing::make_generation_context(h);
    service_calendar_materialisation_service_write_zz_country_sentinel(h, gctx);

    auto cal = generate_synthetic_calendar(gctx);
    cal.source = "user";
    cal.is_editable = true;
    cal_repo.write(h.context(), {cal});

    rule_repo.write(h.context(), {make_first_monday_of_june_rule(h, cal.code)});

    const auto today_y = std::chrono::year_month_day{std::chrono::floor<std::chrono::days>(
                                                         std::chrono::system_clock::now())}
                             .year();
    const auto next_year = today_y + std::chrono::years{1};
    const auto rule_holiday = nth_monday_of_june(next_year, 1);
    // An additional, exception-driven holiday on the 2nd Monday of June --
    // distinct from the rule-generated one, exercising the
    // is_business_day=false exception path.
    const auto extra_holiday = nth_monday_of_june(next_year, 2);
    // The 3rd Monday of June has no rule or exception against it: a plain
    // business day, used to confirm the calendar isn't over-eagerly
    // marking every Monday as a holiday.
    const auto plain_business_day = nth_monday_of_june(next_year, 3);

    exc_repo.write(h.context(), {make_exception(h, cal.code, extra_holiday, false)});

    const auto written = service.regenerate(cal.code, next_year);
    CHECK(written > 0);

    auto rows = date_repo.read_latest_by_calendar(cal.code);
    ORES_LOG_SEV(lg, debug) << "Materialised " << rows.size() << " calendar_date rows";
    REQUIRE(!rows.empty());

    bool found_rule_holiday = false;
    bool found_extra_holiday = false;
    bool found_plain_business_day = false;
    for (const auto& row : rows) {
        CHECK(row.source == "user_defined");
        if (row.date == rule_holiday) {
            found_rule_holiday = true;
            CHECK_FALSE(row.is_business_day);
        }
        if (row.date == extra_holiday) {
            found_extra_holiday = true;
            CHECK_FALSE(row.is_business_day);
        }
        if (row.date == plain_business_day) {
            found_plain_business_day = true;
            CHECK(row.is_business_day);
        }
    }
    CHECK(found_rule_holiday);
    CHECK(found_extra_holiday);
    CHECK(found_plain_business_day);
}

TEST_CASE("regenerate_leaves_a_saturday_rule_where_it_is_when_only_sundays_move",
          "[service][calendar_materialisation]") {
    auto lg(make_logger(test_suite));

    scoped_database_helper h;
    calendar_repository cal_repo;
    calendar_rule_repository rule_repo;
    calendar_date_repository date_repo(h.context());
    calendar_materialisation_service service(h.context());

    auto gctx = ores::testing::make_generation_context(h);
    service_calendar_materialisation_service_write_zz_country_sentinel(h, gctx);

    auto cal = generate_synthetic_calendar(gctx);
    cal.source = "user";
    cal.is_editable = true;
    cal_repo.write(h.context(), {cal});

    // A first-Saturday rule makes the shift visible without depending on the
    // year the suite runs in. Under sunday_to_monday -- SouthAfrica's "possibly
    // moved to Monday" observance -- the Saturday is left alone, so the Monday
    // after it is an ordinary business day. Under roll_forward_to_monday the
    // same rule would observe on that Monday and close it.
    auto rule = make_first_monday_of_june_rule(h, cal.code);
    rule.weekday = 6; // Saturday, std::chrono::weekday's c_encoding.
    rule.shift = "sunday_to_monday";
    rule_repo.write(h.context(), {rule});

    const auto today_y = std::chrono::year_month_day{std::chrono::floor<std::chrono::days>(
                                                         std::chrono::system_clock::now())}
                             .year();
    const auto next_year = today_y + std::chrono::years{1};
    const auto saturday = nth_weekday_of_june(next_year, std::chrono::Saturday, 1);
    const auto following_monday =
        std::chrono::year_month_day{std::chrono::sys_days{saturday} + std::chrono::days{2}};

    const auto written = service.regenerate(cal.code, next_year);
    CHECK(written > 0);

    auto rows = date_repo.read_latest_by_calendar(cal.code);
    ORES_LOG_SEV(lg, debug) << "Materialised " << rows.size() << " calendar_date rows";
    REQUIRE(!rows.empty());

    bool found_natural_saturday = false;
    bool found_following_monday = false;
    for (const auto& row : rows) {
        if (row.date == saturday) {
            found_natural_saturday = true;
            // A weekend day, closed for being a weekend rather than for being
            // the holiday the rule names.
            CHECK_FALSE(row.is_business_day);
        }
        if (row.date == following_monday) {
            found_following_monday = true;
            CHECK(row.is_business_day);
        }
    }
    CHECK(found_natural_saturday);
    CHECK(found_following_monday);
}

TEST_CASE("regenerate_exception_overrides_rule_holiday_back_to_business_day",
          "[service][calendar_materialisation]") {
    scoped_database_helper h;
    calendar_repository cal_repo;
    calendar_rule_repository rule_repo;
    calendar_exception_repository exc_repo;
    calendar_date_repository date_repo(h.context());
    calendar_materialisation_service service(h.context());

    auto gctx = ores::testing::make_generation_context(h);
    service_calendar_materialisation_service_write_zz_country_sentinel(h, gctx);

    auto cal = generate_synthetic_calendar(gctx);
    cal.source = "user";
    cal.is_editable = true;
    cal_repo.write(h.context(), {cal});
    rule_repo.write(h.context(), {make_first_monday_of_june_rule(h, cal.code)});

    const auto today_y = std::chrono::year_month_day{std::chrono::floor<std::chrono::days>(
                                                         std::chrono::system_clock::now())}
                             .year();
    const auto next_year = today_y + std::chrono::years{1};
    const auto rule_holiday = nth_monday_of_june(next_year, 1);

    // Override the rule-generated holiday back to an open business day.
    exc_repo.write(h.context(), {make_exception(h, cal.code, rule_holiday, true)});

    CHECK(service.regenerate(cal.code, next_year) > 0);

    auto rows = date_repo.read_latest_by_calendar(cal.code);
    bool found = false;
    for (const auto& row : rows) {
        if (row.date == rule_holiday) {
            found = true;
            CHECK(row.is_business_day);
        }
    }
    CHECK(found);
}

TEST_CASE("regenerate_based_calendar_inherits_base_and_overlays_own_exceptions",
          "[service][calendar_materialisation]") {
    scoped_database_helper h;
    calendar_repository cal_repo;
    calendar_rule_repository rule_repo;
    calendar_exception_repository exc_repo;
    calendar_date_repository date_repo(h.context());
    calendar_materialisation_service service(h.context());

    auto gctx = ores::testing::make_generation_context(h);
    service_calendar_materialisation_service_write_zz_country_sentinel(h, gctx);

    auto base = generate_synthetic_calendar(gctx);
    base.source = "user";
    base.is_editable = true;

    auto derived = generate_synthetic_calendar(gctx);
    derived.source = "user";
    derived.is_editable = true;
    derived.base_calendar_code = base.code;

    cal_repo.write(h.context(), {base});
    cal_repo.write(h.context(), {derived});
    rule_repo.write(h.context(), {make_first_monday_of_june_rule(h, base.code)});

    const auto today_y = std::chrono::year_month_day{std::chrono::floor<std::chrono::days>(
                                                         std::chrono::system_clock::now())}
                             .year();
    const auto next_year = today_y + std::chrono::years{1};
    const auto rule_holiday = nth_monday_of_june(next_year, 1);

    // Derived calendar overrides the base's rule holiday back to a business
    // day -- only the derived calendar's own dates should reflect this, not
    // the base's.
    exc_repo.write(h.context(), {make_exception(h, derived.code, rule_holiday, true)});

    CHECK(service.regenerate(base.code, next_year) > 0);
    CHECK(service.regenerate(derived.code, next_year) > 0);

    auto base_rows = date_repo.read_latest_by_calendar(base.code);
    auto derived_rows = date_repo.read_latest_by_calendar(derived.code);
    REQUIRE(!base_rows.empty());
    REQUIRE(!derived_rows.empty());
    CHECK(base_rows.size() == derived_rows.size());

    for (const auto& row : base_rows)
        if (row.date == rule_holiday)
            CHECK_FALSE(row.is_business_day);

    for (const auto& row : derived_rows) {
        CHECK(row.source == "user_adjustment");
        if (row.date == rule_holiday)
            CHECK(row.is_business_day);
    }
}

TEST_CASE("regenerate_is_extend_only_and_does_not_rewrite_existing_watermark",
          "[service][calendar_materialisation]") {
    scoped_database_helper h;
    calendar_repository cal_repo;
    calendar_rule_repository rule_repo;
    calendar_date_repository date_repo(h.context());
    calendar_materialisation_service service(h.context());

    auto gctx = ores::testing::make_generation_context(h);
    service_calendar_materialisation_service_write_zz_country_sentinel(h, gctx);

    auto cal = generate_synthetic_calendar(gctx);
    cal.source = "user";
    cal.is_editable = true;
    cal_repo.write(h.context(), {cal});
    rule_repo.write(h.context(), {make_first_monday_of_june_rule(h, cal.code)});

    const auto today_y = std::chrono::year_month_day{std::chrono::floor<std::chrono::days>(
                                                         std::chrono::system_clock::now())}
                             .year();
    const auto next_year = today_y + std::chrono::years{1};

    const auto first_pass = service.regenerate(cal.code, next_year);
    CHECK(first_pass > 0);
    REQUIRE(service.changes().size() == 1);
    const auto first_change = service.changes().front();
    CHECK(first_change.calendar_code == cal.code);
    CHECK(first_change.last_date == next_year / std::chrono::December / 31);

    // Re-running with the same horizon must not rewrite anything already
    // materialised below the watermark.
    const auto second_pass = service.regenerate(cal.code, next_year);
    CHECK(second_pass == 0);
    CHECK(service.changes() == std::vector{first_change});

    // Extending the horizon further only writes the newly-covered days, and
    // the change it records names those days alone.
    calendar_materialisation_service extending(h.context());
    const auto extended_pass = extending.regenerate(cal.code, next_year + std::chrono::years{1});
    CHECK(extended_pass > 0);
    REQUIRE(extending.changes().size() == 1);
    CHECK(extending.changes().front().first_date ==
          (next_year + std::chrono::years{1}) / std::chrono::January / 1);
    CHECK(extending.changes().front().last_date ==
          (next_year + std::chrono::years{1}) / std::chrono::December / 31);
}

TEST_CASE("regenerate_in_use_builds_only_the_calendars_a_currency_names",
          "[service][calendar_materialisation]") {
    scoped_database_helper h;
    ores::refdata::repository::currency_repository ccy_repo;
    ores::refdata::repository::currency_calendar_repository link_repo(h.context());
    calendar_repository cal_repo;
    calendar_date_repository date_repo(h.context());
    calendar_materialisation_service service(h.context());

    auto gctx = ores::testing::make_generation_context(h);
    service_calendar_materialisation_service_write_zz_country_sentinel(h, gctx);

    auto calendars = generate_synthetic_calendars(2, gctx);
    for (auto& c : calendars) {
        c.source = "user";
        c.is_editable = true;
    }
    cal_repo.write(h.context(), calendars);
    const auto currency = generate_fictional_currencies(1, gctx).front();
    ccy_repo.write(h.context(), {currency});

    ores::refdata::domain::currency_calendar link;
    link.tenant_id = h.tenant_id().to_string();
    link.currency_iso_code = currency.iso_code;
    link.calendar_code = calendars[0].code;
    link.modified_by = h.db_user();
    link.performed_by = h.db_user();
    link.change_reason_code = "system.test";
    link.change_commentary = "Synthetic test data";
    link_repo.write(link);

    const auto today_y = std::chrono::year_month_day{std::chrono::floor<std::chrono::days>(
                                                         std::chrono::system_clock::now())}
                             .year();
    CHECK(service.regenerate_in_use(today_y) > 0);
    CHECK_FALSE(date_repo.read_latest_by_calendar(calendars[0].code).empty());
    CHECK(date_repo.read_latest_by_calendar(calendars[1].code).empty());
}

TEST_CASE("regenerate_in_use_builds_the_calendars_a_calendar_name_stands_for",
          "[service][calendar_materialisation]") {
    scoped_database_helper h;
    calendar_repository cal_repo;
    calendar_date_repository date_repo(h.context());
    calendar_materialisation_service service(h.context());

    auto gctx = ores::testing::make_generation_context(h);
    service_calendar_materialisation_service_write_zz_country_sentinel(h, gctx);

    auto calendars = generate_synthetic_calendars(3, gctx);
    for (auto& c : calendars) {
        c.source = "user";
        c.is_editable = true;
    }
    cal_repo.write(h.context(), calendars);

    // One name stands for a joint calendar, with a member that is not
    // defined and two that are blank; another stands for no calendar.
    std::vector<ores::refdata::domain::calendar_name> names(2);
    names[0].code = "Name of " + calendars[0].code;
    names[0].calendar_expression =
        calendars[0].code + ", Undefined.Calendar, ,," + calendars[1].code + ",";
    names[1].code = "Name of nothing " + calendars[2].code;
    for (auto& name : names) {
        name.tenant_id = h.tenant_id();
        name.modified_by = h.db_user();
        name.performed_by = h.db_user();
        name.change_reason_code = "system.test";
        name.change_commentary = "Synthetic test data";
    }
    ores::refdata::repository::calendar_name_repository().write(h.context(), names);

    const auto today_y = std::chrono::year_month_day{std::chrono::floor<std::chrono::days>(
                                                         std::chrono::system_clock::now())}
                             .year();
    CHECK(service.regenerate_in_use(today_y) > 0);
    CHECK_FALSE(date_repo.read_latest_by_calendar(calendars[0].code).empty());
    CHECK_FALSE(date_repo.read_latest_by_calendar(calendars[1].code).empty());
    CHECK(date_repo.read_latest_by_calendar(calendars[2].code).empty());
}

TEST_CASE("purge_removes_the_tenant_copies_of_the_installation_days",
          "[service][calendar_materialisation]") {
    auto lg(make_logger(test_suite));

    scoped_database_helper h;
    auto gctx = ores::testing::make_generation_context(h);
    const auto system_ctx =
        h.context().with_tenant(ores::utility::uuid::tenant_id::system(), h.db_user());

    static boost::uuids::random_generator gen;
    const auto code = std::string("XP-") + boost::uuids::to_string(gen());

    const auto today_y = std::chrono::year_month_day{std::chrono::floor<std::chrono::days>(
                                                         std::chrono::system_clock::now())}
                             .year();
    const auto next_year = today_y + std::chrono::years{1};
    const auto rule_holiday = nth_monday_of_june(next_year, 1);
    const auto plain_business_day = nth_monday_of_june(next_year, 3);

    // The installation's calendar and rule, built in the system tenant.
    {
        country_repository cty_repo;
        cty_repo.write(system_ctx, {generate_country_sentinel(gctx)});
        auto cal = generate_synthetic_calendar(gctx);
        cal.tenant_id = ores::utility::uuid::tenant_id::system();
        cal.code = code;
        cal.source = "user";
        cal.is_editable = true;
        calendar_repository{}.write(system_ctx, {cal});
        auto rule = make_first_monday_of_june_rule(h, code);
        rule.tenant_id = ores::utility::uuid::tenant_id::system();
        calendar_rule_repository{}.write(system_ctx, {rule});
    }
    calendar_materialisation_service(system_ctx).regenerate(code, rule_holiday.year());

    // The tenant's stale copy answers the plain Monday as closed, which the
    // installation does not, and the party read prefers it.
    {
        ores::refdata::domain::calendar_date stale;
        stale.tenant_id = h.tenant_id().to_string();
        stale.calendar_code = code;
        stale.date = plain_business_day;
        stale.is_business_day = false;
        stale.source = "user_adjustment";
        stale.modified_by = h.db_user();
        stale.performed_by = h.db_user();
        stale.change_reason_code = "system.test";
        stale.change_commentary = "Synthetic test data";
        calendar_date_repository(h.context()).write({stale});
    }

    const calendar_day_service days(h.context());
    const auto before = days.days(code);
    REQUIRE(!before.empty());
    bool found = false;
    for (const auto& day : before)
        if (day.date == plain_business_day) {
            found = true;
            CHECK_FALSE(day.is_business_day);
        }
    REQUIRE(found);

    calendar_materialisation_service purger(h.context());
    const auto purged = purger.purge_shared_copies(code);
    CHECK(purged.rows_removed == 1);
    CHECK(purged.calendars_purged == 1);
    REQUIRE(purger.changes().size() == 1);
    CHECK(purger.changes().front().calendar_code == code);
    CHECK(purger.changes().front().first_date == plain_business_day);
    CHECK(purger.changes().front().last_date == plain_business_day);

    // The installation's answer shows again, and its own day is untouched.
    const auto after = days.days(code);
    for (const auto& day : after) {
        if (day.date == plain_business_day)
            CHECK(day.is_business_day);
        if (day.date == rule_holiday)
            CHECK_FALSE(day.is_business_day);
    }

    const auto again = calendar_materialisation_service(h.context()).purge_shared_copies(code);
    CHECK(again.rows_removed == 0);
    CHECK(again.calendars_purged == 0);
}

TEST_CASE("regenerate_unknown_calendar_throws", "[service][calendar_materialisation]") {
    scoped_database_helper h;
    calendar_materialisation_service service(h.context());

    CHECK_THROWS_AS(service.regenerate("NO-SUCH-CALENDAR"), std::runtime_error);
}

TEST_CASE("regenerate_throws_when_base_calendar_removed_after_being_referenced",
          "[service][calendar_materialisation]") {
    scoped_database_helper h;
    calendar_repository cal_repo;
    calendar_materialisation_service service(h.context());

    auto gctx = ores::testing::make_generation_context(h);
    service_calendar_materialisation_service_write_zz_country_sentinel(h, gctx);

    // calendars_insert_fn's soft-FK trigger validates base_calendar_code
    // against an existing calendar row at write time, so a genuine cycle
    // (or a base_calendar_code that was never valid) can never be
    // persisted in the first place. What *can* happen is a
    // base_calendar_code that pointed at a real calendar when set, whose
    // target was since removed -- regenerate() must surface that as a
    // clear error rather than crash, which is what this exercises.
    auto base = generate_synthetic_calendar(gctx);
    base.source = "user";
    base.is_editable = true;

    auto derived = generate_synthetic_calendar(gctx);
    derived.source = "user";
    derived.is_editable = true;
    derived.base_calendar_code = base.code;

    cal_repo.write(h.context(), {base});
    cal_repo.write(h.context(), {derived});
    cal_repo.remove(h.context(), base.code);

    CHECK_THROWS_AS(service.regenerate(derived.code), std::runtime_error);
}

TEST_CASE("a_calendar_date_batch_write_matches_a_live_day_by_its_date",
          "[repository][calendar_date]") {
    auto lg(make_logger(test_suite));

    scoped_database_helper h;
    calendar_repository cal_repo;
    calendar_date_repository date_repo(h.context());

    auto gctx = ores::testing::make_generation_context(h);
    service_calendar_materialisation_service_write_zz_country_sentinel(h, gctx);

    auto cal = generate_synthetic_calendar(gctx);
    cal.source = "user";
    cal.is_editable = true;
    cal_repo.write(h.context(), {cal});

    const auto year = std::chrono::year_month_day{std::chrono::floor<std::chrono::days>(
                                                      std::chrono::system_clock::now())}
                          .year() +
                      std::chrono::years{1};
    const auto day_of = [&](std::chrono::year_month_day date) {
        ores::refdata::domain::calendar_date d;
        d.tenant_id = h.tenant_id().to_string();
        d.calendar_code = cal.code;
        d.date = date;
        d.is_business_day = true;
        d.modified_by = h.db_user();
        d.performed_by = h.db_user();
        d.change_reason_code = "system.test";
        d.change_commentary = "Synthetic test data";
        return d;
    };
    const auto live = day_of(nth_monday_of_june(year, 1));
    const auto added = day_of(nth_monday_of_june(year, 2));
    date_repo.write(live);

    // The batch changes the live day, because a row the table holds unchanged
    // is skipped and keeps its version.
    auto changed = live;
    changed.is_business_day = false;
    date_repo.write(std::vector<ores::refdata::domain::calendar_date>{changed, added});

    const auto live_rows = date_repo.read_latest(cal.code, live.date);
    REQUIRE(live_rows.size() == 1);
    CHECK(live_rows[0].version == 2);
    CHECK_FALSE(live_rows[0].is_business_day);
    const auto added_rows = date_repo.read_latest(cal.code, added.date);
    REQUIRE(added_rows.size() == 1);
    CHECK(added_rows[0].version == 1);
}

TEST_CASE("regenerate_fills_the_gaps_between_the_days_a_calendar_holds",
          "[service][calendar_materialisation]") {
    auto lg(make_logger(test_suite));

    scoped_database_helper h;
    calendar_repository cal_repo;
    calendar_date_repository date_repo(h.context());
    calendar_materialisation_service service(h.context());

    auto gctx = ores::testing::make_generation_context(h);
    service_calendar_materialisation_service_write_zz_country_sentinel(h, gctx);

    auto cal = generate_synthetic_calendar(gctx);
    cal.source = "user";
    cal.is_editable = true;
    cal_repo.write(h.context(), {cal});

    const auto next_year = std::chrono::year_month_day{std::chrono::floor<std::chrono::days>(
                                                           std::chrono::system_clock::now())}
                               .year() +
                           std::chrono::years{1};
    const auto day_of = [&](std::chrono::year_month_day date) {
        ores::refdata::domain::calendar_date d;
        d.tenant_id = h.tenant_id().to_string();
        d.calendar_code = cal.code;
        d.date = date;
        d.is_business_day = false;
        d.modified_by = h.db_user();
        d.performed_by = h.db_user();
        d.change_reason_code = "system.test";
        d.change_commentary = "Synthetic test data";
        return d;
    };
    // Two held days with ten days between them: their span is not whole, so
    // the build reads them rather than trusting the span.
    const auto first_held = day_of(next_year / std::chrono::March / 2);
    const auto second_held = day_of(next_year / std::chrono::March / 13);
    date_repo.write(std::vector<ores::refdata::domain::calendar_date>{first_held, second_held});

    const auto range_start =
        std::chrono::sys_days{(next_year - std::chrono::years{3}) / std::chrono::January / 1};
    const auto range_end = std::chrono::sys_days{next_year / std::chrono::December / 31};
    const auto range_days = static_cast<std::size_t>((range_end - range_start).count() + 1);

    CHECK(service.regenerate(cal.code, next_year) == range_days - 2);

    for (const auto& held : {first_held, second_held}) {
        const auto rows = date_repo.read_latest(cal.code, held.date);
        REQUIRE(rows.size() == 1);
        CHECK(rows[0].version == 1);
        CHECK_FALSE(rows[0].is_business_day);
    }
    const auto between = date_repo.read_latest(cal.code, next_year / std::chrono::March / 7);
    REQUIRE(between.size() == 1);
    CHECK(between[0].version == 1);
    CHECK(between[0].source == "user_defined");
}
