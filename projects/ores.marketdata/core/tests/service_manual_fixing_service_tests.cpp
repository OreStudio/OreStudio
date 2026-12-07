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
#include "ores.marketdata.api/generators/market_fixing_generator.hpp"
#include "ores.marketdata.api/generators/market_series_generator.hpp"
#include "ores.marketdata.core/repository/fixing_read_repository.hpp"
#include "ores.marketdata.core/repository/manual_fixing_guard.hpp"
#include "ores.marketdata.core/repository/market_fixing_repository.hpp"
#include "ores.marketdata.core/repository/market_series_repository.hpp"
#include "ores.marketdata.core/repository/observation_lineage_repository.hpp"
#include "ores.marketdata.core/service/manual_fixing_service.hpp"
#include "ores.testing/make_generation_context.hpp"
#include "ores.testing/scoped_database_helper.hpp"
#include "test_suite.hpp"
#include "tick_handler_support.hpp"
#include <boost/uuid/random_generator.hpp>
#include <boost/uuid/uuid.hpp>
#include <boost/uuid/uuid_io.hpp>
#include <catch2/catch_test_macros.hpp>
#include <chrono>
#include <string>
#include <vector>

using namespace ores::logging;

namespace {

using namespace std::chrono;
using ores::marketdata::messaging::clear_stated_fixing_request;
using ores::marketdata::messaging::state_fixing_request;
using ores::marketdata::service::manual_fixing_service;

constexpr auto stated_source = manual_fixing_service::stated_source;

/// The day the observed fixing falls on, and the day the party states beside it.
const auto observed_day = year_month_day{year{2026}, October, day{22}};
const auto stated_day = year_month_day{year{2026}, October, day{23}};

/// The instant the annex keys a stated day by, which is midnight UTC of that day.
std::chrono::system_clock::time_point annex_instant(year_month_day date) {
    return std::chrono::system_clock::time_point{std::chrono::sys_days{date}};
}

/**
 * A fixing series of the test tenant's system party, holding one observed day.
 *
 * The item names a source of its own so two tests never share a series, and the
 * subclass is the one every fixing holds rather than the one the generator drew.
 */
struct stating_fixture {
    ores::testing::scoped_database_helper db;
    boost::uuids::uuid party;
    std::string item;
    boost::uuids::uuid series_id;
    ores::database::context ctx;

    stating_fixture()
        : party(ores::marketdata::tests::system_party_of_the_test_tenant(db))
        , item("oresmd://fx/EUR?type=fixing&index=fx&source=STATED" +
               boost::uuids::to_string(boost::uuids::random_generator{}()).substr(0, 8) +
               "&ccy=USD")
        , ctx(db.context().with_party(db.tenant_id(), party, {party}, db.db_user())) {
        auto generation = ores::testing::make_generation_context(db);
        auto series = ores::marketdata::generators::generate_synthetic_market_series(generation);
        series.party_id = party;
        series.oresmd_uri = item;
        series.series_subclass = "index_fixing";
        series.probability_measure = "physical";
        ores::marketdata::repository::market_series_repository{}.write(db.context(), series);
        series_id = series.id;

        auto observed = ores::marketdata::generators::generate_synthetic_market_fixing(generation);
        observed.party_id = party;
        observed.series_id = series_id;
        observed.fixing_date = observed_day;
        observed.value = "1.1000";
        observed.source = "test.source";
        ores::marketdata::repository::market_fixing_repository{}.insert(db.context(), observed);
    }

    state_fixing_request statement_of(year_month_day day, const std::string& value) {
        state_fixing_request req;
        req.item = item;
        req.fixing_date = day;
        req.value = value;
        req.change_reason_code = "system.test";
        req.change_commentary = "the source stated no level for this day";
        return req;
    }

    clear_stated_fixing_request release_of(year_month_day day) {
        clear_stated_fixing_request req;
        req.item = item;
        req.fixing_date = day;
        return req;
    }
};

}

TEST_CASE("a_stated_day_is_read_beside_the_observed_ones_and_says_who_stated_it",
          "[service][manual_fixing_service]") {
    auto lg(make_logger(test_suite));

    stating_fixture f;
    const auto stated = manual_fixing_service::state(f.ctx, f.statement_of(stated_day, "1.1234"));
    REQUIRE(stated.success);
    CHECK(stated.message.empty());

    // The read a valuation takes answers both days, the stated one under its own source.
    const auto read = ores::marketdata::repository::fixing_read_repository{}.on_or_before(
        f.ctx, f.series_id, stated_day, 5);
    REQUIRE(read.size() == 2);
    CHECK(read[0].date == stated_day);
    CHECK(read[0].value == "1.1234");
    CHECK(read[0].source == stated_source);
    CHECK(read[1].date == observed_day);
    CHECK(read[1].value == "1.1000");
    CHECK(read[1].source == "test.source");

    // The annex records who stated the day, why, and in what words.
    const auto annex =
        ores::marketdata::repository::observation_lineage_repository{}.read_latest_by_observation(
            f.ctx, f.series_id, annex_instant(stated_day), f.item);
    REQUIRE(annex.has_value());
    CHECK(annex->point_source_kind == "manual");
    CHECK(annex->change_reason_code == "system.test");
    CHECK(annex->change_commentary == "the source stated no level for this day");
    CHECK(annex->modified_by == f.db.db_user());
}

TEST_CASE("a_day_the_series_already_holds_is_refused_and_the_refusal_names_it",
          "[service][manual_fixing_service]") {
    auto lg(make_logger(test_suite));

    stating_fixture f;

    const auto over_source =
        manual_fixing_service::state(f.ctx, f.statement_of(observed_day, "1.2000"));
    REQUIRE_FALSE(over_source.success);
    CHECK(over_source.message == "The series already holds 2026-10-22, which its source stated.");

    REQUIRE(manual_fixing_service::state(f.ctx, f.statement_of(stated_day, "1.1234")).success);
    const auto again = manual_fixing_service::state(f.ctx, f.statement_of(stated_day, "1.2000"));
    REQUIRE_FALSE(again.success);
    CHECK(again.message ==
          "The party already stated 2026-10-23; clear the day to state another value.");

    // Nothing the refusals met changed: the observed day and one stated day, as stated.
    const auto read = ores::marketdata::repository::fixing_read_repository{}.on_or_before(
        f.ctx, f.series_id, stated_day, 5);
    REQUIRE(read.size() == 2);
    CHECK(read[0].value == "1.1234");
    CHECK(read[1].value == "1.1000");
}

TEST_CASE("a_statement_needs_a_value_a_reason_and_an_explanation",
          "[service][manual_fixing_service]") {
    auto lg(make_logger(test_suite));

    stating_fixture f;

    auto no_value = f.statement_of(stated_day, "not-a-number");
    CHECK_FALSE(manual_fixing_service::state(f.ctx, no_value).success);

    auto no_reason = f.statement_of(stated_day, "1.1234");
    no_reason.change_reason_code.clear();
    CHECK(manual_fixing_service::state(f.ctx, no_reason).message ==
          "A stated fixing needs a change reason code.");

    auto no_note = f.statement_of(stated_day, "1.1234");
    no_note.change_commentary.clear();
    CHECK(manual_fixing_service::state(f.ctx, no_note).message ==
          "A stated fixing needs a commentary that says why.");

    // An item that is no fixing item is refused by what it is, not written as one.
    auto wrong_item = f.statement_of(stated_day, "1.1234");
    wrong_item.item = "oresmd://fx/EUR?type=quote&instrument=fx_spot&quote=rate&ccy=USD";
    const auto refused = manual_fixing_service::state(f.ctx, wrong_item);
    REQUIRE_FALSE(refused.success);
    CHECK(refused.message.find("is not a fixing item") != std::string::npos);
}

TEST_CASE("a_clear_releases_the_stated_day_and_a_day_nobody_stated_is_refused",
          "[service][manual_fixing_service]") {
    auto lg(make_logger(test_suite));

    stating_fixture f;
    REQUIRE(manual_fixing_service::state(f.ctx, f.statement_of(stated_day, "1.1234")).success);

    const auto released = manual_fixing_service::clear(f.ctx, f.release_of(stated_day));
    REQUIRE(released.success);

    // The day is gone, so the observed day is the only one the read answers.
    const auto read = ores::marketdata::repository::fixing_read_repository{}.on_or_before(
        f.ctx, f.series_id, stated_day, 5);
    REQUIRE(read.size() == 1);
    CHECK(read[0].date == observed_day);
    CHECK(read[0].source == "test.source");

    // The annex keeps the row in its history, so the statement is still readable.
    CHECK_FALSE(
        ores::marketdata::repository::observation_lineage_repository{}
            .read_latest_by_observation(f.ctx, f.series_id, annex_instant(stated_day), f.item)
            .has_value());

    const auto missing = manual_fixing_service::clear(f.ctx, f.release_of(stated_day));
    REQUIRE_FALSE(missing.success);
    CHECK(missing.message == "The party did not state 2026-10-23.");

    // A day the source stated is not this call's to release.
    const auto observed = manual_fixing_service::clear(f.ctx, f.release_of(observed_day));
    REQUIRE_FALSE(observed.success);
    CHECK(observed.message == "The party did not state 2026-10-22.");
}

TEST_CASE("a_feed_leaves_the_day_a_party_stated_where_it_is", "[repository][manual_fixing_guard]") {
    auto lg(make_logger(test_suite));

    stating_fixture f;
    REQUIRE(manual_fixing_service::state(f.ctx, f.statement_of(stated_day, "1.1234")).success);

    // What the ingest offers the next time the source sends both days.
    std::vector<ores::marketdata::domain::market_fixing> offered;
    for (const auto day : {observed_day, stated_day}) {
        ores::marketdata::domain::market_fixing row;
        row.id = boost::uuids::random_generator()();
        row.tenant_id = f.db.tenant_id();
        row.party_id = f.party;
        row.series_id = f.series_id;
        row.fixing_date = day;
        row.value = "9.9999";
        row.source = "test.source";
        offered.push_back(row);
    }

    const auto kept =
        ores::marketdata::repository::manual_fixing_guard::unstated(f.ctx, f.series_id, offered);
    REQUIRE(kept.size() == 1);
    CHECK(kept[0].fixing_date == observed_day);

    // The stated day kept the value the party gave it.
    const auto read = ores::marketdata::repository::fixing_read_repository{}.on_or_before(
        f.ctx, f.series_id, stated_day, 5);
    REQUIRE(read.size() == 2);
    CHECK(read[0].date == stated_day);
    CHECK(read[0].value == "1.1234");
}
