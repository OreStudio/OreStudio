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
#include "ores.database/query_builder/execute.hpp"
#include "ores.logging/logger.hpp"
#include "ores.marketdata.core/repository/market_series_identity_projector.hpp"
#include "ores.marketdata.core/repository/market_series_identity_repository.hpp"
#include "ores.marketdata.core/repository/market_series_repository.hpp"
#include "ores.testing/database_helper.hpp"
#include "test_helpers.hpp"
#include "test_suite.hpp"
#include <boost/uuid/random_generator.hpp>
#include <boost/uuid/uuid_io.hpp>
#include <algorithm>
#include <catch2/catch_test_macros.hpp>
#include <catch2/matchers/catch_matchers_string.hpp>
#include <string>
#include <vector>

using namespace ores::logging;

namespace {

using ores::marketdata::repository::market_series_identity_projector;
using ores::marketdata::repository::market_series_identity_repository;
using ores::marketdata::repository::market_series_repository;
using ores::testing::database_helper;

/// The measure a subclass is in, as the seed rules state it: a quoted
/// volatility or correlation is a price in the risk-neutral measure, and a
/// published level is a physical observation.
std::string measure_of(const std::string& subclass) {
    return subclass == "volatility" || subclass == "capfloor" || subclass == "correlation" ?
               "risk_neutral" :
               "physical";
}

/// Inserts a series the way the data quality publish does: in SQL, which cannot run the
/// codec, so the series has no identity row. Returns its id.
std::string insert_without_identity(const ores::database::context& ctx,
                                    const boost::uuids::uuid& party,
                                    const std::string& uri,
                                    const std::string& subclass = "yield") {
    const auto id = boost::uuids::to_string(boost::uuids::random_generator{}());
    auto lg(make_logger(test_suite));
    ores::database::query_builder::execute_parameterized_multi_column_query(
        ctx,
        "insert into ores_marketdata_market_series_tbl ("
        "    tenant_id, id, version, party_id, oresmd_uri, series_subclass,"
        "    probability_measure,"
        "    provider_code, derivation_kind, derivation_config_id, derivation_config_version,"
        "    modified_by, performed_by, change_reason_code, change_commentary)"
        " values ($1::uuid, $2::uuid, 0, $3::uuid, $4, $5, $6,"
        "    'ore', 'OBSERVED', ores_utility_nil_uuid_fn(), 0,"
        "    current_user, current_user, 'system.external_data_import',"
        "    'inserted in SQL by a backfill test')"
        " returning id::text",
        {ctx.tenant_id().to_string(),
         id,
         boost::uuids::to_string(party),
         uri,
         subclass,
         measure_of(subclass)},
        lg,
        "Inserting a series without its identity row");
    return id;
}

std::size_t identity_rows(database_helper& h, const std::string& series_id) {
    return market_series_identity_repository{}
        .read_latest(h.context(), std::vector<std::string>{series_id})
        .size();
}

}

TEST_CASE("a_series_inserted_in_sql_has_no_identity_until_it_is_projected",
          "[repository][series_identity][backfill]") {
    auto lg(make_logger(test_suite));

    database_helper h;
    const auto party = boost::uuids::random_generator{}();
    const auto bare = insert_without_identity(h.context(), party, zero_uri(fresh_curve_id()));
    REQUIRE(identity_rows(h, bare) == 0);

    const auto done = market_series_identity_projector::project_missing(h.context());

    CHECK(done.projected >= 1);
    CHECK(identity_rows(h, bare) == 1);
}

TEST_CASE("a_curve_series_carries_its_family_into_its_identity",
          "[repository][series_identity][backfill]") {
    auto lg(make_logger(test_suite));

    database_helper h;
    const auto party = boost::uuids::random_generator{}();
    const auto curve = fresh_curve_id();
    // A projection states its family in the address, and the projection carries it
    // into the identity row. The fields follow the schema's order for a zero row.
    const auto uri = "oresmd://ir/EUR?type=series&instrument=zero&quote=rate&curve_id=" + curve +
                     "&day_counter=A365&role=PROJECTION&basis=OIS";
    const auto series = insert_without_identity(h.context(), party, uri);

    const auto done = market_series_identity_projector::project_missing(h.context());
    CHECK(done.projected >= 1);

    const auto rows = market_series_identity_repository{}.read_latest(
        h.context(), std::vector<std::string>{series});
    REQUIRE(rows.size() == 1);
    CHECK(rows.front().role == "PROJECTION");
    CHECK(rows.front().basis == "OIS");
}

TEST_CASE("projecting_missing_identities_leaves_a_projected_series_alone",
          "[repository][series_identity][backfill]") {
    auto lg(make_logger(test_suite));

    database_helper h;
    const auto party = boost::uuids::random_generator{}();
    // A series written through the repository is projected as it is written.
    ores::marketdata::domain::market_series written;
    written.id = boost::uuids::random_generator{}();
    written.tenant_id = h.tenant_id();
    written.party_id = party;
    written.oresmd_uri = zero_uri(fresh_curve_id());
    written.series_subclass = "yield";
    written.probability_measure = "physical";
    written.provider_code = "ore";
    written.derivation_kind = "OBSERVED";
    written.derivation_config_id = boost::uuids::nil_uuid();
    written.derivation_config_version = 0;
    written.modified_by = h.db_user();
    written.performed_by = h.db_user();
    written.change_reason_code = "system.test";
    written.change_commentary = "series identity backfill test";
    market_series_repository{}.write(h.context(), written);
    const auto written_id = boost::uuids::to_string(written.id);
    REQUIRE(identity_rows(h, written_id) == 1);

    market_series_identity_projector::project_missing(h.context());

    CHECK(identity_rows(h, written_id) == 1);
}

TEST_CASE("a_second_backfill_finds_nothing_to_project", "[repository][series_identity][backfill]") {
    auto lg(make_logger(test_suite));

    database_helper h;
    const auto party = boost::uuids::random_generator{}();
    insert_without_identity(h.context(), party, zero_uri(fresh_curve_id()));

    market_series_identity_projector::project_missing(h.context());
    const auto again = market_series_identity_projector::project_missing(h.context());

    CHECK(again.projected == 0);
    CHECK(again.already_projected >= 1);
}

TEST_CASE("a_series_with_an_unreadable_uri_is_projected_once_and_not_retried",
          "[repository][series_identity][backfill]") {
    auto lg(make_logger(test_suite));

    database_helper h;
    const auto party = boost::uuids::random_generator{}();
    // No codec reads this URI. It still gets a row, with its kind and no field value.
    const auto odd = insert_without_identity(
        h.context(),
        party,
        "oresmd://ir/EUR?type=series&instrument=no_such_instrument&quote=rate&x=" +
            fresh_curve_id());

    const auto first = market_series_identity_projector::project_missing(h.context());
    CHECK(first.unreadable >= 1);
    CHECK(identity_rows(h, odd) == 1);

    // Having a row, it is not missing, so the next call neither retries nor counts it.
    const auto again = market_series_identity_projector::project_missing(h.context());
    CHECK(again.projected == 0);
    CHECK(again.unreadable == 0);
    CHECK(identity_rows(h, odd) == 1);
}

TEST_CASE("a_series_the_shape_refuses_is_counted_and_left_unprojected",
          "[repository][series_identity][backfill]") {
    auto lg(make_logger(test_suite));

    database_helper h;
    const auto party = boost::uuids::random_generator{}();
    // A fixing URI with a series subclass a fixing never carries: the identity kind
    // refuses it before a family is looked up, so the backfill must count it and leave
    // the series without an identity rather than write a row it cannot state.
    // A first call settles whatever earlier cases left, so the counts below are the
    // difference this series makes rather than a total in a shared tenant. It is the
    // only fixture in the suite that the shape refuses, so the difference is one.
    const auto before = market_series_identity_projector::project_missing(h.context());

    const auto refused =
        insert_without_identity(h.context(),
                                party,
                                "oresmd://ir/EUR?type=fixing&index=ibor&name=EURIBOR&tenor=6M",
                                "yield");

    const auto done = market_series_identity_projector::project_missing(h.context());

    CHECK(done.refused == before.refused + 1);
    // A refused series is not projected, so it is not counted as unguarded as well.
    CHECK(done.unstated == before.unstated);
    CHECK(identity_rows(h, refused) == 0);
}

TEST_CASE("a_series_in_a_family_no_shape_states_is_projected_and_counted",
          "[repository][series_identity][backfill]") {
    auto lg(make_logger(test_suite));

    database_helper h;
    const auto party = boost::uuids::random_generator{}();
    // The FX spot family is stated; a basis series is not, and the tolerance is what
    // lets the catalogue grow: the row is projected and the count says it was unguarded.
    // The quote is not the USD one the import test counts by URI, so the two fixtures
    // stay apart in a tenant they share.
    const auto before = market_series_identity_projector::project_missing(h.context());

    const auto unguarded =
        insert_without_identity(h.context(),
                                party,
                                "oresmd://fx/EUR?type=series&instrument=fx_spot&quote=rate&ccy=SEK",
                                "basis");

    const auto done = market_series_identity_projector::project_missing(h.context());

    CHECK(done.unstated == before.unstated + 1);
    CHECK(done.refused == before.refused);
    CHECK(identity_rows(h, unguarded) == 1);
}

TEST_CASE("a_backfill_for_one_party_leaves_the_other_partys_series_unprojected",
          "[repository][series_identity][backfill]") {
    auto lg(make_logger(test_suite));

    database_helper h;
    const auto first = boost::uuids::random_generator{}();
    const auto second = boost::uuids::random_generator{}();
    const auto curve = fresh_curve_id();
    const auto first_id = insert_without_identity(h.context(), first, zero_uri(curve));
    const auto second_id = insert_without_identity(h.context(), second, zero_uri(curve));

    market_series_identity_projector::project_missing(h.context(), first);

    CHECK(identity_rows(h, first_id) == 1);
    CHECK(identity_rows(h, second_id) == 0);

    market_series_identity_projector::project_missing(h.context());
    CHECK(identity_rows(h, second_id) == 1);
}

TEST_CASE("a_backfill_by_a_party_leaves_the_series_of_parties_it_cannot_see",
          "[repository][series_identity][backfill]") {
    auto lg(make_logger(test_suite));

    database_helper h;
    const auto seen = boost::uuids::random_generator{}();
    const auto unseen = boost::uuids::random_generator{}();
    const auto curve = fresh_curve_id();
    const auto seen_id = insert_without_identity(h.context(), seen, zero_uri(curve));
    const auto unseen_id = insert_without_identity(h.context(), unseen, zero_uri(curve));
    const auto as_seen = h.context().with_party(h.context().tenant_id(), seen, {seen}, "test");

    // The series table isolates by tenant and the identity table by party too, so
    // the party reads the other party's series but could not write its identity.
    CHECK_NOTHROW(market_series_identity_projector::project_missing(as_seen));

    CHECK(identity_rows(h, seen_id) == 1);
    CHECK(identity_rows(h, unseen_id) == 0);
}

TEST_CASE("a_backfill_leaves_the_system_tenants_series_to_the_system",
          "[repository][series_identity][backfill]") {
    auto lg(make_logger(test_suite));

    database_helper h;
    const auto system = h.context().with_tenant(ores::utility::uuid::tenant_id::system(), "test");
    const auto party = boost::uuids::random_generator{}();
    const auto shared = insert_without_identity(system, party, zero_uri(fresh_curve_id()));

    market_series_identity_projector::project_missing(system);
    REQUIRE(market_series_identity_repository{}
                .read_latest(system, std::vector<std::string>{shared})
                .size() == 1);

    // The tenant reads the shared series but not its identity row. A backfill
    // must leave it to the system: projecting it would collide with the row the
    // tenant cannot see.
    CHECK_NOTHROW(market_series_identity_projector::project_missing(h.context()));
    CHECK(identity_rows(h, shared) == 0);
}
