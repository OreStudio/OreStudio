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
#include "ores.database/service/tenant_context.hpp"
#include "ores.marketdata.api/datum/series_stream.hpp"
#include "ores.marketdata.api/domain/catalogue_ids.hpp"
#include "ores.marketdata.api/domain/tick_subjects.hpp"
#include "ores.marketdata.api/generators/feed_generator.hpp"
#include "ores.marketdata.api/generators/market_data_mapping_generator.hpp"
#include "ores.marketdata.api/generators/market_data_vendor_instrument_generator.hpp"
#include "ores.marketdata.api/generators/route_generator.hpp"
#include "ores.marketdata.api/generators/subscription_generator.hpp"
#include "ores.marketdata.api/messaging/operations_protocol.hpp"
#include "ores.marketdata.core/repository/feed_repository.hpp"
#include "ores.marketdata.core/repository/market_data_mapping_repository.hpp"
#include "ores.marketdata.core/repository/market_data_vendor_instrument_repository.hpp"
#include "ores.marketdata.core/repository/market_fixing_repository.hpp"
#include "ores.marketdata.core/repository/market_observation_repository.hpp"
#include "ores.marketdata.core/repository/market_series_repository.hpp"
#include "ores.marketdata.core/repository/route_repository.hpp"
#include "ores.marketdata.core/repository/subscription_repository.hpp"
#include "ores.marketdata.core/service/series_tick_reader.hpp"
#include "ores.marketdata.service/app/feed_ingest_loop.hpp"
#include "ores.marketdata.service/app/tick_writer.hpp"
#include "ores.nats/domain/wire_codec.hpp"
#include "ores.nats/service/client.hpp"
#include "ores.platform/environment/environment.hpp"
#include "ores.platform/time/datetime.hpp"
#include "ores.refdata.api/generators/party_generator.hpp"
#include "ores.refdata.core/repository/party_repository.hpp"
#include "ores.testing/make_generation_context.hpp"
#include "ores.testing/nats_options_helper.hpp"
#include "ores.testing/running_under_valgrind.hpp"
#include "ores.testing/scoped_database_helper.hpp"
#include <boost/uuid/uuid_generators.hpp>
#include <boost/uuid/uuid_io.hpp>
#include <algorithm>
#include <atomic>
#include <catch2/catch_test_macros.hpp>
#include <chrono>
#include <condition_variable>
#include <cstdlib>
#include <fstream>
#include <functional>
#include <iomanip>
#include <iostream>
#include <libpq-fe.h>
#include <memory>
#include <mutex>
#include <optional>
#include <set>
#include <span>
#include <stdexcept>
#include <string>
#include <thread>
#include <vector>

namespace {

using ores::marketdata::messaging::market_tick;
using ores::marketdata::repository::market_observation_repository;
using ores::marketdata::repository::market_series_repository;
using ores::marketdata::service::app::feed_ingest_loop;
using ores::marketdata::service::app::tick_drop;
using ores::refdata::repository::party_repository;
using ores::testing::scoped_database_helper;

const std::string bound_prefix = "bound-";
const std::string other_prefix = "other-";
const std::string tick_value = "1.0845";

/**
 * A tag unique to this run. The suite reuses its tenant, so a source name or a
 * series identity that repeated would let an earlier run's route answer for
 * this one; the identity under test is therefore drawn per run.
 */
std::string run_tag() {
    static boost::uuids::random_generator uuid;
    auto hex = boost::uuids::to_string(uuid());
    hex.erase(std::remove(hex.begin(), hex.end(), '-'), hex.end());
    return hex.substr(0, 8);
}

/**
 * The quote URI of one run's own FX spot datum, so every read below is scoped
 * to the series this run creates rather than to whatever else the suite's
 * tenant happens to hold.
 */
std::string app_feed_ingest_loop_eur_usd_spot() {
    const auto tag = run_tag();
    const auto code = [&](std::size_t offset) {
        return "AA" + tag.substr(offset, 4) + "A";
    };
    return "oresmd://fx/" + code(0) + "?type=quote&instrument=fx_spot&quote=rate&ccy=" + code(4);
}

/**
 * The series URI of @p quote_uri's datum: the same key with the series quote
 * type. A spot's key carries the currency pair the point does, so only the
 * type field differs.
 */
std::string series_uri(const std::string& quote_uri) {
    auto uri = quote_uri;
    const std::string quote_type = "type=quote";
    uri.replace(uri.find(quote_type), quote_type.size(), "type=series");
    return uri;
}

/**
 * One test tenant's fixture: a party of its own, a helper that writes the
 * catalogue source, the subscription and the route that make the party consume
 * it, and the NATS client the loop is built around.
 */
struct app_feed_ingest_loop_fixture {
    scoped_database_helper h;
    ores::utility::generation::generation_context gen = ores::testing::make_generation_context(h);
    ores::nats::service::client nats{ores::testing::make_nats_options()};
    boost::uuids::uuid party_id;

    app_feed_ingest_loop_fixture() {
        // The rows of a test belong to a tenant of its own, never the system
        // tenant: a system-tenant test would hide a policy that reads nothing
        // in a real tenant, which is the defect of 2026-10-23.
        REQUIRE(h.tenant_id().to_string() !=
                ores::database::service::tenant_context::system_tenant_id);
        auto party = ores::refdata::generators::generate_synthetic_party(gen);
        const auto existing = party_repository{}.read_latest(h.context());
        if (!existing.empty())
            party.parent_party_id = existing.front().id;
        party_repository{}.write(h.context(), party);
        party_id = party.id;
    }

    ~app_feed_ingest_loop_fixture() {
        nats.disconnect();
    }

    void connect() {
        nats.connect();
        REQUIRE(nats.is_connected());
    }

    /// A party of the test tenant, child of the first one, so a source has two consumers.
    boost::uuids::uuid add_party() {
        auto party = ores::refdata::generators::generate_synthetic_party(gen);
        const auto existing = party_repository{}.read_latest(h.context());
        if (!existing.empty())
            party.parent_party_id = existing.front().id;
        party_repository{}.write(h.context(), party);
        return party.id;
    }

    void route(const std::string& source) {
        route(source, party_id);
    }

    /// The catalogue feed named @p source, written once, whatever the number of parties routed
    /// to it. The catalogue belongs to the system tenant, which is the only tenant the ingest
    /// loop reads it from.
    ores::marketdata::domain::feed catalogue_feed(const std::string& source) {
        using namespace ores::marketdata;
        const auto system_ctx =
            ores::database::service::tenant_context::with_system_tenant(h.context());
        auto sources = repository::feed_repository{}.read_latest(system_ctx);
        const auto found = std::ranges::find(sources, source, &domain::feed::name);
        auto src = found != sources.end() ? *found : domain::feed{};
        if (found == sources.end()) {
            src = generators::generate_synthetic_feed(gen);
            src.name = source;
            src.publisher_code = "ore";
            src.session_code = "synthetic-local";
            src.is_default = false;
            src.tenant_id = ores::utility::uuid::tenant_id::from_string(
                                ores::database::service::tenant_context::system_tenant_id)
                                .value();
            src.modified_by = h.db_user();
            src.performed_by = h.db_user();
            src.change_reason_code = "system.test";
            src.change_commentary = "Route fixture source";
            repository::feed_repository{}.write(system_ctx, src);
        }
        return src;
    }

    /// The wildcard that covers every tick the feed named @p source carries.
    std::string feed_ticks(const std::string& source) {
        return std::string(ores::marketdata::messaging::market_tick::nats_subject) + ".ore." +
               boost::uuids::to_string(catalogue_feed(source).id) + ".>";
    }

    void route(const std::string& source, const boost::uuids::uuid& routed_party) {
        using namespace ores::marketdata;
        const auto src = catalogue_feed(source);

        auto sub = generators::generate_synthetic_subscription(gen);
        sub.tenant_id = h.tenant_id();
        sub.party_id = routed_party;
        sub.provider_code = "ore";
        sub.display = true;
        sub.modified_by = h.db_user();
        sub.performed_by = h.db_user();
        sub.change_reason_code = "system.test";
        sub.change_commentary = "Route fixture subscription";
        repository::subscription_repository{}.write(h.context(), sub);

        auto r = generators::generate_synthetic_route(gen);
        r.tenant_id = h.tenant_id();
        r.party_id = routed_party;
        r.publisher_code = "ore";
        r.asset_class = "fx";
        r.feed_id = src.id;
        r.modified_by = h.db_user();
        r.performed_by = h.db_user();
        r.change_reason_code = "system.test";
        r.change_commentary = "Route fixture";
        repository::route_repository{}.write(h.context(), r);
    }

    /// Maps the vendor id @p external_id of the provider ore to @p oresmd_uri, as the
    /// catalogue does for a vendor's instrument.
    void map(const std::string& external_id, const std::string& oresmd_uri) {
        using namespace ores::marketdata;
        const auto system_ctx =
            ores::database::service::tenant_context::with_system_tenant(h.context());
        const auto system_tenant = ores::utility::uuid::tenant_id::from_string(
                                       ores::database::service::tenant_context::system_tenant_id)
                                       .value();
        auto instrument = generators::generate_synthetic_market_data_vendor_instrument(gen);
        instrument.tenant_id = system_tenant;
        instrument.provider_code = "ore";
        instrument.id_scheme = "test";
        instrument.external_id = external_id;
        instrument.field = "rate";
        instrument.modified_by = h.db_user();
        instrument.performed_by = h.db_user();
        instrument.change_reason_code = "system.test";
        instrument.change_commentary = "Fixing fixture instrument";
        repository::market_data_vendor_instrument_repository{}.write(system_ctx, instrument);

        auto mapping = generators::generate_synthetic_market_data_mapping(gen);
        mapping.tenant_id = system_tenant;
        mapping.vendor_instrument_id = instrument.id;
        mapping.oresmd_uri = oresmd_uri;
        mapping.effective_from = std::chrono::system_clock::now() - std::chrono::hours(24 * 365);
        mapping.effective_to.reset();
        mapping.modified_by = h.db_user();
        mapping.performed_by = h.db_user();
        mapping.change_reason_code = "system.test";
        mapping.change_commentary = "Fixing fixture mapping";
        repository::market_data_mapping_repository{}.write(system_ctx, mapping);
    }

    std::vector<ores::marketdata::domain::market_series> series_for(const std::string& quote_uri) {
        return series_for(quote_uri, party_id);
    }

    std::vector<ores::marketdata::domain::market_series>
    series_for(const std::string& quote_uri, const boost::uuids::uuid& owner) {
        return market_series_repository{}.read_latest_by_key(
            h.context(), series_uri(quote_uri), "ore", boost::uuids::to_string(owner));
    }
};

/// The stream that holds the ticks of @p series, as the transcript of a row prints it.
std::string stream_text_of(const ores::marketdata::domain::market_series& series) {
    return boost::uuids::to_string(
        ores::marketdata::datum::stream_id(series.provider_code, series.oresmd_uri));
}

market_tick tick_from(const std::string& source, const std::string& oresmd_uri) {
    market_tick t;
    t.oresmd_uri = oresmd_uri;
    t.value = tick_value;
    t.source = source;
    t.observation_time = std::chrono::system_clock::now();
    return t;
}

/// A setting of the process environment, read through the platform provider.
///
/// Reaching the CRT's getenv directly is deprecated on Windows and the build
/// treats that as an error, and the provider is the one place that knows how
/// each platform is asked.
std::optional<std::string> env_setting(const std::string& name) {
    return ores::platform::environment::environment::get_value(name);
}

/// The login the deployment keeps beside the marketdata service's role: it
/// starts as that role, so a read here runs under the service's own grants
/// without the test process holding a service password.
std::string fixture_user() {
    return env_setting("ORES_MARKETDATA_SERVICE_DB_USER").value_or("") + "_test";
}

/// One value of @p sql_text, read from the tick table as the marketdata service. The table
/// carries no tenant and no party, so no session setting changes what this read finds.
std::string tick_scalar(const std::string& sql_text) {
    const auto info = "host=" + env_setting("ORES_TEST_DB_HOST").value_or("") +
                      " dbname=" + env_setting("ORES_TEST_DB_DATABASE").value_or("") +
                      " user=" + fixture_user() +
                      " password=" + env_setting("ORES_TEST_DB_PASSWORD").value_or("");
    std::unique_ptr<PGconn, decltype(&PQfinish)> conn(PQconnectdb(info.c_str()), &PQfinish);
    REQUIRE(PQstatus(conn.get()) == CONNECTION_OK);
    const auto run = [&](const std::string& sql) {
        std::unique_ptr<PGresult, decltype(&PQclear)> r(PQexec(conn.get(), sql.c_str()), &PQclear);
        REQUIRE((PQresultStatus(r.get()) == PGRES_COMMAND_OK ||
                 PQresultStatus(r.get()) == PGRES_TUPLES_OK));
        return PQntuples(r.get()) > 0 ? std::string(PQgetvalue(r.get(), 0, 0)) : std::string();
    };
    return run(sql_text);
}

std::string tick_rows_of(const std::string& stream) {
    return tick_scalar("select count(*) from ores_marketdata_ticks_tbl where stream_id = '" +
                       stream + "'");
}

/// The options of the writer of the tick table as the environment configures them, or nothing
/// when the role is not set.
std::optional<ores::marketdata::service::app::tick_writer_options> writer_options() {
    const auto user = env_setting("ORES_MARKETDATA_SERVICE_WRITER_DB_USER");
    const auto password = env_setting("ORES_MARKETDATA_SERVICE_WRITER_DB_PASSWORD");
    if (!user || !password || !env_setting("ORES_MARKETDATA_SERVICE_DB_USER"))
        return std::nullopt;
    return ores::marketdata::service::app::tick_writer_options{
        .user = *user,
        .password = *password,
        .host = env_setting("ORES_TEST_DB_HOST").value_or("localhost"),
        .database = env_setting("ORES_TEST_DB_DATABASE").value_or("")};
}

/// The writer of the tick table as the environment configures it, or nothing when the role is
/// not set. The loop stores nothing without it.
std::shared_ptr<ores::marketdata::service::app::tick_writer> make_writer() {
    const auto options = writer_options();
    if (!options)
        return nullptr;
    return std::make_shared<ores::marketdata::service::app::tick_writer>(*options);
}

}

TEST_CASE("a_routed_tick_writes_the_series_and_the_tick", "[app][feed_ingest_loop]") {
    auto writer = make_writer();
    if (!writer)
        SKIP("The tick writer role is not configured");
    app_feed_ingest_loop_fixture f;
    const auto bound_source = bound_prefix + run_tag();
    const auto quote_uri = app_feed_ingest_loop_eur_usd_spot();
    f.route(bound_source);
    f.connect();

    // The loop is built but never started: no subscription is opened, so
    // handle_tick is the store path under test rather than the wire. refresh()
    // builds the consumers from the route above, exactly as start() does.
    feed_ingest_loop loop(f.nats, f.h.context(), nullptr, writer);
    loop.refresh();

    const auto tick = tick_from(bound_source, quote_uri);
    const auto outcome = loop.handle_tick(tick);
    REQUIRE_FALSE(outcome.has_value());

    const auto series = f.series_for(quote_uri);
    REQUIRE(series.size() == 1);
    CHECK(series.front().oresmd_uri == series_uri(quote_uri));
    CHECK(series.front().provider_code == "ore");
    CHECK(series.front().series_subclass == "spot");
    CHECK(series.front().tenant_id.to_string() == f.h.tenant_id().to_string());
    CHECK(boost::uuids::to_string(series.front().party_id) == boost::uuids::to_string(f.party_id));

    // One row, not one for each date: the close of the last business day is a question for
    // the reader, and no row answers it.
    const auto party = boost::uuids::to_string(f.party_id);
    const auto stream = stream_text_of(series.front());
    CHECK(tick_rows_of(stream) == "1");

    // The reader finds the tick under the datum URI the feed sent.
    const auto owner =
        f.h.context().with_party(f.h.tenant_id(), f.party_id, {f.party_id}, f.h.db_user());
    const auto points = market_observation_repository{}.read_as_of(
        owner, series.front().id, tick.observation_time + std::chrono::minutes(1));
    REQUIRE(points.size() == 1);
    CHECK(points.front().oresmd_uri == quote_uri);
    CHECK(points.front().value == tick_value);
    CHECK(std::chrono::abs(points.front().observation_datetime - tick.observation_time) <
          std::chrono::milliseconds(1));
    CHECK(boost::uuids::to_string(points.front().party_id) == party);
}

TEST_CASE("a_tick_from_a_source_the_catalogue_does_not_name_is_dropped_and_writes_nothing",
          "[app][feed_ingest_loop]") {
    app_feed_ingest_loop_fixture f;
    const auto bound_source = bound_prefix + run_tag();
    const auto other_source = other_prefix + run_tag();
    const auto quote_uri = app_feed_ingest_loop_eur_usd_spot();
    f.route(other_source);
    f.connect();

    feed_ingest_loop loop(f.nats, f.h.context());
    loop.refresh();

    const auto outcome = loop.handle_tick(tick_from(bound_source, quote_uri));
    REQUIRE(outcome.has_value());
    CHECK(*outcome == tick_drop::unknown_source);

    CHECK(f.series_for(quote_uri).empty());
}

TEST_CASE("a_tick_published_on_the_wire_reaches_the_store", "[app][feed_ingest_loop]") {
    app_feed_ingest_loop_fixture f;
    const auto bound_source = bound_prefix + run_tag();
    const auto quote_uri = app_feed_ingest_loop_eur_usd_spot();
    f.route(bound_source);
    f.connect();

    // Started, the loop subscribes as the service does, so the tick travels the
    // wire: a subscription on the wrong subject drops every tick unseen.
    feed_ingest_loop loop(f.nats, f.h.context());
    loop.start();

    const auto subject = ores::marketdata::domain::synthetic_tick_subject_for(bound_source);
    const auto payload =
        ores::nats::default_wire_codec().encode(tick_from(bound_source, quote_uri));
    const auto deadline = std::chrono::steady_clock::now() + std::chrono::seconds(15);
    while (f.series_for(quote_uri).empty() && std::chrono::steady_clock::now() < deadline) {
        f.nats.publish(subject, payload);
        std::this_thread::sleep_for(std::chrono::milliseconds(250));
    }

    REQUIRE(f.series_for(quote_uri).size() == 1);
}

TEST_CASE("a_batch_of_ticks_stores_every_datum_and_keeps_the_last_of_a_repeated_key",
          "[app][feed_ingest_loop]") {
    auto writer = make_writer();
    if (!writer)
        SKIP("The tick writer role is not configured");
    app_feed_ingest_loop_fixture f;
    const auto bound_source = bound_prefix + run_tag();
    const auto first_uri = app_feed_ingest_loop_eur_usd_spot();
    const auto second_uri = app_feed_ingest_loop_eur_usd_spot();
    f.route(bound_source);
    f.connect();

    feed_ingest_loop loop(f.nats, f.h.context(), nullptr, writer);
    loop.refresh();

    // Two ticks of one datum with one observation time make one row. The second is the one
    // the store keeps.
    auto repeated = tick_from(bound_source, first_uri);
    auto latest = repeated;
    latest.value = "1.0999";
    const auto other = tick_from(bound_source, second_uri);

    const auto outcomes = loop.handle_batch({repeated, latest, other});
    REQUIRE(outcomes.size() == 3);
    for (const auto& outcome : outcomes)
        CHECK_FALSE(outcome.has_value());

    const auto owner =
        f.h.context().with_party(f.h.tenant_id(), f.party_id, {f.party_id}, f.h.db_user());
    const auto first_series = f.series_for(first_uri);
    REQUIRE(first_series.size() == 1);
    CHECK(tick_rows_of(stream_text_of(first_series.front())) == "1");
    const auto first_points = market_observation_repository{}.read_as_of(
        owner, first_series.front().id, repeated.observation_time + std::chrono::minutes(1));
    REQUIRE(first_points.size() == 1);
    CHECK(first_points.front().value == "1.0999");

    const auto second_series = f.series_for(second_uri);
    REQUIRE(second_series.size() == 1);
    CHECK(tick_rows_of(stream_text_of(second_series.front())) == "1");
}

TEST_CASE("a_tick_is_accepted_and_not_stored_when_the_store_does_not_answer",
          "[app][feed_ingest_loop]") {
    app_feed_ingest_loop_fixture f;
    const auto bound_source = bound_prefix + run_tag();
    const auto quote_uri = app_feed_ingest_loop_eur_usd_spot();
    f.route(bound_source);
    f.connect();

    auto unreachable = std::make_shared<ores::marketdata::service::app::tick_writer>(
        ores::marketdata::service::app::tick_writer_options{.user = "nobody",
                                                            .password = "none",
                                                            .host = "127.0.0.1",
                                                            .database = "none",
                                                            .port = 1});
    feed_ingest_loop loop(f.nats, f.h.context(), nullptr, unreachable);
    loop.refresh();

    CHECK_FALSE(loop.handle_tick(tick_from(bound_source, quote_uri)).has_value());
    CHECK_FALSE(loop.handle_tick(tick_from(bound_source, quote_uri)).has_value());

    const auto series = f.series_for(quote_uri);
    REQUIRE(series.size() == 1);
    CHECK(tick_rows_of(stream_text_of(series.front())) == "0");
}

TEST_CASE("a_started_loop_can_be_destroyed_while_ticks_arrive", "[app][feed_ingest_loop]") {
    app_feed_ingest_loop_fixture f;
    const auto bound_source = bound_prefix + run_tag();
    const auto quote_uri = app_feed_ingest_loop_eur_usd_spot();
    f.route(bound_source);
    f.connect();

    auto loop = std::make_unique<feed_ingest_loop>(f.nats, f.h.context());
    loop->start();

    const auto subject = ores::marketdata::domain::synthetic_tick_subject_for(bound_source);
    std::atomic<bool> stop{false};
    std::thread publisher([&] {
        while (!stop.load()) {
            f.nats.publish(
                subject,
                ores::nats::default_wire_codec().encode(tick_from(bound_source, quote_uri)));
            std::this_thread::sleep_for(std::chrono::milliseconds(2));
        }
    });

    std::this_thread::sleep_for(std::chrono::milliseconds(300));
    // The loop goes while the publisher still sends. A callback that ran after the queue
    // was gone would crash here.
    loop.reset();
    std::this_thread::sleep_for(std::chrono::milliseconds(100));
    stop.store(true);
    publisher.join();
    SUCCEED();
}

TEST_CASE("a_stored_tick_is_copied_to_the_tick_table_on_the_stream_of_its_series",
          "[app][feed_ingest_loop]") {
    auto writer = make_writer();
    if (!writer)
        SKIP("The tick writer role is not configured");

    app_feed_ingest_loop_fixture f;
    const auto bound_source = bound_prefix + run_tag();
    const auto quote_uri = app_feed_ingest_loop_eur_usd_spot();
    f.route(bound_source);
    f.connect();

    feed_ingest_loop loop(f.nats, f.h.context(), nullptr, writer);
    loop.refresh();

    REQUIRE_FALSE(loop.handle_tick(tick_from(bound_source, quote_uri)).has_value());

    const auto series = f.series_for(quote_uri);
    REQUIRE(series.size() == 1);

    CHECK(tick_rows_of(stream_text_of(series.front())) == "1");
    CHECK(tick_rows_of(boost::uuids::to_string(
              ores::marketdata::datum::stream_id("ore", "oresmd://test/no-such-series"))) == "0");
}

TEST_CASE("the_ticks_of_a_datum_with_a_coordinate_are_copied_under_its_coordinate_number",
          "[app][feed_ingest_loop]") {
    auto writer = make_writer();
    if (!writer)
        SKIP("The tick writer role is not configured");

    app_feed_ingest_loop_fixture f;
    const auto bound_source = bound_prefix + run_tag();
    const auto name = "A" + run_tag().substr(0, 5) + "A";
    const auto cds_series = "oresmd://credit/" + name +
                            "?type=quote&instrument=cds&quote=credit_spread&seniority=SNRFOR&"
                            "ccy=USD&doc_clause=XR14";
    const auto cds = [&](const std::string& term) {
        return cds_series + "&term=" + term;
    };
    f.route(bound_source);
    f.connect();

    feed_ingest_loop loop(f.nats, f.h.context(), nullptr, writer);
    loop.refresh();

    REQUIRE_FALSE(loop.handle_tick(tick_from(bound_source, cds("5Y"))).has_value());
    REQUIRE_FALSE(loop.handle_tick(tick_from(bound_source, cds("10Y"))).has_value());
    REQUIRE_FALSE(loop.handle_tick(tick_from(bound_source, cds("5Y"))).has_value());

    const auto series = f.series_for(cds_series);
    REQUIRE(series.size() == 1);
    const auto stream = stream_text_of(series.front());

    CHECK(tick_rows_of(stream) == "3");
    CHECK(tick_scalar("select count(distinct coord) from ores_marketdata_ticks_tbl "
                      "where coord > 0 and stream_id = '" +
                      stream + "'") == "2");
    CHECK(tick_scalar("select count(*) from ores_marketdata_tick_coords_tbl where stream_id = '" +
                      stream + "'") == "2");
}

// The burst measurements below are hidden: they write about a million rows to the database of
// the environment, and they delete them again. Run them by their tag:
//   ores.marketdata.service.tests "[burst]"
// Each prints RESULT lines. A burst of 60,000 ticks fits the 65,536 places of the queue, so no
// tick is dropped for lack of room, and the one tick of each datum that follows a warm-up
// finds its series, its coordinate number and its binding in the caches.

namespace {

constexpr std::size_t burst_datums = 200;

/// A setting of the environment, or @p fallback when it is not set. A profiler run stays short
/// with fewer ticks and one repetition.
std::size_t burst_setting(const std::string& name, std::size_t fallback) {
    const auto value = env_setting(name);
    return value ? static_cast<std::size_t>(std::stoull(*value)) : fallback;
}

const std::size_t burst_ticks = burst_setting("ORES_BURST_TICKS", 60000);
const int burst_repetitions = static_cast<int>(burst_setting("ORES_BURST_REPETITIONS", 5));

using burst_clock = std::chrono::steady_clock;

std::vector<std::string> burst_uris() {
    const std::string hex = "0123456789abcdef";
    const auto code = [&](std::size_t i) {
        return std::string{"AAAAA"} + hex[i] + "A";
    };
    std::vector<std::string> uris;
    for (std::size_t unit = 0; unit < 16 && uris.size() < burst_datums; ++unit)
        for (std::size_t ccy = 0; ccy < 16 && uris.size() < burst_datums; ++ccy)
            if (unit != ccy)
                uris.push_back("oresmd://fx/" + code(unit) +
                               "?type=quote&instrument=fx_spot&quote=rate&ccy=" + code(ccy));
    return uris;
}

/// A connection of the marketdata service role, which the grants let read the shared tick table.
/// It answers the one question the measurements ask.
class burst_reader {
public:
    burst_reader()
        : conn_(PQconnectdb(connection_info().c_str()), &PQfinish) {
        REQUIRE(PQstatus(conn_.get()) == CONNECTION_OK);
    }

    /// Whether the tick of @p stream at @p ts is in the table. One index probe.
    bool has(const std::string& stream, std::chrono::system_clock::time_point ts) {
        return run("select 1 from ores_marketdata_ticks_tbl where stream_id = '" + stream +
                   "' and ts = '" + ores::platform::time::datetime::to_iso8601_utc(ts) + "'") ==
               "1";
    }

    /// The rows of @p streams at or after @p ts. The table is shared, so every count states the
    /// streams the run wrote and never every row of the store.
    std::size_t count_since(const std::vector<std::string>& streams,
                            std::chrono::system_clock::time_point ts) {
        std::string in;
        for (const auto& s : streams)
            in += (in.empty() ? "" : ",") + ("'" + s + "'");
        return std::stoull(run("select count(*) from ores_marketdata_ticks_tbl where ts >= '" +
                               ores::platform::time::datetime::to_iso8601_utc(ts) +
                               "' and stream_id in (" + in + ")"));
    }

private:
    static std::string env(const std::string& name) {
        return env_setting(name).value_or("");
    }
    static std::string connection_info() {
        return "host=" + env("ORES_TEST_DB_HOST") + " dbname=" + env("ORES_TEST_DB_DATABASE") +
               " user=" + fixture_user() + " password=" + env("ORES_TEST_DB_PASSWORD");
    }
    std::string run(const std::string& sql) {
        std::unique_ptr<PGresult, decltype(&PQclear)> r(PQexec(conn_.get(), sql.c_str()), &PQclear);
        REQUIRE((PQresultStatus(r.get()) == PGRES_COMMAND_OK ||
                 PQresultStatus(r.get()) == PGRES_TUPLES_OK));
        return PQntuples(r.get()) > 0 ? std::string(PQgetvalue(r.get(), 0, 0)) : std::string();
    }

    std::unique_ptr<PGconn, decltype(&PQfinish)> conn_;
};

/// Deletes the rows a measurement wrote, as the DDL user, who owns the tables. The ticks a run
/// wrote are the ones from its own start on, and the dictionary rows are the ones of the streams
/// the run named.
struct burst_cleanup {
    std::vector<std::string> streams;
    std::chrono::system_clock::time_point since = std::chrono::system_clock::now();
    ~burst_cleanup() {
        const auto user = env_setting("ORES_DB_DDL_USER");
        const auto password = env_setting("ORES_DB_DDL_PASSWORD");
        if (!user || !password) {
            std::cout << "RESULT cleanup skipped: no DDL user, rows of " << streams.size()
                      << " stream(s) remain" << std::endl;
            return;
        }
        const std::string info = std::string("host=") +
                                 env_setting("ORES_TEST_DB_HOST").value_or("") +
                                 " dbname=" + env_setting("ORES_TEST_DB_DATABASE").value_or("") +
                                 " user=" + *user + " password=" + *password;
        std::unique_ptr<PGconn, decltype(&PQfinish)> conn(PQconnectdb(info.c_str()), &PQfinish);
        if (PQstatus(conn.get()) != CONNECTION_OK)
            return;
        if (streams.empty())
            return;
        const auto from = ores::platform::time::datetime::to_iso8601_utc(since);
        std::string in;
        for (const auto& s : streams)
            in += (in.empty() ? "" : ",") + ("'" + s + "'");
        // The table is shared with every other run, so the delete names this run's streams.
        const std::vector<std::string> statements{
            "delete from ores_marketdata_ticks_tbl where ts >= '" + from + "' and stream_id in (" +
                in + ")",
            "delete from ores_marketdata_tick_coords_tbl where stream_id in (" + in + ")"};
        for (const auto& statement : statements) {
            std::unique_ptr<PGresult, decltype(&PQclear)> r(PQexec(conn.get(), statement.c_str()),
                                                            &PQclear);
        }
    }
};

/// One datum of the burst, with the stream the loop wrote it on.
struct burst_set {
    std::vector<std::string> uris;
    std::vector<std::string> streams;
};

/// Sends one tick for each datum and waits until every series exists and holds its tick, so that
/// the caches of the loop are warm. The ticks of the burst follow later.
burst_set warm_up(app_feed_ingest_loop_fixture& f,
                  const std::string& source,
                  burst_reader& reader,
                  const std::function<void(const std::vector<market_tick>&)>& send) {
    burst_set set;
    set.uris = burst_uris();
    std::vector<market_tick> warm;
    for (const auto& uri : set.uris)
        warm.push_back(tick_from(source, uri));
    send(warm);

    const auto deadline = burst_clock::now() + std::chrono::seconds(120);
    for (std::size_t i = 0; i < set.uris.size(); ++i) {
        for (;;) {
            const auto found = f.series_for(set.uris[i]);
            if (!found.empty() &&
                reader.has(stream_text_of(found.front()), warm[i].observation_time)) {
                set.streams.push_back(stream_text_of(found.front()));
                break;
            }
            REQUIRE(burst_clock::now() < deadline);
            std::this_thread::sleep_for(std::chrono::milliseconds(20));
        }
    }
    return set;
}

void report(const std::string& what, int rep, std::size_t rows, double seconds) {
    std::cout << "RESULT " << what << " run " << rep << ": " << rows << " rows in " << std::fixed
              << std::setprecision(3) << seconds << " s = " << std::setprecision(0)
              << static_cast<double>(rows) / seconds << " rows per second" << std::endl;
}

/// The ticks that the loop published, each with the time it arrived. The callback only copies
/// the message, so it does not slow the drain that a test times. The ticks are decoded later.
class feed_tap final {
public:
    feed_tap(app_feed_ingest_loop_fixture& f, const std::string& wildcard)
        : sub_(f.nats.subscribe(wildcard, [this](ores::nats::message msg) {
            const auto at = std::chrono::system_clock::now();
            std::lock_guard lock(mu_);
            seen_.emplace_back(at, std::move(msg.data));
        })) {}

    std::size_t count() const {
        std::lock_guard lock(mu_);
        return seen_.size();
    }

    /// Waits until no tick has arrived for @p quiet, or for a minute at most.
    void wait_for_quiet(std::chrono::milliseconds quiet) const {
        const auto deadline = burst_clock::now() + std::chrono::seconds(60);
        auto last = count();
        auto last_change = burst_clock::now();
        while (burst_clock::now() < deadline && burst_clock::now() - last_change < quiet) {
            std::this_thread::sleep_for(std::chrono::milliseconds(20));
            if (const auto now = count(); now != last) {
                last = now;
                last_change = burst_clock::now();
            }
        }
    }

    /// The value of each published tick, in the order the ticks arrived.
    std::vector<double> values() const {
        std::vector<double> out;
        std::lock_guard lock(mu_);
        for (const auto& entry : seen_) {
            const auto tick = ores::nats::default_wire_codec().decode<market_tick>(entry.second);
            if (tick.has_value())
                out.push_back(std::stod(tick->value));
        }
        return out;
    }

    /// The age of each tick observed at or after @p since, in milliseconds, at the time it arrived.
    std::vector<double> ages_ms(std::chrono::system_clock::time_point since) const {
        std::vector<double> ages;
        std::lock_guard lock(mu_);
        for (const auto& [at, data] : seen_) {
            const auto tick = ores::nats::default_wire_codec().decode<market_tick>(data);
            if (tick.has_value() && tick->observation_time >= since)
                ages.push_back(
                    std::chrono::duration<double, std::milli>(at - tick->observation_time).count());
        }
        return ages;
    }

private:
    mutable std::mutex mu_;
    std::vector<std::pair<std::chrono::system_clock::time_point, std::vector<std::byte>>> seen_;
    ores::nats::service::subscription sub_;
};

/// What one run of the serial or the pipelined loop measured.
struct sample_result {
    double rows_per_second = 0;
    std::vector<double> burst_ages_ms;
    std::vector<double> stream_ages_ms;
};

void report_ages(const std::string& what, int rep, std::vector<double> ages, std::size_t sent) {
    std::sort(ages.begin(), ages.end());
    const auto at = [&](double q) {
        return ages.empty() ? 0.0 : ages[static_cast<std::size_t>(q * (ages.size() - 1))];
    };
    std::cout << "RESULT age at publish, " << what << " run " << rep << ": " << ages.size()
              << " of " << sent << " published, median " << std::fixed << std::setprecision(1)
              << at(0.5) << " ms, p99 " << at(0.99) << " ms, max " << at(1.0) << " ms" << std::endl;
}

}

TEST_CASE("burst_a_bare_copy_of_the_tick_writer", "[.][burst]") {
    auto writer = make_writer();
    if (!writer)
        SKIP("The tick writer role is not configured");
    app_feed_ingest_loop_fixture f;
    burst_cleanup cleanup;
    burst_reader reader;

    const auto stream = boost::uuids::to_string(boost::uuids::random_generator{}());
    cleanup.streams = {stream};
    const auto source =
        boost::uuids::to_string(ores::marketdata::domain::catalogue_ids::ore_derived_feed_id());
    for (int rep = 1; rep <= burst_repetitions; ++rep) {
        const auto base = std::chrono::system_clock::now();
        std::vector<ores::marketdata::service::app::tick_row> rows(burst_ticks);
        for (std::size_t i = 0; i < burst_ticks; ++i) {
            rows[i].stream_id = stream;
            rows[i].feed_id = source;
            rows[i].ts = base + std::chrono::microseconds(i);
            rows[i].coord = 1;
            rows[i].value = 999.0;
        }
        const auto start = burst_clock::now();
        writer->write(rows);
        const auto seconds = std::chrono::duration<double>(burst_clock::now() - start).count();
        CHECK(reader.count_since({stream}, base) == burst_ticks);
        report("copy of the tick writer", rep, burst_ticks, seconds);
    }
}

TEST_CASE("burst_the_store_path_of_the_loop_without_nats", "[.][burst]") {
    auto writer = make_writer();
    if (!writer)
        SKIP("The tick writer role is not configured");
    app_feed_ingest_loop_fixture f;
    burst_cleanup cleanup;
    const auto source = bound_prefix + run_tag();
    f.route(source);
    f.connect();
    burst_reader reader;

    feed_ingest_loop loop(f.nats, f.h.context(), nullptr, writer);
    loop.refresh();
    const auto set = warm_up(f, source, reader, [&](const std::vector<market_tick>& ticks) {
        loop.handle_batch(ticks);
    });
    cleanup.streams = set.streams;

    // The loop takes at most 20,000 ticks in a batch, so the burst goes in chunks of that size.
    constexpr std::size_t chunk = 20000;
    for (int rep = 1; rep <= burst_repetitions; ++rep) {
        const auto base = std::chrono::system_clock::now();
        std::vector<market_tick> ticks;
        ticks.reserve(burst_ticks);
        for (std::size_t i = 0; i < burst_ticks; ++i) {
            auto tick = tick_from(source, set.uris[i % set.uris.size()]);
            tick.observation_time = base + std::chrono::microseconds(i);
            ticks.push_back(std::move(tick));
        }
        const auto start = burst_clock::now();
        for (std::size_t from = 0; from < burst_ticks; from += chunk)
            loop.handle_batch(std::vector<market_tick>(
                ticks.begin() + from, ticks.begin() + std::min(from + chunk, burst_ticks)));
        const auto seconds = std::chrono::duration<double>(burst_clock::now() - start).count();
        CHECK(reader.count_since(set.streams, base) == burst_ticks);
        report("store path of the loop", rep, burst_ticks, seconds);
    }
}

TEST_CASE("burst_through_nats_and_the_worker_of_the_loop", "[.][burst]") {
    auto writer = make_writer();
    if (!writer)
        SKIP("The tick writer role is not configured");
    app_feed_ingest_loop_fixture f;
    burst_cleanup cleanup;
    const auto source = bound_prefix + run_tag();
    f.route(source);
    f.connect();
    burst_reader reader;

    // Started, the loop subscribes as the service does, and its worker thread takes the batches.
    feed_ingest_loop loop(f.nats, f.h.context(), nullptr, writer);
    loop.start();
    const auto subject = ores::marketdata::domain::synthetic_tick_subject_for(source);
    const auto publish = [&](const market_tick& tick) {
        f.nats.publish(subject, ores::nats::default_wire_codec().encode(tick));
    };
    const auto set = warm_up(f, source, reader, [&](const std::vector<market_tick>& ticks) {
        for (const auto& tick : ticks)
            publish(tick);
    });
    cleanup.streams = set.streams;

    for (int rep = 1; rep <= burst_repetitions; ++rep) {
        const auto base = std::chrono::system_clock::now();
        const auto start = burst_clock::now();
        std::chrono::system_clock::time_point last_ts;
        std::size_t last_datum = 0;
        for (std::size_t i = 0; i < burst_ticks; ++i) {
            auto tick = tick_from(source, set.uris[i % set.uris.size()]);
            publish(tick);
            last_ts = tick.observation_time;
            last_datum = i % set.uris.size();
        }
        const auto published = std::chrono::duration<double>(burst_clock::now() - start).count();

        // One worker stores the batches in order, so the last tick is the last row to appear.
        const auto deadline = start + std::chrono::seconds(60);
        bool done = false;
        while (burst_clock::now() < deadline &&
               !(done = reader.has(set.streams[last_datum], last_ts)))
            std::this_thread::sleep_for(std::chrono::milliseconds(2));
        const auto seconds = std::chrono::duration<double>(burst_clock::now() - start).count();
        std::cout << "RESULT hand-over to the nats client run " << rep << ": " << burst_ticks
                  << " ticks in " << std::fixed << std::setprecision(3) << published << " s"
                  << std::endl;
        REQUIRE(done);
        const auto stored = reader.count_since(set.streams, base);
        CHECK(stored == burst_ticks);
        report("drain through nats and the worker", rep, stored, seconds);
        std::this_thread::sleep_for(std::chrono::seconds(1));
    }
}

TEST_CASE("burst_serial_against_pipelined_through_nats", "[.][burst]") {
    auto writer = make_writer();
    if (!writer)
        SKIP("The tick writer role is not configured");
    app_feed_ingest_loop_fixture f;
    burst_cleanup cleanup;
    const auto source = bound_prefix + run_tag();
    f.route(source);
    f.connect();
    burst_reader reader;
    const auto subject = ores::marketdata::domain::synthetic_tick_subject_for(source);
    const auto publish = [&](const market_tick& tick) {
        f.nats.publish(subject, ores::nats::default_wire_codec().encode(tick));
    };

    // One loop and one burst for each sample, the two modes in turn, so that both see the load
    // of the machine as it changes. A second part sends a slow stream of ticks, which shows what
    // the stages add to the wait of a tick when the loop is not busy.
    const auto sample = [&](bool pipelined) {
        feed_tap tap(f, f.feed_ticks(source));
        feed_ingest_loop loop(f.nats, f.h.context(), nullptr, writer, pipelined);
        loop.start();
        const auto set = warm_up(f, source, reader, [&](const std::vector<market_tick>& ticks) {
            for (const auto& tick : ticks)
                publish(tick);
        });
        cleanup.streams.insert(cleanup.streams.end(), set.streams.begin(), set.streams.end());
        const auto base = std::chrono::system_clock::now();
        const auto start = burst_clock::now();
        std::chrono::system_clock::time_point last_ts;
        std::size_t last_datum = 0;
        for (std::size_t i = 0; i < burst_ticks; ++i) {
            auto tick = tick_from(source, set.uris[i % set.uris.size()]);
            publish(tick);
            last_ts = tick.observation_time;
            last_datum = i % set.uris.size();
        }
        const auto deadline = start + std::chrono::seconds(60);
        bool done = false;
        while (burst_clock::now() < deadline &&
               !(done = reader.has(set.streams[last_datum], last_ts)))
            std::this_thread::sleep_for(std::chrono::milliseconds(2));
        const auto seconds = std::chrono::duration<double>(burst_clock::now() - start).count();
        REQUIRE(done);
        CHECK(reader.count_since(set.streams, base) == burst_ticks);

        // The publish follows the copy of the batch that holds the tick. A tick that is too
        // old is not published, so the wait ends when the count stops growing.
        tap.wait_for_quiet(std::chrono::seconds(2));
        sample_result result;
        result.rows_per_second = static_cast<double>(burst_ticks) / seconds;
        result.burst_ages_ms = tap.ages_ms(base);

        const auto stream_base = std::chrono::system_clock::now();
        constexpr std::size_t stream_ticks = 500;
        for (std::size_t i = 0; i < stream_ticks; ++i) {
            publish(tick_from(source, set.uris[i % set.uris.size()]));
            std::this_thread::sleep_for(std::chrono::milliseconds(2));
        }
        tap.wait_for_quiet(std::chrono::seconds(2));
        result.stream_ages_ms = tap.ages_ms(stream_base);
        return result;
    };

    for (int rep = 1; rep <= burst_repetitions; ++rep) {
        const auto serial = sample(false);
        const auto pipelined = sample(true);
        std::cout << "RESULT serial against pipelined run " << rep << ": serial " << std::fixed
                  << std::setprecision(0) << serial.rows_per_second << ", pipelined "
                  << pipelined.rows_per_second << " rows per second, load " << std::setprecision(1)
                  <<
            []() {
                double load = 0;
                std::ifstream("/proc/loadavg") >> load;
                return load;
            }() << std::endl;
        report_ages("serial burst", rep, serial.burst_ages_ms, burst_ticks);
        report_ages("pipelined burst", rep, pipelined.burst_ages_ms, burst_ticks);
        report_ages("serial stream", rep, serial.stream_ages_ms, 500);
        report_ages("pipelined stream", rep, pipelined.stream_ages_ms, 500);
    }
}

namespace {

/// The writer of the environment with a store that is down until the test brings it up. While it
/// is down, every copy fails, so the loop leaves the store alone for a longer wait each time and
/// no row is stored, however long the test takes.
class flaky_writer final : public ores::marketdata::service::app::tick_writer {
public:
    using tick_writer::tick_writer;

    void take_down() {
        down_ = true;
    }

    void bring_up() {
        down_ = false;
    }

    std::size_t written() const {
        return written_;
    }

    void write(std::span<const ores::marketdata::service::app::tick_row> rows) override {
        if (down_)
            throw std::runtime_error("the store is down on purpose");
        tick_writer::write(rows);
        written_ += rows.size();
    }

private:
    std::atomic<bool> down_{false};
    std::atomic<std::size_t> written_{0};
};

}

TEST_CASE("a_failed_copy_loses_no_other_tick_and_stores_none_twice_while_the_next_batch_waits",
          "[app][feed_ingest_loop]") {
    const auto options = writer_options();
    if (!options)
        SKIP("The tick writer role is not configured");
    if (ores::testing::running_under_valgrind())
        SKIP("its ticks must be stored within a deadline that valgrind is too slow to meet");
    auto writer = std::make_shared<flaky_writer>(*options);

    app_feed_ingest_loop_fixture f;
    burst_cleanup cleanup;
    const auto source = bound_prefix + run_tag();
    f.route(source);
    f.connect();
    burst_reader reader;

    // Every tick is published once, stored or not, so the count of the publish says that
    // none was lost, and the rows of the table say that none was stored twice.
    std::atomic<std::size_t> published{0};
    const auto sub =
        f.nats.subscribe(f.feed_ticks(source), [&](ores::nats::message) { ++published; });

    feed_ingest_loop loop(f.nats, f.h.context(), nullptr, writer);
    loop.start();
    const auto subject = ores::marketdata::domain::synthetic_tick_subject_for(source);
    const auto uris = burst_uris();
    std::size_t sent = 0;
    std::chrono::system_clock::time_point last_ts;
    std::size_t last_datum = 0;
    const auto send = [&](std::size_t count) {
        for (std::size_t i = 0; i < count; ++i) {
            auto tick = tick_from(source, uris[i % uris.size()]);
            f.nats.publish(subject, ores::nats::default_wire_codec().encode(tick));
            last_ts = tick.observation_time;
            last_datum = i % uris.size();
            ++sent;
        }
    };
    const auto wait_until = [](const std::function<bool()>& done) {
        const auto deadline = burst_clock::now() + std::chrono::seconds(60);
        while (!done() && burst_clock::now() < deadline)
            std::this_thread::sleep_for(std::chrono::milliseconds(5));
        return done();
    };

    // A tick the loop takes ends one of three ways: it is published on its feed, it is dropped
    // as older than the age limit of its source, or it is stored and ages out while its batch is
    // written. The age limit of a live source is five seconds, and a burst of 20000 takes longer
    // than that to reach the worker on a loaded machine, so the publishes alone are short by
    // the ticks that aged out. The design promises that no tick is lost in silence, not that
    // every tick is published, so the count of the ends is what the test waits for.
    const auto accounted = [&] {
        const auto c = loop.counts();
        return published.load() + c.stale_dropped + c.late_unpublished;
    };

    const auto base = std::chrono::system_clock::now();
    std::vector<std::string> streams;
    {
        std::vector<market_tick> warm;
        for (const auto& uri : uris)
            warm.push_back(tick_from(source, uri));
        for (const auto& tick : warm)
            f.nats.publish(subject, ores::nats::default_wire_codec().encode(tick));
        sent += warm.size();
        for (std::size_t i = 0; i < uris.size(); ++i) {
            std::string id;
            REQUIRE(wait_until([&] {
                const auto found = f.series_for(uris[i]);
                if (found.empty())
                    return false;
                id = stream_text_of(found.front());
                return reader.has(id, warm[i].observation_time);
            }));
            streams.push_back(id);
        }
    }
    cleanup.streams = streams;

    // A burst that the table takes.
    constexpr std::size_t part = 6000;
    send(part);
    REQUIRE(wait_until([&] { return reader.has(streams[last_datum], last_ts); }));
    const auto stored_before = reader.count_since(streams, base);
    CHECK(stored_before == uris.size() + part);

    // A burst while the store is down. The first copy fails, the batches behind it are prepared
    // while it fails, and the waits that follow leave them unstored. The store stays down, so the
    // burst stores nothing however long it takes to publish.
    writer->take_down();
    send(20000);
    REQUIRE(wait_until([&] { return accounted() == sent; }));
    CHECK(reader.count_since(streams, base) == stored_before);

    // The store comes up. The loop tries it again only when its wait has ended, so a single tick is
    // sent until one is stored. A tick that arrives during the wait is published and not stored.
    writer->bring_up();
    std::size_t probes = 0;
    REQUIRE(wait_until([&] {
        if (reader.has(streams[last_datum], last_ts))
            return true;
        send(1);
        ++probes;
        std::this_thread::sleep_for(std::chrono::milliseconds(200));
        return false;
    }));
    REQUIRE(wait_until([&] { return accounted() == sent; }));
    const auto recovered = reader.count_since(streams, base);
    CHECK(recovered > stored_before);
    CHECK(recovered <= stored_before + probes);

    // The store is up and takes the next burst, and takes each tick once.
    send(part);
    REQUIRE(wait_until([&] { return reader.has(streams[last_datum], last_ts); }));
    REQUIRE(wait_until([&] { return accounted() == sent; }));

    CHECK(reader.count_since(streams, base) == recovered + part);
    CHECK(writer->written() == recovered + part);
    CHECK(accounted() == sent);
}

namespace {

/// The writer of the environment that holds the copies the test asks it to hold. A copy of more
/// than inline_batch_ticks rows is held while the gate is closed. A copy of inline_batch_ticks
/// rows or fewer is the worker's own to write, so holding one stops the worker and leaves the
/// ticks that arrive behind it in the queue. It records the thread of each kind of copy, so a
/// test can tell whether the worker or the copy stage wrote a batch.
class gated_writer final : public ores::marketdata::service::app::tick_writer {
public:
    using tick_writer::tick_writer;

    void close_gate() {
        std::lock_guard lock(mu_);
        open_ = false;
    }

    void open_gate() {
        {
            std::lock_guard lock(mu_);
            open_ = true;
            hold_small_ = false;
        }
        opened_.notify_all();
    }

    /// Holds the next copy of inline_batch_ticks rows or fewer, whatever the gate says.
    void hold_small_copy() {
        std::lock_guard lock(mu_);
        hold_small_ = true;
    }

    /// Releases the copy that hold_small_copy() held, and leaves the gate as it is.
    void release_small_copy() {
        {
            std::lock_guard lock(mu_);
            hold_small_ = false;
        }
        opened_.notify_all();
    }

    /// The number of copies that are, or were, held at the gate.
    std::size_t held() const {
        std::lock_guard lock(mu_);
        return held_;
    }

    std::set<std::thread::id> small_threads() const {
        std::lock_guard lock(mu_);
        return small_threads_;
    }

    std::thread::id held_thread() const {
        std::lock_guard lock(mu_);
        return held_thread_;
    }

    void write(std::span<const ores::marketdata::service::app::tick_row> rows) override {
        {
            std::unique_lock lock(mu_);
            const bool small = rows.size() <= feed_ingest_loop::inline_batch_ticks;
            if (small)
                small_threads_.insert(std::this_thread::get_id());
            if (small ? hold_small_ : !open_) {
                ++held_;
                held_thread_ = std::this_thread::get_id();
                opened_.wait(lock, [this, small] { return small ? !hold_small_ : open_; });
            }
        }
        tick_writer::write(rows);
    }

private:
    mutable std::mutex mu_;
    std::condition_variable opened_;
    bool open_ = true;
    bool hold_small_ = false;
    std::size_t held_ = 0;
    std::set<std::thread::id> small_threads_;
    std::thread::id held_thread_;
};

}

TEST_CASE("a_small_batch_does_not_pass_the_batches_that_are_in_the_stages",
          "[app][feed_ingest_loop]") {
    const auto options = writer_options();
    if (!options)
        SKIP("The tick writer role is not configured");
    if (ores::testing::running_under_valgrind())
        SKIP("a burst under valgrind is too slow to make a large batch");
    auto writer = std::make_shared<gated_writer>(*options);

    app_feed_ingest_loop_fixture f;
    burst_cleanup cleanup;
    const auto source = bound_prefix + run_tag();
    f.route(source);
    f.connect();

    // Each tick carries its number as its value, so the publish shows whether any tick passed
    // another.
    feed_tap tap(f, f.feed_ticks(source));
    feed_ingest_loop loop(f.nats, f.h.context(), nullptr, writer);
    loop.start();
    const auto subject = ores::marketdata::domain::synthetic_tick_subject_for(source);
    const auto uris = burst_uris();
    for (const auto& uri : uris)
        cleanup.streams.push_back(
            boost::uuids::to_string(ores::marketdata::datum::stream_id("ore", series_uri(uri))));
    std::size_t sent = 0;
    const auto send = [&](std::size_t count, std::chrono::milliseconds pause) {
        for (std::size_t i = 0; i < count; ++i) {
            auto tick = tick_from(source, uris[sent % uris.size()]);
            tick.value = std::to_string(++sent);
            f.nats.publish(subject, ores::nats::default_wire_codec().encode(tick));
            if (pause.count() > 0)
                std::this_thread::sleep_for(pause);
        }
    };
    const auto wait_until = [](const std::function<bool()>& done) {
        const auto deadline = burst_clock::now() + std::chrono::seconds(60);
        while (!done() && burst_clock::now() < deadline)
            std::this_thread::sleep_for(std::chrono::milliseconds(10));
        return done();
    };

    // A slow stream makes batches of one tick, which the worker works through itself.
    send(20, std::chrono::milliseconds(5));
    REQUIRE(wait_until([&] { return tap.count() == sent; }));
    REQUIRE(writer->small_threads().size() == 1);

    // The worker writes a small batch itself, so holding its copy stops the worker and leaves
    // the ticks that arrive behind it in the queue. The copy the worker takes next is then large
    // whatever the speed of the machine, and it goes through the stages, where the gate holds it.
    writer->hold_small_copy();
    send(1, std::chrono::milliseconds(0));
    REQUIRE(wait_until([&] { return writer->held() == 1; }));
    writer->close_gate();
    // Declared after the loop, so the gate opens before the loop stops: a held copy
    // would otherwise keep the loop's stage waiting when a check fails.
    struct reopen_gate final {
        gated_writer& writer;
        ~reopen_gate() {
            writer.open_gate();
        }
    } reopen{*writer};

    // The loop's subscription and this one run on the same delivery thread, in order, so a tick
    // this one has seen is in the loop's queue.
    const auto held_from = sent;
    std::atomic<std::size_t> arrived{0};
    const auto tick_sub = f.nats.subscribe(subject, [&](ores::nats::message) { ++arrived; });
    send(400, std::chrono::milliseconds(0));
    REQUIRE(wait_until([&] { return arrived.load() == sent - held_from; }));
    writer->release_small_copy();
    REQUIRE(wait_until([&] { return writer->held() == 2; }));
    CHECK(writer->held_thread() != *writer->small_threads().begin());

    // A tick that arrives now is a small batch. It must wait behind the batch in the copy stage.
    // A loop that worked it through at once would publish it while that batch is held.
    std::this_thread::sleep_for(std::chrono::milliseconds(150));
    send(1, std::chrono::milliseconds(0));
    std::this_thread::sleep_for(std::chrono::milliseconds(300));
    const auto held_values = tap.values();
    CHECK(std::find(held_values.begin(), held_values.end(), static_cast<double>(sent)) ==
          held_values.end());

    writer->open_gate();
    REQUIRE(wait_until([&] { return tap.count() == sent; }));
    const auto values = tap.values();
    CHECK(values.size() == sent);
    CHECK(std::adjacent_find(values.begin(), values.end(), std::greater_equal<>{}) == values.end());
}

TEST_CASE("a_fixing_of_yesterday_and_a_backfill_reach_the_fixings_and_not_the_ticks",
          "[app][feed_ingest_loop]") {
    app_feed_ingest_loop_fixture f;
    const auto source = bound_prefix + run_tag();
    const auto external_id = "EUR" + run_tag();
    const auto index_uri = "oresmd://fx/EUR?type=fixing&index=fx&source=T" + [] {
        auto tag = run_tag();
        std::ranges::transform(tag, tag.begin(), [](char c) {
            return c >= 'a' ? static_cast<char>(c - 'a' + 'A') : c;
        });
        return tag;
    }() + "&ccy=USD";
    f.route(source);
    f.map(external_id, index_uri);
    f.connect();

    feed_ingest_loop loop(f.nats, f.h.context(), nullptr, nullptr);
    loop.refresh();

    const auto today = std::chrono::floor<std::chrono::days>(std::chrono::system_clock::now());
    for (int days_ago = 10; days_ago >= 1; --days_ago) {
        ores::marketdata::messaging::adapter_tick t;
        t.id_scheme = "test";
        t.external_id = external_id;
        t.field = "rate";
        t.value = "1.08" + std::to_string(50 + days_ago);
        t.vendor_time = today - std::chrono::days(days_ago) + std::chrono::hours(14);
        t.sequence = static_cast<std::uint64_t>(11 - days_ago);
        REQUIRE_FALSE(loop.accept_adapter_tick(source, t).has_value());
    }

    const auto deadline = std::chrono::steady_clock::now() + std::chrono::seconds(30);
    std::vector<ores::marketdata::domain::market_fixing> fixings;
    while (std::chrono::steady_clock::now() < deadline) {
        const auto series = market_series_repository{}.read_latest_by_key(
            f.h.context(), index_uri, "ore", boost::uuids::to_string(f.party_id));
        if (!series.empty()) {
            fixings =
                ores::marketdata::repository::market_fixing_repository{}.read_latest_for_series(
                    f.h.context(), series.front().id);
            if (fixings.size() == 10)
                break;
        }
        std::this_thread::sleep_for(std::chrono::milliseconds(50));
    }
    REQUIRE(fixings.size() == 10);
    CHECK(fixings.back().fixing_date == std::chrono::year_month_day{today - std::chrono::days(1)});
    CHECK(fixings.back().value == "1.0851");
    CHECK(fixings.front().value == "1.0860");
    CHECK(fixings.back().source == source);
    CHECK(loop.translator()->drops(source,
                                   ores::marketdata::service::app::adapter_tick_drop::stale) == 0);
}

TEST_CASE("a_key_written_twice_is_stored_once_and_keeps_its_first_value",
          "[app][feed_ingest_loop]") {
    auto writer = make_writer();
    if (!writer)
        SKIP("The tick writer role is not configured");
    using ores::marketdata::service::app::tick_row;

    const auto stream = boost::uuids::to_string(boost::uuids::random_generator{}());
    const auto feed = boost::uuids::to_string(boost::uuids::random_generator{}());
    burst_cleanup cleanup;
    cleanup.streams = {stream};
    const auto ts = std::chrono::floor<std::chrono::microseconds>(std::chrono::system_clock::now());

    tick_row row;
    row.stream_id = stream;
    row.feed_id = feed;
    row.ts = ts;
    row.coord = 1;
    row.value = 1.5;
    const std::vector<tick_row> first{row};
    writer->write(first);

    row.value = 2.5;
    const std::vector<tick_row> second{row};
    writer->write(second);

    CHECK(tick_rows_of(stream) == "1");
    CHECK(tick_scalar("select value from ores_marketdata_ticks_tbl where stream_id = '" + stream +
                      "'") == "1.5");
}

TEST_CASE("the_ingest_writes_one_row_for_two_consumers_of_the_same_source",
          "[app][feed_ingest_loop]") {
    auto writer = make_writer();
    if (!writer)
        SKIP("The tick writer role is not configured");
    app_feed_ingest_loop_fixture f;
    const auto bound_source = bound_prefix + run_tag();
    const auto quote_uri = app_feed_ingest_loop_eur_usd_spot();
    const auto other_party = f.add_party();
    f.route(bound_source);
    f.route(bound_source, other_party);
    f.connect();

    feed_ingest_loop loop(f.nats, f.h.context(), nullptr, writer);
    loop.refresh();

    REQUIRE_FALSE(loop.handle_tick(tick_from(bound_source, quote_uri)).has_value());

    // Each party has its own series, because the classification and the asset classes are the
    // party's. Both series name the same stream, and the source's tick is one row on it.
    const auto first_series = f.series_for(quote_uri);
    const auto second_series = f.series_for(quote_uri, other_party);
    REQUIRE(first_series.size() == 1);
    REQUIRE(second_series.size() == 1);
    CHECK(first_series.front().id != second_series.front().id);
    const auto stream = stream_text_of(first_series.front());
    CHECK(stream == stream_text_of(second_series.front()));
    CHECK(tick_rows_of(stream) == "1");
}

TEST_CASE("a_tick_of_two_consumers_is_published_once_on_its_feed_and_metered_for_each",
          "[app][feed_ingest_loop]") {
    using namespace ores::marketdata;
    app_feed_ingest_loop_fixture f;
    const auto bound_source = bound_prefix + run_tag();
    const auto quote_uri = app_feed_ingest_loop_eur_usd_spot();
    const auto other_party = f.add_party();
    f.route(bound_source);
    f.route(bound_source, other_party);
    f.connect();
    const auto feed = f.catalogue_feed(bound_source).id;

    std::atomic<std::size_t> on_feed{0};
    std::atomic<std::size_t> on_tenant{0};
    std::string feed_subject;
    std::mutex mu;
    const auto feed_sub =
        f.nats.subscribe(f.feed_ticks(bound_source), [&](ores::nats::message msg) {
            std::lock_guard lock(mu);
            feed_subject = msg.subject;
            ++on_feed;
        });
    // The subtree the copies for each party travelled on, which nothing publishes any more.
    const auto tenant_sub = f.nats.subscribe(std::string(messaging::market_tick::nats_subject) +
                                                 "." + f.h.tenant_id().to_string() + ".>",
                                             [&](ores::nats::message) { ++on_tenant; });

    feed_ingest_loop loop(f.nats, f.h.context());
    const auto meter = std::make_shared<service::app::delivery_meter>();
    loop.set_delivery_meter(meter);
    loop.refresh();
    REQUIRE_FALSE(loop.handle_tick(tick_from(bound_source, quote_uri)).has_value());

    const auto deadline = std::chrono::steady_clock::now() + std::chrono::seconds(15);
    while (on_feed < 1 && std::chrono::steady_clock::now() < deadline)
        std::this_thread::sleep_for(std::chrono::milliseconds(20));
    // A second publish, on the feed or under the tenant, would arrive within the wait the first
    // took.
    std::this_thread::sleep_for(std::chrono::milliseconds(250));

    CHECK(on_feed == 1);
    CHECK(on_tenant == 0);
    {
        std::lock_guard lock(mu);
        const auto series_uri = service::app::name_datum(quote_uri).value()->series_uri;
        CHECK(feed_subject.ends_with(std::string(messaging::market_tick::nats_subject) + ".ore." +
                                     boost::uuids::to_string(feed) + ".fx_spot." +
                                     domain::subject_token(series_uri) + "._"));
    }

    // The bill is what it was when each party received a copy: one delivery for each party.
    const auto counts = meter->drain();
    REQUIRE(counts.size() == 2);
    std::set<boost::uuids::uuid> parties;
    for (const auto& entry : counts) {
        CHECK(entry.deliveries == 1);
        CHECK(entry.key.provider_code == "ore");
        CHECK(entry.key.feed_id == feed);
        CHECK(entry.key.oresmd_uri == quote_uri);
        parties.insert(entry.key.party_id);
    }
    CHECK(parties == std::set{f.party_id, other_party});
}

TEST_CASE("a_tick_of_a_feed_that_no_route_names_is_published_on_its_feed_and_not_stored",
          "[app][feed_ingest_loop]") {
    using namespace ores::marketdata;
    app_feed_ingest_loop_fixture f;
    const auto source = other_prefix + run_tag();
    const auto quote_uri = app_feed_ingest_loop_eur_usd_spot();
    const auto feed = boost::uuids::to_string(f.catalogue_feed(source).id);
    f.connect();

    std::atomic<std::size_t> on_feed{0};
    const auto feed_sub =
        f.nats.subscribe(std::string(messaging::market_tick::nats_subject) + ".ore." + feed + ".>",
                         [&](ores::nats::message) { ++on_feed; });

    feed_ingest_loop loop(f.nats, f.h.context());
    loop.refresh();
    REQUIRE_FALSE(loop.handle_tick(tick_from(source, quote_uri)).has_value());

    const auto deadline = std::chrono::steady_clock::now() + std::chrono::seconds(15);
    while (on_feed < 1 && std::chrono::steady_clock::now() < deadline)
        std::this_thread::sleep_for(std::chrono::milliseconds(20));
    // A second publish would arrive within the wait the first took.
    std::this_thread::sleep_for(std::chrono::milliseconds(250));

    CHECK(on_feed == 1);
    CHECK(f.series_for(quote_uri).empty());
    const auto series_uri = service::app::name_datum(quote_uri).value()->series_uri;
    CHECK(tick_rows_of(boost::uuids::to_string(datum::stream_id("ore", series_uri))) == "0");
}

TEST_CASE("a_tick_of_a_feed_that_no_route_names_is_not_published_once_it_has_aged_out",
          "[app][feed_ingest_loop]") {
    using namespace ores::marketdata;
    app_feed_ingest_loop_fixture f;
    const auto source = other_prefix + run_tag();
    const auto feed = boost::uuids::to_string(f.catalogue_feed(source).id);
    f.connect();

    std::atomic<std::size_t> on_feed{0};
    const auto feed_sub =
        f.nats.subscribe(std::string(messaging::market_tick::nats_subject) + ".ore." + feed + ".>",
                         [&](ores::nats::message) { ++on_feed; });

    feed_ingest_loop loop(f.nats, f.h.context());
    loop.refresh();
    // Older than the age limit of any service, the end of day one included.
    auto tick = tick_from(source, app_feed_ingest_loop_eur_usd_spot());
    tick.observation_time -= std::chrono::days{30};
    REQUIRE_FALSE(loop.handle_tick(tick).has_value());

    std::this_thread::sleep_for(std::chrono::seconds(1));
    CHECK(on_feed == 0);
}

TEST_CASE("the_provider_read_returns_the_tick_the_feed_subject_carried",
          "[app][feed_ingest_loop]") {
    using namespace ores::marketdata;
    auto writer = make_writer();
    if (!writer)
        SKIP("The tick writer role is not configured");
    app_feed_ingest_loop_fixture f;
    const auto source = bound_prefix + run_tag();
    const auto quote_uri = app_feed_ingest_loop_eur_usd_spot();
    f.route(source);
    f.connect();

    std::mutex mu;
    std::optional<market_tick> carried;
    const auto feed_sub = f.nats.subscribe(f.feed_ticks(source), [&](ores::nats::message msg) {
        const auto tick = ores::nats::default_wire_codec().decode<market_tick>(msg.data);
        std::lock_guard lock(mu);
        if (tick)
            carried = *tick;
    });

    feed_ingest_loop loop(f.nats, f.h.context(), nullptr, writer);
    loop.refresh();
    const auto sent = tick_from(source, quote_uri);
    REQUIRE_FALSE(loop.handle_tick(sent).has_value());
    const auto deadline = std::chrono::steady_clock::now() + std::chrono::seconds(15);
    const auto arrived = [&] {
        std::lock_guard lock(mu);
        return carried.has_value();
    };
    while (!arrived() && std::chrono::steady_clock::now() < deadline)
        std::this_thread::sleep_for(std::chrono::milliseconds(20));

    messaging::get_provider_ticks_request request;
    request.provider_code = "ore";
    request.series_uri = quote_uri;
    request.from_instant = sent.observation_time - std::chrono::minutes(1);
    const auto system_ctx =
        ores::database::service::tenant_context::with_system_tenant(f.h.context());
    const auto reply = service::series_tick_reader::read(system_ctx, request);

    std::lock_guard lock(mu);
    REQUIRE(carried.has_value());
    REQUIRE(reply.result.outcome == ores::utility::domain::outcome::ok);
    REQUIRE_FALSE(reply.values.empty());
    // The newest tick of the read is the one the subject carried: the same value at the same
    // instant, to the microsecond the store keeps.
    auto newest = *reply.first_instant;
    for (const auto gap : reply.gaps_us)
        newest += std::chrono::microseconds(gap);
    CHECK(reply.values.back() == std::stod(carried->value));
    CHECK(std::chrono::floor<std::chrono::microseconds>(carried->observation_time) == newest);
}
