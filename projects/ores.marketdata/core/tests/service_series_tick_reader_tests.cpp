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
#include "ores.database/service/tenant_context.hpp"
#include "ores.logging/logger.hpp"
#include "ores.marketdata.api/domain/catalogue_ids.hpp"
#include "ores.marketdata.api/domain/market_series.hpp"
#include "ores.marketdata.api/generators/market_series_generator.hpp"
#include "ores.marketdata.api/messaging/operations_protocol.hpp"
#include "ores.marketdata.core/repository/market_series_repository.hpp"
#include "ores.marketdata.core/repository/tick_coords_repository.hpp"
#include "ores.marketdata.core/service/series_tick_reader.hpp"
#include "ores.nats/domain/wire_codec.hpp"
#include "ores.platform/time/datetime.hpp"
#include "ores.testing/database_helper.hpp"
#include "ores.testing/make_generation_context.hpp"
#include "test_helpers.hpp"
#include "tick_test_support.hpp"
#include <boost/uuid/random_generator.hpp>
#include <boost/uuid/uuid_io.hpp>
#include <catch2/catch_test_macros.hpp>
#include <chrono>
#include <cstdint>
#include <string>
#include <vector>

namespace {

using namespace ores::marketdata::generators;
using namespace std::chrono_literals;
using ores::marketdata::messaging::get_provider_ticks_request;
using ores::marketdata::messaging::get_series_ticks_request;
using ores::marketdata::messaging::resolve_series_identity_request;
using ores::marketdata::repository::market_series_repository;
using ores::marketdata::repository::tick_coords_repository;
using ores::marketdata::service::series_tick_reader;
using ores::marketdata::tests::fresh_curve_id;
using ores::marketdata::tests::insert_tick;
using ores::marketdata::tests::party_context;
using ores::marketdata::tests::subscribe;
using ores::marketdata::tests::stream_of;
using ores::marketdata::tests::zero_identity;
using ores::marketdata::tests::zero_uri;
using ores::testing::database_helper;
using ores::utility::domain::outcome;

/// A series that the test owns, the stream its ticks sit on, and the number of its own datum in
/// that stream's tick dictionary.
struct owned_series {
    ores::marketdata::domain::market_series series;
    ores::database::context owner;
    boost::uuids::uuid stream;
    int number;
    resolve_series_identity_request series_identity;
};

/// A series of @p curve_id owned by @p party, or by a new party when @p party is nil, from
/// @p provider, or from the generator's provider when @p provider is empty.
owned_series make_series(database_helper& h,
                         const std::string& curve_id = fresh_curve_id(),
                         const boost::uuids::uuid& party = boost::uuids::nil_uuid(),
                         const std::string& provider = "",
                         bool with_subscription = true) {
    auto ctx = ores::testing::make_generation_context(h);
    auto s = generate_synthetic_market_series(ctx);
    if (!party.is_nil())
        s.party_id = party;
    if (!provider.empty())
        s.provider_code = provider;
    s.oresmd_uri = zero_uri(curve_id);
    s.series_subclass = "yield";
    s.probability_measure = "physical";
    market_series_repository{}.write(h.context(), s);
    if (with_subscription)
        subscribe(h, s.party_id, s.provider_code);
    auto owner = party_context(h, s.party_id);
    const auto stream = stream_of(s.provider_code, s.oresmd_uri);
    const auto number = tick_coords_repository{}.resolve(owner, stream, s.oresmd_uri);
    return {std::move(s), std::move(owner), stream, number, zero_identity(curve_id)};
}

get_series_ticks_request span(const owned_series& o,
                              std::chrono::system_clock::time_point from,
                              std::chrono::system_clock::time_point to) {
    get_series_ticks_request request;
    request.series_identity = o.series_identity;
    request.from_instant = from;
    request.to_instant = to;
    return request;
}

/// A read of the provider's series that @p o names, as a view of a vendor's quotes makes it.
get_provider_ticks_request provider_span(const owned_series& o,
                                         std::chrono::system_clock::time_point from,
                                         std::chrono::system_clock::time_point to,
                                         bool for_display = true) {
    get_provider_ticks_request request;
    request.provider_code = o.series.provider_code;
    request.series_uri = o.series.oresmd_uri;
    request.from_instant = from;
    request.to_instant = to;
    request.for_display = for_display;
    return request;
}

/// A session that sees the parties of both series, as the session of a parent party does.
ores::database::context
sees_both(database_helper& h, const owned_series& first, const owned_series& second) {
    return h.context().with_party(h.tenant_id(),
                                  first.series.party_id,
                                  {first.series.party_id, second.series.party_id},
                                  h.db_user());
}

/// Appends @p count ticks of one second apart in one statement, because a statement for each
/// tick would take longer than the test is worth.
void insert_many_ticks(const owned_series& o,
                       std::chrono::system_clock::time_point first,
                       int count) {
    auto lg(ores::logging::make_logger("ores.marketdata.core.tests"));
    ores::database::query_builder::execute_parameterized_multi_column_query(
        o.owner,
        "WITH ins AS ("
        "  INSERT INTO ores_marketdata_ticks_tbl "
        "    (stream_id, feed_id, ts, coord, value) "
        "  SELECT $1::uuid, $2::uuid, $3::timestamptz + n * interval '1 second', "
        "         $4::smallint, n::float8 "
        "  FROM generate_series(0, $5::int - 1) AS n "
        "  RETURNING 1) "
        "SELECT count(*) FROM ins",
        {boost::uuids::to_string(o.stream),
         boost::uuids::to_string(ores::marketdata::domain::catalogue_ids::ore_import_feed_id()),
         ores::platform::time::datetime::to_iso8601_utc(first),
         std::to_string(o.number),
         std::to_string(count)},
        lg,
        "inserting many ticks");
}

}

TEST_CASE("a_span_returns_every_tick_in_one_reply_with_the_gaps_between_them", "[service][ticks]") {
    database_helper h;
    const auto o = make_series(h);
    const auto other = "oresmd://fx/" + boost::uuids::to_string(o.series.id) +
                       "?type=quote&instrument=fx_spot&quote=rate&maturity=1Y";
    const auto other_number = tick_coords_repository{}.resolve(o.owner, o.stream, other);

    const auto t0 = now_second();
    insert_tick(o.owner, o.stream, o.number, t0, 1.5);
    insert_tick(o.owner, o.stream, other_number, t0 + 1500000us, 2.5);
    insert_tick(o.owner, o.stream, o.number, t0 + 4s, 3.5);

    const auto reply = series_tick_reader::read(o.owner, span(o, t0 - 1s, t0 + 1min));

    CHECK(reply.result.outcome == outcome::ok);
    REQUIRE(reply.coordinates.size() == 2);
    CHECK(reply.coordinates[0] == o.series.oresmd_uri);
    CHECK(reply.coordinates[1] == other);
    REQUIRE(reply.first_instant.has_value());
    CHECK(*reply.first_instant == t0);
    CHECK(reply.gaps_us == std::vector<std::int64_t>{0, 1500000, 2500000});
    CHECK(reply.coordinate_indexes == std::vector<int>{0, 1, 0});
    CHECK(reply.values == std::vector<double>{1.5, 2.5, 3.5});
}

TEST_CASE("a_span_holds_its_first_instant_and_not_its_last", "[service][ticks]") {
    database_helper h;
    const auto o = make_series(h);
    const auto t0 = now_second();
    insert_tick(o.owner, o.stream, o.number, t0, 1.0);
    insert_tick(o.owner, o.stream, o.number, t0 + 10s, 2.0);
    insert_tick(o.owner, o.stream, o.number, t0 + 20s, 3.0);

    const auto reply = series_tick_reader::read(o.owner, span(o, t0, t0 + 20s));

    CHECK(reply.values == std::vector<double>{1.0, 2.0});
}

TEST_CASE("a_span_with_no_end_reads_up_to_now", "[service][ticks]") {
    database_helper h;
    const auto o = make_series(h);
    const auto t0 = now_second();
    insert_tick(o.owner, o.stream, o.number, t0, 1.0);
    insert_tick(o.owner, o.stream, o.number, t0 + 1h, 2.0);

    auto request = span(o, t0 - 1s, t0);
    request.to_instant.reset();
    const auto reply = series_tick_reader::read(o.owner, request, t0 + 30min);

    CHECK(reply.values == std::vector<double>{1.0});
}

TEST_CASE("a_coordinate_filter_reads_that_coordinate_only", "[service][ticks]") {
    database_helper h;
    const auto o = make_series(h);
    const auto other = "oresmd://fx/" + boost::uuids::to_string(o.series.id) +
                       "?type=quote&instrument=fx_spot&quote=rate&maturity=1Y";
    const auto other_number = tick_coords_repository{}.resolve(o.owner, o.stream, other);
    const auto t0 = now_second();
    insert_tick(o.owner, o.stream, o.number, t0, 1.0);
    insert_tick(o.owner, o.stream, other_number, t0 + 1s, 2.0);

    auto request = span(o, t0 - 1s, t0 + 1min);
    request.coordinates = {other};
    const auto reply = series_tick_reader::read(o.owner, request);

    REQUIRE(reply.coordinates.size() == 1);
    CHECK(reply.coordinates.front() == other);
    CHECK(reply.values == std::vector<double>{2.0});
}

TEST_CASE("a_span_with_no_tick_gives_an_empty_reply_and_success", "[service][ticks]") {
    database_helper h;
    const auto o = make_series(h);
    const auto t0 = now_second();

    const auto reply = series_tick_reader::read(o.owner, span(o, t0, t0 + 1min));

    CHECK(reply.result.outcome == outcome::ok);
    CHECK(reply.coordinates.empty());
    CHECK_FALSE(reply.first_instant.has_value());
    CHECK(reply.gaps_us.empty());
    CHECK(reply.values.empty());
}

TEST_CASE("a_tick_of_another_party_is_not_in_the_reply", "[service][ticks]") {
    database_helper h;
    const auto o = make_series(h);
    const auto t0 = now_second();
    insert_tick(o.owner, o.stream, o.number, t0, 1.0);

    const auto stranger = boost::uuids::random_generator{}();
    const auto reply =
        series_tick_reader::read(party_context(h, stranger), span(o, t0 - 1s, t0 + 1min));

    CHECK(reply.result.outcome == outcome::ok);
    CHECK(reply.values.empty());
}

TEST_CASE("a_session_with_no_party_is_refused_and_not_answered_with_an_empty_reply",
          "[service][ticks]") {
    database_helper h;
    const auto o = make_series(h);
    const auto t0 = now_second();
    insert_tick(o.owner, o.stream, o.number, t0, 1.0);

    const auto reply = series_tick_reader::read(h.context(), span(o, t0 - 1s, t0 + 1min));

    CHECK(reply.result.outcome == outcome::denied);
    CHECK(reply.result.code == "party_required");
    CHECK(reply.values.empty());
}

TEST_CASE("a_span_that_ends_before_it_starts_is_refused", "[service][ticks]") {
    database_helper h;
    const auto o = make_series(h);
    const auto t0 = now_second();

    const auto reply = series_tick_reader::read(o.owner, span(o, t0, t0 - 1s));

    CHECK(reply.result.outcome == outcome::invalid);
    CHECK(reply.result.code == "range_inverted");
}

TEST_CASE("a_span_that_starts_and_ends_at_one_instant_is_empty_and_not_refused",
          "[service][ticks]") {
    database_helper h;
    const auto o = make_series(h);
    const auto t0 = now_second();
    insert_tick(o.owner, o.stream, o.number, t0, 1.0);

    const auto reply = series_tick_reader::read(o.owner, span(o, t0, t0));

    CHECK(reply.result.outcome == outcome::ok);
    CHECK(reply.values.empty());
}

TEST_CASE("a_span_at_the_ceiling_is_answered_and_a_span_over_it_is_refused_naming_it",
          "[service][ticks]") {
    database_helper h;
    const auto o = make_series(h);
    const auto t0 = now_second();
    const auto ceiling = static_cast<int>(series_tick_reader::max_ticks);
    insert_many_ticks(o, t0, ceiling);

    const auto at = series_tick_reader::read(o.owner, span(o, t0, t0 + 24h));
    CHECK(at.result.outcome == outcome::ok);
    CHECK(at.values.size() == series_tick_reader::max_ticks);

    insert_tick(o.owner, o.stream, o.number, t0 + std::chrono::seconds(ceiling), 0.0);
    const auto over = series_tick_reader::read(o.owner, span(o, t0, t0 + 24h));
    CHECK(over.result.outcome == outcome::invalid);
    CHECK(over.result.code == "range_too_large");
    CHECK(over.result.message.find("25000") != std::string::npos);
    CHECK(over.values.empty());
}

TEST_CASE("ticks_of_one_instant_come_in_the_order_of_their_coordinates", "[service][ticks]") {
    database_helper h;
    const auto o = make_series(h);
    const auto other = "oresmd://fx/" + boost::uuids::to_string(o.series.id) +
                       "?type=quote&instrument=fx_spot&quote=rate&maturity=1Y";
    const auto other_number = tick_coords_repository{}.resolve(o.owner, o.stream, other);
    const auto t0 = now_second();
    insert_tick(o.owner, o.stream, other_number, t0, 2.0);
    insert_tick(o.owner, o.stream, o.number, t0, 1.0);

    const auto reply = series_tick_reader::read(o.owner, span(o, t0 - 1s, t0 + 1min));

    CHECK(reply.coordinates == std::vector<std::string>{o.series.oresmd_uri, other});
    CHECK(reply.values == std::vector<double>{1.0, 2.0});
}

TEST_CASE("a_span_with_no_end_that_starts_after_now_is_empty_and_not_refused", "[service][ticks]") {
    database_helper h;
    const auto o = make_series(h);
    const auto t0 = now_second();

    auto request = span(o, t0 + 1min, t0);
    request.to_instant.reset();
    const auto reply = series_tick_reader::read(o.owner, request, t0);

    CHECK(reply.result.outcome == outcome::ok);
    CHECK(reply.values.empty());
}

TEST_CASE("a_request_that_names_too_many_coordinates_is_refused", "[service][ticks]") {
    database_helper h;
    const auto o = make_series(h);
    const auto t0 = now_second();

    auto request = span(o, t0 - 1s, t0 + 1min);
    for (std::size_t i = 0; i <= series_tick_reader::max_coordinates; ++i)
        request.coordinates.push_back("oresmd://test/" + std::to_string(i));
    const auto reply = series_tick_reader::read(o.owner, request);

    CHECK(reply.result.outcome == outcome::invalid);
    CHECK(reply.result.code == "filter_too_large");
    CHECK(reply.result.message.find("coordinates") != std::string::npos);
}

TEST_CASE("a_reply_of_ticks_and_its_request_survive_the_wire_codec", "[service][ticks]") {
    const auto t0 = now_second();
    get_series_ticks_request request;
    request.series_identity = zero_identity("curve");
    request.from_instant = t0;
    request.to_instant = std::nullopt;
    request.coordinates = {R"(oresmd://test/a,"b")"};

    const auto& codec = ores::nats::default_wire_codec();
    const auto sent = codec.decode<get_series_ticks_request>(codec.encode(request));
    REQUIRE(sent);
    CHECK(sent->series_identity.scope == "EUR");
    REQUIRE(sent->series_identity.fields.size() == 2);
    CHECK(sent->series_identity.fields.front().text == "curve");
    CHECK(sent->from_instant == t0);
    CHECK_FALSE(sent->to_instant.has_value());
    CHECK(sent->coordinates == request.coordinates);

    ores::marketdata::messaging::get_series_ticks_response reply;
    reply.coordinates = {"oresmd://test/a", "oresmd://test/b"};
    reply.first_instant = t0 + 123456us;
    reply.gaps_us = {0, 1500000, 3000000000LL};
    reply.coordinate_indexes = {0, 1, 0};
    reply.values = {1.0845, -0.25, 1e-9};
    const auto received =
        codec.decode<ores::marketdata::messaging::get_series_ticks_response>(codec.encode(reply));
    REQUIRE(received);
    CHECK(received->result.outcome == outcome::ok);
    CHECK(received->coordinates == reply.coordinates);
    REQUIRE(received->first_instant.has_value());
    CHECK(*received->first_instant == *reply.first_instant);
    CHECK(received->gaps_us == reply.gaps_us);
    CHECK(received->coordinate_indexes == reply.coordinate_indexes);
    CHECK(received->values == reply.values);
}

TEST_CASE("an_identity_no_series_carries_gives_an_empty_reply_and_success", "[service][ticks]") {
    database_helper h;
    const auto o = make_series(h);
    auto request = span(o, now_second() - 1min, now_second() + 1min);
    request.series_identity = zero_identity(fresh_curve_id());

    const auto reply = series_tick_reader::read(o.owner, request);

    CHECK(reply.result.outcome == outcome::ok);
    CHECK(reply.values.empty());
}

TEST_CASE("an_identity_that_two_parties_carry_is_refused_and_not_resolved_to_one",
          "[service][ticks]") {
    database_helper h;
    const auto curve = fresh_curve_id();
    const auto first = make_series(h, curve);
    const auto second = make_series(h, curve);
    const auto t0 = now_second();
    insert_tick(first.owner, first.stream, first.number, t0, 1.0);

    // The identity table shows a session the series of its visible parties only, so a session
    // that sees one party can never meet the same identity twice. A parent party sees its
    // children as well.
    const auto both = sees_both(h, first, second);
    const auto reply = series_tick_reader::read(both, span(first, t0 - 1s, t0 + 1min));

    CHECK(reply.result.outcome == outcome::invalid);
    CHECK(reply.result.code == "series_ambiguous");
    CHECK(reply.values.empty());
}

TEST_CASE("an_identity_that_states_the_party_names_that_partys_series", "[service][ticks]") {
    database_helper h;
    const auto curve = fresh_curve_id();
    // Two providers, because two parties of one provider read the same stream and would not
    // tell the two series apart.
    const auto first = make_series(h, curve, boost::uuids::nil_uuid(), "ore");
    const auto second = make_series(h, curve, boost::uuids::nil_uuid(), "bloomberg");
    const auto t0 = now_second();
    insert_tick(first.owner, first.stream, first.number, t0, 1.0);
    insert_tick(second.owner, second.stream, second.number, t0, 2.0);

    auto request = span(second, t0 - 1s, t0 + 1min);
    request.series_identity.party_id = boost::uuids::to_string(second.series.party_id);
    // The session's party is the one that names its series and holds the subscription, which
    // the history read checks before it returns a tick.
    const auto both = h.context().with_party(h.tenant_id(),
                                             second.series.party_id,
                                             {first.series.party_id, second.series.party_id},
                                             h.db_user());
    const auto reply = series_tick_reader::read(both, request);

    CHECK(reply.result.outcome == outcome::ok);
    CHECK(reply.values == std::vector<double>{2.0});
}

TEST_CASE("an_identity_that_two_providers_of_one_party_carry_is_refused_and_names_both",
          "[service][ticks]") {
    database_helper h;
    const auto curve = fresh_curve_id();
    const auto ore = make_series(h, curve, boost::uuids::nil_uuid(), "ore");
    const auto bloomberg = make_series(h, curve, ore.series.party_id, "bloomberg");
    const auto t0 = now_second();
    insert_tick(bloomberg.owner, bloomberg.stream, bloomberg.number, t0, 1.0);

    const auto reply = series_tick_reader::read(ore.owner, span(ore, t0 - 1s, t0 + 1min));

    CHECK(reply.result.outcome == outcome::invalid);
    CHECK(reply.result.code == "series_ambiguous");
    CHECK(reply.result.message.find("bloomberg") != std::string::npos);
    CHECK(reply.result.message.find("ore") != std::string::npos);
    CHECK(reply.result.message.find("provider") != std::string::npos);
    CHECK(reply.values.empty());
}

TEST_CASE("a_provider_states_which_series_of_one_party_is_read", "[service][ticks]") {
    database_helper h;
    const auto curve = fresh_curve_id();
    const auto ore = make_series(h, curve, boost::uuids::nil_uuid(), "ore");
    const auto bloomberg = make_series(h, curve, ore.series.party_id, "bloomberg");
    const auto t0 = now_second();
    insert_tick(ore.owner, ore.stream, ore.number, t0, 1.0);
    insert_tick(bloomberg.owner, bloomberg.stream, bloomberg.number, t0, 2.0);

    auto request = span(ore, t0 - 1s, t0 + 1min);
    request.series_identity.provider_code = "bloomberg";
    const auto reply = series_tick_reader::read(ore.owner, request);

    CHECK(reply.result.outcome == outcome::ok);
    CHECK(reply.values == std::vector<double>{2.0});
}

TEST_CASE("a_provider_that_holds_no_series_of_the_identity_gives_an_empty_reply",
          "[service][ticks]") {
    database_helper h;
    const auto o = make_series(h, fresh_curve_id(), boost::uuids::nil_uuid(), "ore");
    const auto t0 = now_second();
    insert_tick(o.owner, o.stream, o.number, t0, 1.0);

    auto request = span(o, t0 - 1s, t0 + 1min);
    request.series_identity.provider_code = "bloomberg";
    const auto reply = series_tick_reader::read(o.owner, request);

    CHECK(reply.result.outcome == outcome::ok);
    CHECK(reply.values.empty());
}


TEST_CASE("a_party_with_no_subscription_is_refused", "[service][ticks]") {
    database_helper h;
    const auto o = make_series(h, fresh_curve_id(), boost::uuids::nil_uuid(), "", false);
    const auto t0 = now_second();
    insert_tick(o.owner, o.stream, o.number, t0, 1.0);

    const auto reply = series_tick_reader::read(o.owner, span(o, t0 - 1s, t0 + 1min));

    CHECK(reply.result.outcome == outcome::denied);
    CHECK(reply.result.code == "not_subscribed");
    CHECK(reply.values.empty());
}

TEST_CASE("a_party_with_only_a_derived_right_is_refused", "[service][ticks]") {
    database_helper h;
    const auto o = make_series(h, fresh_curve_id(), boost::uuids::nil_uuid(), "", false);
    subscribe(h, o.series.party_id, o.series.provider_code, false, false, true);
    const auto t0 = now_second();
    insert_tick(o.owner, o.stream, o.number, t0, 1.0);

    const auto reply = series_tick_reader::read(o.owner, span(o, t0 - 1s, t0 + 1min));

    CHECK(reply.result.outcome == outcome::denied);
    CHECK(reply.result.code == "not_subscribed");
    CHECK(reply.values.empty());
}

TEST_CASE("the_shared_tick_of_a_provider_is_read_by_every_subscribed_party", "[service][ticks]") {
    database_helper h;
    const auto curve = fresh_curve_id();
    const auto first = make_series(h, curve, boost::uuids::nil_uuid(), "ore");
    const auto second = make_series(h, curve, boost::uuids::nil_uuid(), "ore");
    REQUIRE(first.stream == second.stream);
    REQUIRE(first.series.id != second.series.id);

    const auto t0 = now_second();
    insert_tick(first.owner, first.stream, first.number, t0, 1.25);

    const auto from_first = series_tick_reader::read(first.owner, span(first, t0 - 1s, t0 + 1min));
    const auto from_second =
        series_tick_reader::read(second.owner, span(second, t0 - 1s, t0 + 1min));

    CHECK(from_first.result.outcome == outcome::ok);
    CHECK(from_first.values == std::vector<double>{1.25});
    CHECK(from_second.result.outcome == outcome::ok);
    CHECK(from_second.values == std::vector<double>{1.25});
}

TEST_CASE("a_provider_read_returns_the_ticks_of_the_stream_the_provider_and_series_name",
          "[service][ticks][provider]") {
    database_helper h;
    const auto o = make_series(h);
    const auto t0 = now_second();
    insert_tick(o.owner, o.stream, o.number, t0, 1.5);
    insert_tick(o.owner, o.stream, o.number, t0 + 2s, 2.5);

    const auto reply = series_tick_reader::read(o.owner, provider_span(o, t0 - 1s, t0 + 1min));

    CHECK(reply.result.outcome == outcome::ok);
    CHECK(reply.coordinates == std::vector<std::string>{o.series.oresmd_uri});
    CHECK(reply.values == std::vector<double>{1.5, 2.5});
}

TEST_CASE("a_provider_read_by_a_point_uri_reads_the_points_series", "[service][ticks][provider]") {
    database_helper h;
    const auto curve = fresh_curve_id();
    const auto o = make_series(h, curve);
    const auto t0 = now_second();
    insert_tick(o.owner, o.stream, o.number, t0, 4.5);
    auto request = provider_span(o, t0 - 1s, t0 + 1min);
    request.series_uri = "oresmd://ir/EUR?type=quote&instrument=zero&quote=rate&curve_id=" + curve +
                         "&day_counter=A365&term=1Y";

    const auto reply = series_tick_reader::read(o.owner, request);

    CHECK(reply.result.outcome == outcome::ok);
    CHECK(reply.values == std::vector<double>{4.5});
}

TEST_CASE("a_screen_read_needs_the_display_right_and_a_service_read_takes_non_display",
          "[service][ticks][provider]") {
    database_helper h;
    const auto o = make_series(h, fresh_curve_id(), boost::uuids::nil_uuid(), "", false);
    subscribe(h, o.series.party_id, o.series.provider_code, false, true, false);
    const auto t0 = now_second();
    insert_tick(o.owner, o.stream, o.number, t0, 1.0);

    const auto screen = series_tick_reader::read(o.owner, provider_span(o, t0 - 1s, t0 + 1min));
    const auto service =
        series_tick_reader::read(o.owner, provider_span(o, t0 - 1s, t0 + 1min, false));

    CHECK(screen.result.code == "not_subscribed");
    CHECK(screen.values.empty());
    CHECK(service.result.outcome == outcome::ok);
    CHECK(service.values == std::vector<double>{1.0});
}

TEST_CASE("the_system_tenant_reads_a_provider_no_party_of_it_subscribes_to",
          "[service][ticks][provider]") {
    database_helper h;
    const auto o = make_series(h);
    const auto t0 = now_second();
    insert_tick(o.owner, o.stream, o.number, t0, 7.5);
    const auto system_ctx =
        ores::database::service::tenant_context::with_system_tenant(h.context());

    const auto reply = series_tick_reader::read(system_ctx, provider_span(o, t0 - 1s, t0 + 1min));

    CHECK(reply.result.outcome == outcome::ok);
    CHECK(reply.values == std::vector<double>{7.5});
}

TEST_CASE("a_provider_read_by_a_session_with_no_party_is_refused", "[service][ticks][provider]") {
    database_helper h;
    const auto o = make_series(h);
    const auto t0 = now_second();
    insert_tick(o.owner, o.stream, o.number, t0, 1.0);

    const auto reply = series_tick_reader::read(h.context(), provider_span(o, t0 - 1s, t0 + 1min));

    CHECK(reply.result.code == "party_required");
    CHECK(reply.values.empty());
}

TEST_CASE("a_provider_read_of_a_uri_the_codec_cannot_read_is_refused",
          "[service][ticks][provider]") {
    database_helper h;
    const auto o = make_series(h);
    auto request = provider_span(o, now_second() - 1min, now_second());
    request.series_uri = "oresmd://ir/EUR?type=series";

    const auto reply = series_tick_reader::read(o.owner, request);

    CHECK(reply.result.code == "uri_invalid");
    CHECK(reply.result.message.find("series_uri") != std::string::npos);
}
