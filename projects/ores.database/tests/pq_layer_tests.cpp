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
 * this program; if not, write to the Free Software Foundation, Inc., 51
 * Franklin Street, Fifth Floor, Boston, MA 02110-1301, USA.
 *
 */
#include "ores.database/domain/context_transact.hpp"
#include "ores.database/pq/codec.hpp"
#include "ores.database/pq/session_context.hpp"
#include "ores.database/pq/store_error.hpp"
#include "ores.database/pq/text.hpp"
#include "ores.database/pq/unit_of_work.hpp"
#include "ores.database/pq/where.hpp"
#include "ores.database/repository/unit_of_work.hpp"
#include "ores.platform/time/datetime.hpp"
#include "ores.testing/scoped_database_helper.hpp"
#include "test_suite.hpp"
#include <boost/uuid/random_generator.hpp>
#include <boost/uuid/uuid_io.hpp>
#include <catch2/catch_test_macros.hpp>
#include <chrono>
#include <span>
#include <stdexcept>
#include <string>
#include <thread>

using namespace ores::database::pq;
using std::chrono::system_clock;

namespace {

connection_options options_of(ores::testing::scoped_database_helper& h) {
    auto options = h.context().connection_options();
    options.application_name = "ores.database.tests.pq";
    return options;
}

session_context context_of(ores::testing::scoped_database_helper& h) {
    return {.tenant = h.tenant_id(), .actor = h.db_user(), .service = h.db_user()};
}

ores::utility::uuid::tenant_id random_tenant() {
    return *ores::utility::uuid::tenant_id::from_uuid(boost::uuids::random_generator()());
}

template <typename T>
T echo(pool& p, const session_context& ctx, std::string_view type, const T& v) {
    const std::string name = "pq_echo_" + std::string(type);
    const std::string sql = "select $1::" + std::string(type);
    const statement<std::tuple<T>, T> s{name, sql};
    return transact(p, ctx, [&](transaction& tx) { return std::get<0>(tx.query(s, v).at(0)); });
}

ores::utility::decimal::decimal dec(std::string_view text) {
    return *ores::utility::decimal::decimal::from_string(text);
}

const statement<std::tuple<>> drop_probe{"pq_drop_probe", "drop table if exists pq_probe"};
const statement<std::tuple<>> create_probe{
    "pq_create_probe", "create temp table pq_probe (tenant uuid not null, label text not null)"};
const statement<std::tuple<>> protect_probe{
    "pq_protect_probe", "alter table pq_probe enable row level security, force row level security"};
const statement<std::tuple<>> probe_policy{
    "pq_probe_policy",
    "create policy pq_probe_tenant on pq_probe"
    " using (tenant = current_setting('app.current_tenant_id')::uuid)"};
const statement<std::tuple<>, ores::utility::uuid::tenant_id, std::string> insert_probe{
    "pq_insert_probe", "insert into pq_probe (tenant, label) values ($1, $2)"};
const statement<std::tuple<std::int64_t>> count_probe{"pq_count_probe",
                                                      "select count(*) from pq_probe"};
const statement<std::tuple<std::optional<std::string>>> current_party{
    "pq_current_party", "select nullif(current_setting('app.current_party_id', true), '')"};
const statement<std::tuple<std::string>> current_tenant{
    "pq_current_tenant", "select current_setting('app.current_tenant_id', true)"};

/*
 * Gives the case an empty probe table of its own.
 *
 * The table is temporary, so it lives as long as the session that made it, and
 * a transaction pooler hands a case the session the previous one used: a case
 * that only created the table when it was missing counted the rows the earlier
 * one left behind. Dropping first makes the read independent of what ran before
 * it, and of the order Catch2 chose.
 */
void fresh_probe(transaction& tx) {
    tx.execute(drop_probe);
    tx.execute(create_probe);
}

}

namespace {

/*
 * The tenant and party a connection shows outside any transaction: the role's
 * defaults, read on the connection itself rather than through the layer.
 */
std::pair<std::string, std::string> settings_between(pool& p) {
    const auto lease = p.acquire();
    const result r(PQexec(lease.get().native(),
                          "select current_setting('app.current_tenant_id', true),"
                          " current_setting('app.current_party_id', true)"));
    REQUIRE(r.status() == PGRES_TUPLES_OK);
    return {PQgetvalue(r.native(), 0, 0), PQgetvalue(r.native(), 0, 1)};
}

/*
 * True once the pool has reached the state a case waits for. A reap happens on
 * another thread, so a case that asserted the size at once would read the pool
 * before it had closed anything.
 */
template <typename Predicate>
bool eventually(Predicate reached, std::chrono::milliseconds within = std::chrono::seconds(10)) {
    const auto deadline = std::chrono::steady_clock::now() + within;
    while (std::chrono::steady_clock::now() < deadline) {
        if (reached())
            return true;
        std::this_thread::sleep_for(std::chrono::milliseconds(10));
    }
    return reached();
}

}

TEST_CASE("a sqlstate's class says whether a retry can succeed", "[pq]") {
    CHECK(classify("08006") == error_kind::retryable);
    CHECK(classify("40001") == error_kind::retryable);
    CHECK(classify("40P01") == error_kind::retryable);
    CHECK(classify("53300") == error_kind::retryable);
    CHECK(classify("57P01") == error_kind::retryable);
    CHECK(classify("25006") == error_kind::retryable);
    CHECK(classify("57014") == error_kind::refused);
    CHECK(classify("53100") == error_kind::refused);
    CHECK(classify("55P03") == error_kind::retryable);
    CHECK(classify("55000") == error_kind::refused);
    CHECK(classify("23505") == error_kind::refused);
    CHECK(classify("22012") == error_kind::refused);
    CHECK(classify("42501") == error_kind::refused);
    CHECK(classify("P0001") == error_kind::refused);
    CHECK(classify("") == error_kind::refused);
}

TEST_CASE("every codec carries its value through the server unchanged", "[pq]") {
    ores::testing::scoped_database_helper h;
    pool p(options_of(h), 1);
    const auto ctx = context_of(h);

    CHECK(echo(p, ctx, "bool", true));
    CHECK(echo<std::int16_t>(p, ctx, "int2", -12345) == -12345);
    CHECK(echo<std::int32_t>(p, ctx, "int4", -2'000'000'000) == -2'000'000'000);
    CHECK(echo<std::int64_t>(p, ctx, "int8", 9'000'000'000'000) == 9'000'000'000'000);
    CHECK(echo(p, ctx, "float8", 0.1) == 0.1);
    CHECK(echo<std::string>(p, ctx, "text", "zürich's \"quote\"") == "zürich's \"quote\"");
    const auto id = boost::uuids::random_generator()();
    CHECK(echo(p, ctx, "uuid", id) == id);
    const auto tenant = random_tenant();
    CHECK(echo(p, ctx, "uuid", tenant) == tenant);

    const auto now = std::chrono::time_point_cast<std::chrono::microseconds>(system_clock::now());
    CHECK(echo<system_clock::time_point>(p, ctx, "timestamptz", now) == now);
    using namespace std::chrono;
    CHECK(echo(p, ctx, "date", year_month_day(year{1999} / December / 31)) ==
          year_month_day(year{1999} / December / 31));
    CHECK(echo(p, ctx, "date", year_month_day(year{2026} / October / 27)) ==
          year_month_day(year{2026} / October / 27));
    using ores::platform::time::time_of_day;
    CHECK(echo(p, ctx, "time", time_of_day(16h, 0min)) == time_of_day(16h, 0min));
    CHECK(echo(p, ctx, "time", time_of_day(23h, 59min, 59s)) == time_of_day(23h, 59min, 59s));

    for (const auto text : {"0",
                            "0.00000000000000000001",
                            "1000000000000000000000000000000",
                            "1",
                            "-1.5",
                            "10000",
                            "0.0001",
                            "123456789.000123",
                            "-0.000000001",
                            "99999999999999999999.99"})
        CHECK(echo(p, ctx, "numeric", dec(text)).to_string() == dec(text).to_string());

    const std::vector<boost::uuids::uuid> ids{id, boost::uuids::random_generator()()};
    CHECK(echo(p, ctx, "uuid[]", ids) == ids);
    CHECK(echo(p, ctx, "text[]", std::vector<std::string>{"a", "", "c"}) ==
          std::vector<std::string>{"a", "", "c"});
    CHECK(echo(p, ctx, "int8[]", std::vector<std::int64_t>{}).empty());
    CHECK(echo(p, ctx, "text", std::optional<std::string>()) == std::nullopt);
    using nullable_texts = std::vector<std::optional<std::string>>;
    CHECK(echo(p, ctx, "text[]", nullable_texts{"a", std::nullopt, ""}) ==
          nullable_texts{"a", std::nullopt, ""});
    CHECK(echo(p, ctx, "text[]", nullable_texts{"a", "b"}) == nullable_texts{"a", "b"});
}

TEST_CASE("an array that states more elements than its bytes hold is refused", "[pq]") {
    std::string bytes;
    codec<std::vector<std::optional<std::string>>>::encode({"a"}, bytes);
    bytes[12] = bytes[13] = bytes[14] = bytes[15] = '\xff';
    const auto in = std::as_bytes(std::span(bytes));
    CHECK_THROWS_AS(codec<std::vector<std::optional<std::string>>>::decode(in), store_error);
    CHECK_THROWS_AS(codec<std::vector<std::string>>::decode(in), store_error);
}

TEST_CASE("the maximum time point is the store's never", "[pq]") {
    ores::testing::scoped_database_helper h;
    pool p(options_of(h), 1);
    const statement<std::tuple<bool>, system_clock::time_point> is_never{
        "pq_is_never", "select $1 = ores_utility_infinity_timestamp_fn()"};
    const statement<std::tuple<system_clock::time_point>> never{
        "pq_never", "select ores_utility_infinity_timestamp_fn()"};
    transact(p, context_of(h), [&](transaction& tx) {
        CHECK(std::get<0>(tx.query(is_never, system_clock::time_point::max()).at(0)));
        CHECK(std::get<0>(tx.query(never).at(0)) == system_clock::time_point::max());
    });
}

TEST_CASE("a time point's bounds survive the codec whatever the clock counts", "[pq]") {
    const auto round_trip = [](system_clock::time_point v) {
        std::string bytes;
        codec<system_clock::time_point>::encode(v, bytes);
        return codec<system_clock::time_point>::decode(std::as_bytes(std::span(bytes)));
    };
    CHECK(round_trip(system_clock::time_point::max()) == system_clock::time_point::max());
    CHECK(round_trip(system_clock::time_point::min()) == system_clock::time_point::min());
    const auto instant = system_clock::time_point(std::chrono::microseconds(1'761'652'800'123'456));
    CHECK(round_trip(instant) == instant);

    // The database's two infinities are its own byte patterns, and both read as
    // the clock's bounds whatever the clock counts -- a clock that counts
    // microseconds reaches below the year 2000 by less than the negative
    // sentinel's own distance, so it cannot be recognised by comparison.
    const auto from_bits = [](std::uint64_t bits) {
        std::string bytes;
        wire::put_u64(bytes, bits);
        return codec<system_clock::time_point>::decode(std::as_bytes(std::span(bytes)));
    };
    CHECK(from_bits(0x8000'0000'0000'0000ULL) == system_clock::time_point::min());
    CHECK(from_bits(0x7FFF'FFFF'FFFF'FFFFULL) == system_clock::time_point::max());
    std::string encoded;
    codec<system_clock::time_point>::encode(system_clock::time_point::min(), encoded);
    CHECK(wire::get_u64(std::as_bytes(std::span(encoded))) == 0x8000'0000'0000'0000ULL);
}

TEST_CASE("the text form and the codec keep the same microsecond", "[pq]") {
    // A clock that counts nanoseconds lands between two microseconds. The
    // instant is taken down to the one it falls in, so the row a codec writes
    // and the text a hand-written query passes name the same value. Each offset
    // is floored to the clock's own tick: libc++ counts microseconds and MSVC
    // counts 100 ns, and neither can add a nanosecond to its time point.
    const auto tick = [](std::chrono::nanoseconds offset) {
        return std::chrono::floor<system_clock::duration>(offset);
    };
    const auto base = system_clock::time_point(std::chrono::microseconds(1'761'652'800'123'456));
    const auto round_trip = [](system_clock::time_point v) {
        std::string bytes;
        codec<system_clock::time_point>::encode(v, bytes);
        return codec<system_clock::time_point>::decode(std::as_bytes(std::span(bytes)));
    };
    for (const auto below : {0, 1, 499, 999}) {
        const auto instant = base + tick(std::chrono::nanoseconds(below));
        CAPTURE(below);
        CHECK(round_trip(instant) == base);
        CHECK(ores::platform::time::datetime::to_iso8601_utc(instant) ==
              "2025-10-28T12:00:00.123456Z");
    }
    // Before the epoch the same instant falls in the microsecond below it.
    const auto before = system_clock::time_point(tick(std::chrono::nanoseconds(-500)));
    CHECK(ores::platform::time::datetime::to_iso8601_utc(before) == "1969-12-31T23:59:59.999999Z");
    CHECK(round_trip(before) == system_clock::time_point(std::chrono::microseconds(-1)));
}

TEST_CASE("the never sentinel is the last second of 9999 alone", "[pq]") {
    // The sentinel names one second, not a year: a value in 9999 that is not
    // that second is a value, and reading it as never would make a row that is
    // not current read as current. A clock that counts nanoseconds cannot hold
    // a year-9999 instant at all, so the case asserts what it can: the value is
    // not the sentinel.
    CHECK(parse_timestamp_text(ores::database::repository::MAX_TIMESTAMP) ==
          system_clock::time_point::max());
    CHECK(to_text(system_clock::time_point::max()).bytes ==
          ores::database::repository::MAX_TIMESTAMP);
    CHECK(parse_timestamp_text("9999-01-01T00:00:00.000000") != system_clock::time_point::max());
    CHECK(parse_timestamp_text("9999-12-31T23:59:58.000000") != system_clock::time_point::max());
}

TEST_CASE("an unsigned value the column cannot hold is refused", "[pq]") {
    // The column's type is signed, so the top bit is the sign: a value past the
    // signed maximum would be stored as a negative number rather than fail.
    CHECK_THROWS_AS(encode_param(std::numeric_limits<std::uint16_t>::max()), store_error);
    CHECK_THROWS_AS(encode_param(std::numeric_limits<std::uint64_t>::max()), store_error);
    CHECK(encode_param(std::numeric_limits<std::int16_t>::max()).bytes == "\x7f\xff");
    CHECK(encode_param(static_cast<std::uint16_t>(32767)).bytes == "\x7f\xff");
    CHECK(encode_param(static_cast<std::uint64_t>(std::numeric_limits<std::int64_t>::max()))
              .bytes.size() == 8);
}

TEST_CASE("a statement is prepared once on a connection and run many times", "[pq]") {
    ores::testing::scoped_database_helper h;
    pool p(options_of(h), 1);
    const statement<std::tuple<std::int32_t>, std::int32_t> twice{"pq_twice", "select $1 * 2"};
    for (std::int32_t i = 0; i < 3; ++i) {
        const auto doubled =
            transact(p, context_of(h), [&](transaction& tx) { return tx.query(twice, i); });
        CHECK(std::get<0>(doubled.at(0)) == 2 * i);
    }
    CHECK(twice.counters().prepares.load() == 1);
    CHECK(twice.counters().executions.load() == 3);
}

TEST_CASE("a tally counts the statements its thread runs and nothing outside it", "[pq]") {
    ores::testing::scoped_database_helper h;
    pool p(options_of(h), 1);
    const statement<std::tuple<std::int32_t>, std::int32_t> one{"pq_tally_one", "select $1"};
    const auto run = [&] {
        transact(p, context_of(h), [&](transaction& tx) { return tx.query(one, 1); });
    };

    run();
    statement_tally outer;
    run();
    {
        statement_tally inner;
        run();
        run();
        CHECK(inner.executions() == 2);
    }
    CHECK(outer.executions() == 3);
}

TEST_CASE("one connection carries no tenant or party from one transaction to the next", "[pq]") {
    ores::testing::scoped_database_helper h;
    pool p(options_of(h), 1);
    const auto fresh = settings_between(p);
    auto first = context_of(h);
    first.tenant = random_tenant();
    first.party = boost::uuids::random_generator()();
    auto second = context_of(h);
    second.tenant = random_tenant();

    transact(p, first, [&](transaction& tx) {
        fresh_probe(tx);
        tx.execute(protect_probe);
        tx.execute(probe_policy);
        tx.execute(insert_probe, first.tenant, std::string("first"));
        CHECK(std::get<0>(tx.query(current_party).at(0)) == boost::uuids::to_string(*first.party));
    });
    transact(p, second, [&](transaction& tx) {
        CHECK(std::get<0>(tx.query(current_tenant).at(0)) == second.tenant.to_string());
        CHECK_FALSE(std::get<0>(tx.query(current_party).at(0)).has_value());
        CHECK(std::get<0>(tx.query(count_probe).at(0)) == 0);
    });
    transact(
        p, first, [&](transaction& tx) { CHECK(std::get<0>(tx.query(count_probe).at(0)) == 1); });

    CHECK(settings_between(p) == fresh);
    CHECK(settings_between(p).first != first.tenant.to_string());
}

TEST_CASE("a unit of work commits on return, rolls back on a throw and always gives back", "[pq]") {
    ores::testing::scoped_database_helper h;
    pool p(options_of(h), 1);
    const auto ctx = context_of(h);
    transact(p, ctx, [&](transaction& tx) { fresh_probe(tx); });

    CHECK_THROWS_AS(transact(p,
                             ctx,
                             [&](transaction& tx) {
                                 tx.execute(insert_probe, ctx.tenant, std::string("lost"));
                                 throw std::runtime_error("the work failed");
                             }),
                    std::runtime_error);
    CHECK(p.idle() == 1);
    CHECK(transact(p, ctx, [&](transaction& tx) {
              return std::get<0>(tx.query(count_probe).at(0));
          }) == 0);

    transact(p, ctx, [&](transaction& tx) {
        tx.execute(insert_probe, ctx.tenant, std::string("kept"));
    });
    CHECK(p.idle() == 1);
    CHECK(transact(p, ctx, [&](transaction& tx) {
              return std::get<0>(tx.query(count_probe).at(0));
          }) == 1);
}

TEST_CASE("a store error says whether to retry", "[pq]") {
    ores::testing::scoped_database_helper h;
    pool p(options_of(h), 1);
    const auto ctx = context_of(h);
    const statement<std::tuple<>> serialization{
        "pq_serialization", "do $$ begin raise exception using errcode = '40001'; end $$"};
    const statement<std::tuple<std::int32_t>> divide{"pq_divide", "select 1 / 0"};

    try {
        transact(p, ctx, [&](transaction& tx) { tx.execute(serialization); });
        FAIL("the serialization failure did not throw");
    } catch (const store_error& e) {
        CHECK(e.sqlstate() == "40001");
        CHECK(e.retryable());
    }
    try {
        transact(p, ctx, [&](transaction& tx) { tx.query(divide); });
        FAIL("the division by zero did not throw");
    } catch (const store_error& e) {
        CHECK(e.sqlstate() == "22012");
        CHECK_FALSE(e.retryable());
    }
    CHECK(transact(p, ctx, [&](transaction& tx) {
              return std::get<0>(tx.query(current_tenant).at(0));
          }) == ctx.tenant.to_string());
}

TEST_CASE("a batch goes out in one pipeline and a bulk load through copy", "[pq][direct]") {
    ores::testing::scoped_database_helper h;
    pool p(options_of(h), 1);
    const auto ctx = context_of(h);
    transact(p, ctx, [&](transaction& tx) { fresh_probe(tx); });

    const auto touched = transact(p, ctx, [&](transaction& tx) {
        transaction::batch b;
        for (int i = 0; i < 3; ++i)
            b.add(insert_probe, ctx.tenant, "batched " + std::to_string(i));
        return tx.run(b);
    });
    CHECK(touched == std::vector<std::uint64_t>{1, 1, 1});

    std::vector<std::tuple<ores::utility::uuid::tenant_id, std::string>> rows;
    for (int i = 0; i < 1000; ++i)
        rows.emplace_back(ctx.tenant, "copied " + std::to_string(i));
    const auto copied = transact(
        p, ctx, [&](transaction& tx) { return tx.copy_in("pq_probe", "tenant, label", rows); });
    CHECK(copied == 1000);
    CHECK(transact(p, ctx, [&](transaction& tx) {
              return std::get<0>(tx.query(count_probe).at(0));
          }) == 1003);
}

TEST_CASE("a pool that stays busy refuses with a retryable error", "[pq]") {
    ores::testing::scoped_database_helper h;
    pool p(options_of(h), 1, {}, std::chrono::milliseconds(20));
    const auto held = p.acquire();
    try {
        (void)p.acquire();
        FAIL("the second acquire did not throw");
    } catch (const store_error& e) {
        CHECK(e.retryable());
    }
}

TEST_CASE("a listener names its own endpoint while the service keeps its own", "[pq]") {
    ores::testing::scoped_database_helper h;
    const auto service = options_of(h);
    ores::database::context ctx(service, h.tenant_id(), "", h.db_user());

    // A context that names no listener endpoint listens where it works.
    CHECK(ctx.listener_connection_options().host == service.host);
    CHECK(ctx.listener_connection_options().port == service.port);

    // A service whose traffic goes to a pooler names PostgreSQL's port here, and
    // only here: the pool the rest of the context uses does not move.
    ctx.set_listener_endpoint("postgres.internal", 5432);
    CHECK(ctx.listener_connection_options().host == "postgres.internal");
    CHECK(ctx.listener_connection_options().port == 5432);
    CHECK(ctx.connection_options().host == service.host);
    CHECK(ctx.connection_options().port == service.port);
}

TEST_CASE("a pool grows only when a caller waits for a connection", "[pq]") {
    ores::testing::scoped_database_helper h;
    pool p(options_of(h),
           pool_settings{.floor = 1, .ceiling = 3, .idle_after = std::chrono::seconds(30)});
    CHECK(p.size() == 1);
    CHECK(p.idle() == 1);

    // A lease that finds a connection idle opens none.
    {
        const auto lone = p.acquire();
        CHECK(p.size() == 1);
    }
    CHECK(p.size() == 1);
    CHECK(p.idle() == 1);

    // Two callers at once find nothing idle, so the pool opens up to them.
    const auto first = p.acquire();
    const auto second = p.acquire();
    CHECK(p.size() == 2);
    const auto third = p.acquire();
    CHECK(p.size() == 3);

    // Every connection of the burst answers: they are leases, not reservations.
    for (const auto* lease : {&first, &second, &third}) {
        const result r(PQexec(lease->get().native(), "select 1"));
        REQUIRE(r.status() == PGRES_TUPLES_OK);
    }
    CHECK(p.idle() == 0);
}

TEST_CASE("a burst that reaches the ceiling refuses the caller after it", "[pq]") {
    ores::testing::scoped_database_helper h;
    pool p(options_of(h),
           pool_settings{.floor = 1, .ceiling = 2, .idle_after = std::chrono::seconds(30)},
           {},
           std::chrono::milliseconds(20));
    const auto first = p.acquire();
    const auto second = p.acquire();
    REQUIRE(p.size() == 2);
    try {
        (void)p.acquire();
        FAIL("the third acquire did not throw");
    } catch (const store_error& e) {
        CHECK(e.retryable());
    }
}

TEST_CASE("a connection above the floor is closed once it has been idle", "[pq]") {
    ores::testing::scoped_database_helper h;
    pool p(options_of(h),
           pool_settings{.floor = 1, .ceiling = 2, .idle_after = std::chrono::milliseconds(100)});
    {
        const auto first = p.acquire();
        const auto second = p.acquire();
        REQUIRE(p.size() == 2);
    }
    CHECK(eventually([&p] { return p.size() == 1; }));

    // The floor is not above the rule: it stays, however long the pool is quiet.
    std::this_thread::sleep_for(std::chrono::milliseconds(300));
    CHECK(p.size() == 1);
    CHECK(p.idle() == 1);
}

TEST_CASE("a ceiling below the floor is raised to the floor", "[pq]") {
    ores::testing::scoped_database_helper h;
    pool p(options_of(h),
           pool_settings{.floor = 2, .ceiling = 1, .idle_after = std::chrono::seconds(30)});
    CHECK(p.settings().floor == 2);
    CHECK(p.settings().ceiling == 2);
    CHECK(p.size() == 2);
}

TEST_CASE("a pool given one number keeps it and opens no more", "[pq]") {
    ores::testing::scoped_database_helper h;
    pool p(options_of(h), 2);
    CHECK(p.settings().floor == 2);
    CHECK(p.settings().ceiling == 2);
    CHECK(p.size() == 2);
    CHECK(p.idle() == 2);
}

TEST_CASE("a connection given back inside a transaction is reset before its next lease", "[pq]") {
    ores::testing::scoped_database_helper h;
    pool p(options_of(h), 1);
    {
        const auto lease = p.acquire();
        const result begun(PQexec(lease.get().native(), "begin"));
        REQUIRE(begun.status() == PGRES_COMMAND_OK);
        REQUIRE_FALSE(lease.get().idle());
    }
    const auto lease = p.acquire();
    CHECK(lease.get().idle());
}

TEST_CASE("a connection the server closed is reset before its next lease", "[pq][direct]") {
    ores::testing::scoped_database_helper h;
    pool p(options_of(h), 1);
    const auto pid_of = [](const pool::lease& lease) {
        const result r(PQexec(lease.get().native(), "select pg_backend_pid()"));
        REQUIRE(r.status() == PGRES_TUPLES_OK);
        return std::string(PQgetvalue(r.native(), 0, 0));
    };
    std::string closed;
    {
        const auto lease = p.acquire();
        closed = pid_of(lease);
    }

    // The server ends the backend as a restart does: the socket is closed under a
    // connection the pool still holds as idle.
    pool other(options_of(h), 1);
    {
        const auto lease = other.acquire();
        const auto sql = "select pg_terminate_backend(" + closed + ", 5000)";
        const result ended(PQexec(lease.get().native(), sql.c_str()));
        REQUIRE(ended.status() == PGRES_TUPLES_OK);
        REQUIRE(std::string(PQgetvalue(ended.native(), 0, 0)) == "t");
    }

    const auto lease = p.acquire();
    CHECK(pid_of(lease) != closed);
}

TEST_CASE("a statement that fails to prepare reports its own error, not the abort after it",
          "[pq][direct]") {
    ores::testing::scoped_database_helper h;
    pool p(options_of(h), 1);
    const auto ctx = context_of(h);
    const statement<std::tuple<std::int32_t>> broken{"pq_broken", "selec 1"};
    const statement<std::tuple<std::int32_t>> fine{"pq_fine", "select 1"};
    try {
        transact(p, ctx, [&](transaction& tx) {
            transaction::batch b;
            b.add(broken).add(fine);
            tx.run(b);
        });
        FAIL("the broken statement did not throw");
    } catch (const store_error& e) {
        CHECK(e.sqlstate() == "42601");
        CHECK_FALSE(e.retryable());
    }
    CHECK(transact(p, ctx, [&](transaction& tx) { return std::get<0>(tx.query(fine).at(0)); }) ==
          1);
}

TEST_CASE("a statement built at run time binds every value it is given", "[pq]") {
    ores::testing::scoped_database_helper h;
    pool p(options_of(h), 1);
    const auto ctx = context_of(h);
    transact(p, ctx, [&](transaction& tx) {
        fresh_probe(tx);
        transaction::batch b;
        for (const auto* label : {"red", "green", "blue", "o'brien"})
            b.add(insert_probe, ctx.tenant, std::string(label));
        tx.run(b);
    });

    dynamic_statement s("select label from pq_probe where label = any(");
    s.append(s.bind(std::vector<std::string>{"green", "o'brien", "missing"}));
    s.append(") and label <> ").append(s.bind(std::string("red"))).append(" order by label");
    const auto rows = transact(p, ctx, [&](transaction& tx) { return tx.query<std::string>(s); });
    REQUIRE(rows.size() == 2);
    CHECK(std::get<0>(rows[0]) == "green");
    CHECK(std::get<0>(rows[1]) == "o'brien");
}

TEST_CASE("a context reaches the layer through one pool that every copy shares", "[pq]") {
    ores::testing::scoped_database_helper h;
    const auto& ctx = h.context();
    const auto other = random_tenant();
    const auto scoped = ctx.with_tenant(other, "someone");
    CHECK(&scoped.pq_pool() == &ctx.pq_pool());

    const auto seen = ores::database::transact(
        scoped, [&](transaction& tx) { return std::get<0>(tx.query(current_tenant).at(0)); });
    CHECK(seen == other.to_string());
    CHECK(scoped.pq_session().actor == "someone");
}

TEST_CASE("a context re-scoped inside a unit of work is refused", "[pq]") {
    ores::testing::scoped_database_helper h;
    ores::database::repository::unit_of_work uow(h.context());

    CHECK_THROWS_AS(uow.ctx().with_tenant(random_tenant(), "someone"), std::logic_error);
}

TEST_CASE("a call on a committed unit of work is refused", "[pq]") {
    ores::testing::scoped_database_helper h;
    ores::database::repository::unit_of_work uow(h.context());
    uow.commit();
    try {
        ores::database::transact(uow.ctx(), [](transaction&) {});
        FAIL("the call ran outside any transaction");
    } catch (const store_error& e) {
        CHECK_FALSE(e.retryable());
    }
}

TEST_CASE("a text statement fills an entity's text fields", "[pq]") {
    ores::testing::scoped_database_helper h;
    pool p(options_of(h), 1);
    const auto ctx = context_of(h);
    using ores::database::repository::db_timestamp;
    const fixed_statement create{"pq_text_create",
                                 "create temp table if not exists pq_text (id uuid not null,"
                                 " n integer not null, big bigint not null, flag boolean not null,"
                                 " at timestamptz not null, note text)"};
    const fixed_statement insert{"pq_text_insert",
                                 "insert into pq_text values ($1, $2, $3, $4, $5, $6)"};
    const fixed_statement read{"pq_text_read",
                               "select id, n, big, flag, at, note from pq_text where n = $1"};
    const std::string id = "3f2504e0-4f89-11d3-9a0c-0305e82c3301";
    const auto at = ores::platform::time::datetime::from_iso8601_utc("2026-10-27T18:30:00+00");
    const auto rows = transact(p, ctx, [&](transaction& tx) {
        tx.run(create, {});
        const std::vector<param> values{to_text(id),
                                        to_text(42),
                                        to_text(std::int64_t{9'000'000'000}),
                                        to_text(true),
                                        to_text(at),
                                        to_text(std::optional<std::string>())};
        tx.run(insert, values);
        const std::vector<param> key{to_text(42)};
        return tx.run(read, key);
    });
    REQUIRE(rows.rows() == 1);
    CHECK(from_text<std::string>(rows, 0, 0) == id);
    CHECK(from_text<int>(rows, 0, 1) == 42);
    CHECK(from_text<std::int64_t>(rows, 0, 2) == 9'000'000'000);
    CHECK(from_text<bool>(rows, 0, 3));
    CHECK(std::string(rows.text(0, 4)).ends_with("+00"));
    CHECK(from_text<db_timestamp>(rows, 0, 4) == at);
    CHECK_FALSE(from_text<std::optional<std::string>>(rows, 0, 5).has_value());
}

TEST_CASE("a text statement reads the store's never back as never", "[pq]") {
    ores::testing::scoped_database_helper h;
    pool p(options_of(h), 1);
    const auto ctx = context_of(h);
    using ores::database::repository::db_timestamp;
    // The store renders its infinity in the text form the layer parses, so the
    // sentinel survives the text path and not only the binary one.
    const fixed_statement read{"pq_text_never",
                               "select ores_utility_infinity_timestamp_fn()::text"};
    const auto rows = transact(p, ctx, [&](transaction& tx) { return tx.run(read, {}); });
    REQUIRE(rows.rows() == 1);
    CHECK(from_text<db_timestamp>(rows, 0, 0) == db_timestamp::max());
}

TEST_CASE("a list read's conditions bind their values and order by the key", "[pq]") {
    ores::testing::scoped_database_helper h;
    pool p(options_of(h), 1);
    const auto ctx = context_of(h);
    transact(p, ctx, [&](transaction& tx) {
        fresh_probe(tx);
        transaction::batch b;
        for (const auto* label : {"alpha", "beta", "gamma", "o'brien"})
            b.add(insert_probe, ctx.tenant, std::string(label));
        tx.run(b);
    });
    namespace w = ores::database::pq::where;
    dynamic_statement s("select label from pq_probe where ");
    const auto condition =
        w::all_of({w::one_of("label", std::vector<std::string>{"alpha", "o'brien", "gamma"}),
                   w::contains_any({"label"}, "A")});
    s.append(condition(s));
    s.append(w::order_by({"label"}, true, {"label"}));
    const auto rows = transact(p, ctx, [&](transaction& tx) { return tx.query<std::string>(s); });
    REQUIRE(rows.size() == 2);
    CHECK(std::get<0>(rows[0]) == "gamma");
    CHECK(std::get<0>(rows[1]) == "alpha");
}

TEST_CASE("a pool that cannot connect waits between its attempts and then gives up", "[pq]") {
    const connection_options unreachable{.host = "127.0.0.1", .port = 1, .dbname = "none"};
    const open_policy policy{
        .attempts = 3, .wait = std::chrono::seconds(1), .shape = backoff::linear};

    const auto began = std::chrono::steady_clock::now();
    try {
        pool p(unreachable, 1, policy);
        FAIL("a pool opened against a port nothing listens on");
    } catch (const store_error& e) {
        CHECK(e.retryable());
    }
    const auto took = std::chrono::steady_clock::now() - began;

    // Linear waits of one and two seconds sit between the three attempts.
    CHECK(took >= std::chrono::seconds(3));
    CHECK(took < std::chrono::seconds(10));
}

TEST_CASE("a pool with one attempt gives up at once", "[pq]") {
    const connection_options unreachable{.host = "127.0.0.1", .port = 1, .dbname = "none"};

    const auto began = std::chrono::steady_clock::now();
    CHECK_THROWS_AS(pool(unreachable, 1, open_policy{.attempts = 1}), store_error);
    CHECK(std::chrono::steady_clock::now() - began < std::chrono::seconds(1));
}

TEST_CASE("a time with a fraction of a second is not a time of day", "[pq]") {
    std::string half_past_noon;
    wire::put_u64(half_past_noon, 43'200'500'000);
    const auto bytes = std::as_bytes(std::span(half_past_noon.data(), half_past_noon.size()));
    CHECK_THROWS(codec<ores::platform::time::time_of_day>::decode(bytes));
}

TEST_CASE("a server time of 24:00:00 is not a time of day", "[pq]") {
    std::string midnight_at_the_end;
    wire::put_u64(midnight_at_the_end, 86'400'000'000);
    const auto bytes =
        std::as_bytes(std::span(midnight_at_the_end.data(), midnight_at_the_end.size()));
    CHECK_THROWS(codec<ores::platform::time::time_of_day>::decode(bytes));
}
