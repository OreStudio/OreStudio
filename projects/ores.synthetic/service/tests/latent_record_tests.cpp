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
#include "../src/latent_record.hpp"
#include "../src/latent_round.hpp"
#include "../src/latent_series_writer.hpp"
#include "ores.database/query_builder/execute.hpp"
#include "ores.logging/logger.hpp"
#include "ores.testing/test_database_manager.hpp"
#include <boost/uuid/random_generator.hpp>
#include <boost/uuid/uuid_io.hpp>
#include <algorithm>
#include <catch2/catch_test_macros.hpp>
#include <chrono>
#include <string>
#include <vector>

namespace {

using ores::synthetic::feed::latent_grade;
using ores::synthetic::service::latent_known;
using ores::synthetic::service::latent_reading;
using ores::synthetic::service::latent_record;
using ores::synthetic::service::latent_record_reader;
using namespace std::chrono_literals;

constexpr const char* record_tags = "[latent_record]";

/// An object of the test's own in the environment's record, removed when the test ends.
struct recorded_object final {
    ores::database::context ctx = ores::testing::test_database_manager::make_context();
    std::string name = "test.latent.record." +
                       boost::uuids::to_string(boost::uuids::random_generator()());
    std::chrono::system_clock::time_point now =
        std::chrono::floor<std::chrono::microseconds>(std::chrono::system_clock::now());

    ~recorded_object() {
        static auto lg = ores::logging::make_logger("ores.synthetic.tests.latent_record");
        const auto id = boost::uuids::to_string(ores::synthetic::service::latent_object_id(name));
        for (const auto* table : {"values", "grades", "faults", "views", "coords", "names"}) {
            try {
                ores::database::query_builder::execute_parameterized_command(
                    ctx,
                    std::string("delete from ores_synthetic_latent_") + table +
                        "_tbl where object_id = $1::uuid",
                    {id},
                    lg,
                    "Removing a test object from the latent record");
            } catch (...) {
            }
        }
    }

    /// One grading of a surface whose range check is red or green, sampled at the instant.
    [[nodiscard]] latent_reading
    graded(std::chrono::system_clock::time_point at, latent_grade range, double level) const {
        latent_reading reading;
        reading.since = now - 180s;
        reading.sample.object = name;
        reading.sample.kind = "fx_vol_surface";
        reading.sample.at = at;
        reading.sample.values = {{.label = "1M ATM", .value = level},
                                 {.label = "1M 25P", .value = level + 0.01}};
        reading.sample.views = {{.name = "vendor_a",
                                 .expected = 2,
                                 .delivered = 2,
                                 .stale = 1,
                                 .distance = level / 10,
                                 .allowed = 0.005}};
        reading.checks = {{.code = "range",
                           .grade = range,
                           .reason = range == latent_grade::red ? "Out of range." : "",
                           .where = range == latent_grade::red ?
                                        std::vector<std::string>{"1M 25P"} :
                                        std::vector<std::string>{}},
                          {.code = "inputs"}};
        return reading;
    }

    /// Writes a grading at an instant, as the writer does a round.
    void write(latent_known& known,
               std::chrono::system_clock::time_point at,
               latent_grade range,
               double level) const {
        const std::vector readings{graded(at, range, level)};
        ores::synthetic::service::write_latent_round(
            ctx, ores::synthetic::service::latent_round_of(readings, at, known));
    }

    [[nodiscard]] const latent_record* find(const std::vector<latent_record>& records) const {
        const auto found = std::ranges::find(records, name, &latent_record::name);
        return found == records.end() ? nullptr : &*found;
    }
};

}

TEST_CASE("the record reads back an object's latest grading, its hour and its latest sample",
          record_tags) {
    recorded_object object;
    latent_known known;
    object.write(known, object.now - 180s, latent_grade::red, 0.10);
    object.write(known, object.now - 120s, latent_grade::green, 0.11);
    object.write(known, object.now - 10s, latent_grade::red, 0.12);

    const auto records = latent_record_reader(object.ctx).read(object.now);

    const auto* record = object.find(records);
    REQUIRE(record != nullptr);
    CHECK(record->kind == "fx_vol_surface");
    CHECK(record->graded_at == object.now - 10s);
    REQUIRE(record->checks.size() == 2);
    CHECK(record->checks[0].code == "inputs");
    CHECK(record->checks[1].code == "range");
    CHECK(record->checks[1].grade == latent_grade::red);
    CHECK(record->checks[1].reason == "Out of range.");
    CHECK(record->checks[1].where == std::vector<std::string>{"1M 25P"});

    REQUIRE(record->changes.size() == 3);
    CHECK(record->changes[0].at == object.now - 180s);
    CHECK(record->changes[0].from == latent_grade::green);
    CHECK(record->changes[0].check.grade == latent_grade::red);
    CHECK(record->changes[1].at == object.now - 120s);
    CHECK(record->changes[1].from == latent_grade::red);
    CHECK(record->changes[1].check.grade == latent_grade::green);
    CHECK(record->changes[2].at == object.now - 10s);
    CHECK(record->changes[2].check.code == "range");

    CHECK(record->observed_at == object.now - 10s);
    REQUIRE(record->values.size() == 2);
    CHECK(record->values[0].label == "1M ATM");
    CHECK(record->values[0].value == 0.12);
    CHECK(record->values[1].label == "1M 25P");
    REQUIRE(record->views.size() == 1);
    CHECK(record->views[0].name == "vendor_a");
    CHECK(record->views[0].stale == 1);
    CHECK(record->views[0].distance == 0.12 / 10);
}

TEST_CASE("the record reads an object as it stood at an earlier instant", record_tags) {
    recorded_object object;
    latent_known known;
    object.write(known, object.now - 180s, latent_grade::red, 0.10);
    object.write(known, object.now - 120s, latent_grade::green, 0.11);
    object.write(known, object.now - 10s, latent_grade::red, 0.12);

    const auto records = latent_record_reader(object.ctx).read(object.now - 100s);

    const auto* record = object.find(records);
    REQUIRE(record != nullptr);
    CHECK(record->graded_at == object.now - 120s);
    REQUIRE(record->checks.size() == 2);
    CHECK(record->checks[1].grade == latent_grade::green);
    CHECK(record->checks[1].where.empty());
    CHECK(record->changes.size() == 2);
    REQUIRE(record->values.size() == 2);
    CHECK(record->values[0].value == 0.11);
}

TEST_CASE("an object with no grading in the last minute is not read", record_tags) {
    recorded_object object;
    latent_known known;
    object.write(known, object.now - 120s, latent_grade::green, 0.11);

    const auto records = latent_record_reader(object.ctx).read(object.now);

    CHECK(object.find(records) == nullptr);
}

TEST_CASE("the trace reads each point over the hour and the last turn from green", record_tags) {
    recorded_object object;
    latent_known known;
    object.write(known, object.now - 180s, latent_grade::red, 0.10);
    object.write(known, object.now - 120s, latent_grade::green, 0.11);
    object.write(known, object.now - 60s, latent_grade::green, 0.115);
    object.write(known, object.now - 10s, latent_grade::red, 0.12);

    const auto trace = latent_record_reader(object.ctx).trace(object.name, object.now);

    REQUIRE(trace.paths.size() == 2);
    CHECK(trace.paths[0].label == "1M ATM");
    CHECK(trace.paths[1].label == "1M 25P");
    REQUIRE(trace.paths[0].points.size() == 4);
    CHECK(trace.paths[0].points[0].at == object.now - 180s);
    CHECK(trace.paths[0].points[0].value == 0.10);
    CHECK(trace.paths[0].points[3].at == object.now - 10s);
    CHECK(trace.paths[0].points[3].value == 0.12);

    REQUIRE(trace.turn.has_value());
    CHECK(trace.turn->last_good_at == object.now - 60s);
    CHECK(trace.turn->first_bad_at == object.now - 10s);
    REQUIRE(trace.turn->last_good.size() == 2);
    CHECK(trace.turn->last_good[0].label == "1M ATM");
    CHECK(trace.turn->last_good[0].value == 0.115);
    REQUIRE(trace.turn->first_bad.size() == 2);
    CHECK(trace.turn->first_bad[1].label == "1M 25P");
    CHECK(trace.turn->first_bad[1].value == 0.12 + 0.01);
    REQUIRE(trace.turn->failed.size() == 1);
    CHECK(trace.turn->failed[0].code == "range");
    CHECK(trace.turn->failed[0].grade == latent_grade::red);
    CHECK(trace.turn->failed[0].where == std::vector<std::string>{"1M 25P"});
}

TEST_CASE("the trace draws only the hour, and finds a turn older than it", record_tags) {
    recorded_object object;
    latent_known known;
    object.write(known, object.now - 3h, latent_grade::green, 0.10);
    object.write(known, object.now - 2h, latent_grade::red, 0.11);
    object.write(known, object.now - 10s, latent_grade::red, 0.12);

    const auto trace = latent_record_reader(object.ctx).trace(object.name, object.now);

    REQUIRE(trace.paths.size() == 2);
    REQUIRE(trace.paths[0].points.size() == 1);
    CHECK(trace.paths[0].points[0].value == 0.12);
    REQUIRE(trace.turn.has_value());
    CHECK(trace.turn->last_good_at == object.now - 3h);
    CHECK(trace.turn->first_bad_at == object.now - 2h);
    REQUIRE(trace.turn->first_bad.size() == 2);
    CHECK(trace.turn->first_bad[0].value == 0.11);
}

TEST_CASE("an object that never turned from green has no turn", record_tags) {
    recorded_object object;
    latent_known known;
    object.write(known, object.now - 120s, latent_grade::red, 0.10);
    object.write(known, object.now - 10s, latent_grade::red, 0.11);

    const auto trace = latent_record_reader(object.ctx).trace(object.name, object.now);

    CHECK(trace.paths.size() == 2);
    CHECK(!trace.turn.has_value());
}

TEST_CASE("the trace of an object the record lacks is empty", record_tags) {
    recorded_object object;

    const auto trace = latent_record_reader(object.ctx).trace(object.name, object.now);

    CHECK(trace.paths.empty());
    CHECK(!trace.turn.has_value());
}
