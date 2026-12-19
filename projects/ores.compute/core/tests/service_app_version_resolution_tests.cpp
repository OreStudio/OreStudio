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
#include "ores.compute.api/generators/app_default_generator.hpp"
#include "ores.compute.api/generators/app_generator.hpp"
#include "ores.compute.api/generators/app_version_generator.hpp"
#include "ores.compute.core/repository/app_default_repository.hpp"
#include "ores.compute.core/repository/app_repository.hpp"
#include "ores.compute.core/repository/app_version_repository.hpp"
#include "ores.compute.core/service/app_version_resolution.hpp"
#include "ores.testing/database_helper.hpp"
#include "ores.testing/make_generation_context.hpp"
#include <boost/uuid/random_generator.hpp>
#include <boost/uuid/uuid_io.hpp>
#include <catch2/catch_test_macros.hpp>
#include <string>
#include <utility>
#include <vector>

/*
 * A run executes the app version somebody chose: its own pin, its report's pin,
 * its tenant's default or the platform's default, in that order. Publishing a
 * version moves no run, and nothing picks the largest of anything.
 */

namespace {

using ores::compute::service::app_version_candidates;
using ores::compute::service::app_version_choice;
using ores::compute::service::app_version_source;
using ores::compute::service::choose_app_version;
using ores::compute::service::resolve_app_version;
using ores::testing::database_helper;

const auto run_pin = boost::uuids::random_generator()();
const auto definition_pin = boost::uuids::random_generator()();
const auto tenant_default = boost::uuids::random_generator()();
const auto platform_default = boost::uuids::random_generator()();

/// A version of @p app written in the test tenant.
ores::compute::domain::app_version
written_version(database_helper& h, const boost::uuids::uuid& app_id, const std::string& engine) {
    auto gen_ctx = ores::testing::make_generation_context(h);
    auto v = ores::compute::generators::generate_synthetic_app_version(gen_ctx);
    v.app_id = app_id;
    v.engine_version = engine;
    v.change_reason_code = "system.test";
    ores::compute::repository::app_version_repository{}.write(h.context(), v);
    return v;
}

/// The platform's app every run that pins nothing executes.
boost::uuids::uuid default_app_id(database_helper& h) {
    const auto found = ores::compute::repository::app_repository{}.read_latest_by_name(
        h.context(), std::string(ores::compute::service::default_app_name));
    REQUIRE(found.size() == 1);
    return found.front().id;
}

}

TEST_CASE("each source is chosen only when every source above it names nothing",
          "[service][app_version_resolution]") {
    app_version_candidates all{.run_pin = run_pin,
                               .definition_pin = definition_pin,
                               .tenant_default = tenant_default,
                               .platform_default = platform_default};
    CHECK(choose_app_version(all) ==
          app_version_choice{.app_version_id = run_pin, .source = app_version_source::run_pin});

    all.run_pin.reset();
    CHECK(choose_app_version(all) ==
          app_version_choice{.app_version_id = definition_pin,
                             .source = app_version_source::definition_pin});

    all.definition_pin.reset();
    CHECK(choose_app_version(all) ==
          app_version_choice{.app_version_id = tenant_default,
                             .source = app_version_source::tenant_default});

    all.tenant_default.reset();
    CHECK(choose_app_version(all) ==
          app_version_choice{.app_version_id = platform_default,
                             .source = app_version_source::platform_default});

    all.platform_default.reset();
    CHECK_FALSE(choose_app_version(all).has_value());
}

TEST_CASE("a run that pins nothing executes the platform default, not the newest version",
          "[service][app_version_resolution]") {
    database_helper h;
    const auto app_id = default_app_id(h);
    written_version(h, app_id, "9.9.99.0-newest");

    const auto resolved = resolve_app_version(h.context(), {});

    REQUIRE(resolved.has_value());
    CHECK(resolved->source == app_version_source::platform_default);
    CHECK(resolved->version.engine_version == "1.8.18.0");
}

TEST_CASE("a pin outranks the defaults, and the run's pin outranks the report's",
          "[service][app_version_resolution]") {
    database_helper h;
    auto gen_ctx = ores::testing::make_generation_context(h);
    auto app = ores::compute::generators::generate_synthetic_app(gen_ctx);
    app.change_reason_code = "system.test";
    ores::compute::repository::app_repository{}.write(h.context(), app);
    const auto pinned_by_report = written_version(h, app.id, "1.0-report");
    const auto pinned_by_run = written_version(h, app.id, "1.0-run");

    const auto by_report =
        resolve_app_version(h.context(), {.definition_pin = pinned_by_report.id});
    REQUIRE(by_report.has_value());
    CHECK(by_report->source == app_version_source::definition_pin);
    CHECK(by_report->version.id == pinned_by_report.id);

    const auto by_run = resolve_app_version(
        h.context(), {.run_pin = pinned_by_run.id, .definition_pin = pinned_by_report.id});
    REQUIRE(by_run.has_value());
    CHECK(by_run->source == app_version_source::run_pin);
    CHECK(by_run->version.id == pinned_by_run.id);
}

TEST_CASE("a pin that names no version is refused with the version it names",
          "[service][app_version_resolution]") {
    database_helper h;
    const auto missing = boost::uuids::random_generator()();

    const auto resolved = resolve_app_version(h.context(), {.run_pin = missing});

    REQUIRE_FALSE(resolved.has_value());
    CHECK(resolved.error().find(boost::uuids::to_string(missing)) != std::string::npos);
    CHECK(resolved.error().find("run_pin") != std::string::npos);
}

TEST_CASE("a tenant's default outranks the platform's, and one of another app is refused",
          "[service][app_version_resolution]") {
    database_helper h;
    const auto app_id = default_app_id(h);
    const auto own = written_version(h, app_id, "1.8.17.0-tenant");

    ores::compute::repository::app_default_repository defaults;
    auto gen_ctx = ores::testing::make_generation_context(h);
    auto row = ores::compute::generators::generate_synthetic_app_default(gen_ctx);
    row.app_id = app_id;
    row.app_version_id = own.id;
    row.change_reason_code = "system.test";
    defaults.write(h.context(), row);

    const auto by_tenant = resolve_app_version(h.context(), {});

    auto other = ores::compute::generators::generate_synthetic_app(gen_ctx);
    other.change_reason_code = "system.test";
    ores::compute::repository::app_repository{}.write(h.context(), other);
    row.app_version_id = written_version(h, other.id, "1.0-other").id;
    row.version = 1;
    defaults.write(h.context(), row);

    const auto foreign = resolve_app_version(h.context(), {});
    defaults.remove(h.context(), boost::uuids::to_string(row.id));

    REQUIRE(by_tenant.has_value());
    CHECK(by_tenant->source == app_version_source::tenant_default);
    CHECK(by_tenant->version.id == own.id);
    REQUIRE_FALSE(foreign.has_value());
    CHECK(foreign.error().find("is not a version of ORE") != std::string::npos);
}

TEST_CASE("a pin may name a version of an app other than ORE",
          "[service][app_version_resolution]") {
    database_helper h;
    auto gen_ctx = ores::testing::make_generation_context(h);
    auto intraday = ores::compute::generators::generate_synthetic_app(gen_ctx);
    intraday.change_reason_code = "system.test";
    ores::compute::repository::app_repository{}.write(h.context(), intraday);
    const auto pinned = written_version(h, intraday.id, "1.0-intraday");

    const auto resolved = resolve_app_version(h.context(), {.run_pin = pinned.id});

    REQUIRE(resolved.has_value());
    CHECK(resolved->source == app_version_source::run_pin);
    CHECK(resolved->version.app_id == intraday.id);
    CHECK(resolved->version.app_id != default_app_id(h));
}

TEST_CASE("a report that names an app takes that app's default, not ORE's",
          "[service][app_version_resolution]") {
    database_helper h;
    auto gen_ctx = ores::testing::make_generation_context(h);
    auto intraday = ores::compute::generators::generate_synthetic_app(gen_ctx);
    intraday.change_reason_code = "system.test";
    ores::compute::repository::app_repository{}.write(h.context(), intraday);
    const auto own = written_version(h, intraday.id, "1.0-intraday");

    const auto without_default = resolve_app_version(h.context(), {.app_id = intraday.id});

    auto row = ores::compute::generators::generate_synthetic_app_default(gen_ctx);
    row.app_id = intraday.id;
    row.app_version_id = own.id;
    row.change_reason_code = "system.test";
    ores::compute::repository::app_default_repository{}.write(h.context(), row);

    const auto with_default = resolve_app_version(h.context(), {.app_id = intraday.id});
    const auto missing_app =
        resolve_app_version(h.context(), {.app_id = boost::uuids::random_generator()()});

    REQUIRE_FALSE(without_default.has_value());
    CHECK(without_default.error().find(intraday.name) != std::string::npos);
    REQUIRE(with_default.has_value());
    CHECK(with_default->source == app_version_source::tenant_default);
    CHECK(with_default->version.id == own.id);
    REQUIRE_FALSE(missing_app.has_value());
    CHECK(missing_app.error().find("does not exist") != std::string::npos);
}

TEST_CASE("the platform seeds ORE-intraday with a default of its own build",
          "[service][app_version_resolution]") {
    database_helper h;
    const auto apps = ores::compute::repository::app_repository{}.read_latest_by_name(
        h.context(), "ORE-intraday");
    REQUIRE(apps.size() == 1);

    const auto resolved = resolve_app_version(h.context(), {.app_id = apps.front().id});

    REQUIRE(resolved.has_value());
    CHECK(resolved->source == app_version_source::platform_default);
    CHECK(resolved->version.engine_version == "1.8.18.0-intraday");
}

TEST_CASE("the build decides the device when neither the run nor its report states one",
          "[service][app_version_resolution]") {
    using ores::compute::service::settle_device;
    using ores::reporting::domain::run_device;
    struct row {
        run_device preferred;
        bool build_has_gpu;
        run_device expected;
    };
    const std::vector<row> rows{{run_device::cpu, false, run_device::cpu},
                                {run_device::cpu, true, run_device::gpu_double},
                                {run_device::gpu_single, false, run_device::cpu},
                                {run_device::gpu_single, true, run_device::gpu_single},
                                {run_device::gpu_double, true, run_device::gpu_double}};

    for (const auto& r : rows) {
        INFO(to_code(r.preferred) << " on a build " << (r.build_has_gpu ? "with" : "without")
                                  << " a GPU");
        const auto device = settle_device(
            {.preferred_device = r.preferred, .gpus = {.any = true, .in_double = true}},
            "1.8.18.0",
            r.build_has_gpu);
        REQUIRE(device.has_value());
        CHECK(*device == r.expected);
    }
}

TEST_CASE("a stated device the build or the grid cannot serve is refused",
          "[service][app_version_resolution]") {
    using ores::compute::service::settle_device;
    using ores::reporting::domain::run_device;

    const auto no_support =
        settle_device({.device = run_device::gpu_single, .gpus = {.any = true, .in_double = true}},
                      "1.8.18.0",
                      false);
    const auto no_node =
        settle_device({.device = run_device::gpu_single, .gpus = {}}, "1.8.18.0-gpu", true);
    const auto served =
        settle_device({.device = run_device::gpu_single, .gpus = {.any = true, .in_double = true}},
                      "1.8.18.0-gpu",
                      true);

    REQUIRE(!no_support.has_value());
    CHECK(no_support.error().find("1.8.18.0 has no GPU support") != std::string::npos);
    REQUIRE(!no_node.has_value());
    CHECK(no_node.error().find("no live compute node has a GPU") != std::string::npos);
    REQUIRE(served.has_value());
    CHECK(*served == run_device::gpu_single);
}

TEST_CASE("double precision is refused when no live card has it",
          "[service][app_version_resolution]") {
    using ores::compute::service::settle_device;
    using ores::reporting::domain::run_device;

    const auto in_double = settle_device(
        {.device = run_device::gpu_double, .gpus = {.any = true}}, "1.8.18.0-gpu", true);
    const auto in_single = settle_device(
        {.device = run_device::gpu_single, .gpus = {.any = true}}, "1.8.18.0-gpu", true);

    REQUIRE(!in_double.has_value());
    CHECK(in_double.error().find("no live compute node has a GPU with double precision") !=
          std::string::npos);
    REQUIRE(in_single.has_value());
    CHECK(*in_single == run_device::gpu_single);
}

TEST_CASE("the platform seeds each GPU app with a default of its own build",
          "[service][app_version_resolution]") {
    database_helper h;
    const std::vector<std::pair<std::string, std::string>> builds{
        {"ORE-gpu", "1.8.18.0-gpu"}, {"ORE-intraday-gpu", "1.8.18.0-intraday-gpu"}};

    for (const auto& [app_name, engine_version] : builds) {
        INFO(app_name);
        const auto apps =
            ores::compute::repository::app_repository{}.read_latest_by_name(h.context(), app_name);
        REQUIRE(apps.size() == 1);

        const auto resolved = resolve_app_version(
            h.context(), {.app_id = apps.front().id, .gpus = {.any = true, .in_double = true}});

        REQUIRE(resolved.has_value());
        CHECK(resolved->source == app_version_source::platform_default);
        CHECK(resolved->version.engine_version == engine_version);
    }
}

TEST_CASE("a pin outranks the app a report names", "[service][app_version_resolution]") {
    database_helper h;
    auto gen_ctx = ores::testing::make_generation_context(h);
    auto intraday = ores::compute::generators::generate_synthetic_app(gen_ctx);
    intraday.change_reason_code = "system.test";
    ores::compute::repository::app_repository{}.write(h.context(), intraday);
    const auto regular = written_version(h, default_app_id(h), "1.0-regular");

    const auto resolved =
        resolve_app_version(h.context(), {.app_id = intraday.id, .definition_pin = regular.id});

    REQUIRE(resolved.has_value());
    CHECK(resolved->source == app_version_source::definition_pin);
    CHECK(resolved->version.id == regular.id);
}
