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
 */
#include "ores.marketdata.api/messaging/fx_vol_surface_operation_protocol.hpp"
#include "ores.marketdata.api/messaging/ir_vol_surface_operation_protocol.hpp"
#include "ores.marketdata.service/app/build_health.hpp"
#include "ores.marketdata.service/app/derived_market_object_kind.hpp"
#include "ores.marketdata.service/app/produced_object_reader.hpp"
#include "ores.utility/codec/json_codec.hpp"
#include <algorithm>
#include <catch2/catch_test_macros.hpp>
#include <chrono>
#include <string>
#include <utility>
#include <vector>

constexpr const char* produced_object_tags = "[produced_objects]";

namespace {

using ores::marketdata::messaging::fx_vol_missing_pillar;
using ores::marketdata::messaging::fx_vol_pillar_fit;
using ores::marketdata::messaging::fx_vol_violation;
using ores::marketdata::messaging::list_produced_objects_request;
using ores::marketdata::messaging::produced_build_message;
using ores::marketdata::messaging::produced_object;
using ores::marketdata::service::app::last_build_measure;
using ores::marketdata::service::app::messages_after;
using ores::marketdata::service::app::recorded_build_message;
using ores::marketdata::service::app::derived_kind;
using ores::marketdata::service::app::page_of_produced_objects;
using ores::marketdata::service::app::produced_asset_class;
using ores::marketdata::service::app::produced_kind_code;
using ores::marketdata::service::app::produced_object_facts;
using ores::marketdata::service::app::produced_object_of;
using ores::marketdata::service::app::curve_pillar;
using ores::marketdata::service::app::last_attempt;
using ores::marketdata::service::app::lacks_of;
using ores::marketdata::service::app::lacks_setup;
using ores::marketdata::service::app::never_built_of;
using ores::utility::codec::json::write;

/**
 * The pillars of a curve a market could state. A pillar whose forward is given
 * breaks the floor of the forward rate.
 */
std::vector<curve_pillar> curve_pillars(double last_forward = 0.0451) {
    const std::vector<std::pair<std::string, double>> shape{
        {"1M", 0.0410}, {"1Y", 0.0440}, {"5Y", 0.0432}, {"10Y", 0.0451}};
    const std::vector<double> years{1.0 / 12.0, 1.0, 5.0, 10.0};
    std::vector<curve_pillar> pillars;
    for (std::size_t i = 0; i < shape.size(); ++i)
        pillars.push_back({.tenor = shape[i].first,
                           .year_fraction = years[i],
                           .discount_factor = 0.9,
                           .zero_rate = shape[i].second,
                           .forward_rate = shape[i].second,
                           .input_age_hours = 1.0});
    pillars.back().forward_rate = last_forward;
    return pillars;
}

produced_object_facts curve_facts(const std::vector<curve_pillar>& pillars) {
    return {.kind = derived_kind::curve,
            .name = "USD-SOFR",
            .subject_id = "config-usd",
            .publish_id = "publish-usd",
            .party_id = "party-1",
            .fits = write(pillars)};
}

produced_object_facts fx_surface_facts(const std::vector<fx_vol_violation>& violations = {}) {
    const std::vector<fx_vol_pillar_fit> pillars{
        {.point = "1W_ATM", .expiry = "1W", .label = "ATM", .error = 0.0002},
        {.point = "1M_ATM", .expiry = "1M", .label = "ATM", .error = 0.0001}};
    return {.kind = derived_kind::fx_vol_surface,
            .name = "EURUSD_SSVI",
            .publish_id = "publish-eurusd",
            .converged = true,
            .max_error = 0.0002,
            .fits = write(pillars),
            .violations = write(violations),
            .missing = write(std::vector<fx_vol_missing_pillar>{})};
}

produced_object named(std::string name, std::string health, std::string asset_class = "fx") {
    produced_object object;
    object.name = std::move(name);
    object.health = std::move(health);
    object.asset_class = std::move(asset_class);
    object.kind = object.asset_class == "fx" ? "fx_vol_surface" : "curve";
    return object;
}

std::vector<std::string> names_of(const std::vector<produced_object>& objects) {
    std::vector<std::string> names;
    for (const auto& object : objects)
        names.push_back(object.name);
    return names;
}

}

TEST_CASE("each kind names its code and its asset class", produced_object_tags) {
    CHECK(produced_kind_code(derived_kind::curve) == "curve");
    CHECK(produced_kind_code(derived_kind::fx_forward) == "fx_forward");
    CHECK(produced_kind_code(derived_kind::fx_vol_surface) == "fx_vol_surface");
    CHECK(produced_kind_code(derived_kind::ir_vol_surface) == "ir_vol_surface");
    CHECK(produced_asset_class(derived_kind::curve) == "rates");
    CHECK(produced_asset_class(derived_kind::ir_vol_surface) == "rates");
    CHECK(produced_asset_class(derived_kind::fx_forward) == "fx");
    CHECK(produced_asset_class(derived_kind::fx_vol_surface) == "fx");
}

TEST_CASE("a clean fx surface is read as green with its measures", produced_object_tags) {
    const auto object = produced_object_of(fx_surface_facts());

    CHECK(object.kind == "fx_vol_surface");
    CHECK(object.asset_class == "fx");
    CHECK(object.name == "EURUSD_SSVI");
    CHECK(object.health == "green");
    CHECK(object.measures.size() == 7);
    for (const auto& measure : object.measures)
        CHECK(measure.grade == "green");
}

TEST_CASE("an fx surface with a butterfly arbitrage is read as red, and the measure names it",
          produced_object_tags) {
    const auto object = produced_object_of(fx_surface_facts(
        {{.kind = "butterfly", .expiry = "1W", .description = "negative density"}}));

    CHECK(object.health == "red");
    bool found = false;
    for (const auto& measure : object.measures) {
        if (measure.code != "butterfly_arbitrage")
            continue;
        found = true;
        CHECK(measure.grade == "red");
        CHECK(measure.sense == "at_most");
        CHECK(measure.where == std::vector<std::string>{"1W"});
    }
    CHECK(found);
}

TEST_CASE("an interest rate surface with a cell that lacks a level is read as amber",
          produced_object_tags) {
    const std::vector<ores::marketdata::messaging::ir_vol_cell_fit> cells{
        {.expiry = "1Y", .term = "5Y", .max_error = 0.00001, .quotes = 5}};
    const std::vector<ores::marketdata::messaging::ir_vol_missing_cell> missing{
        {.expiry = "10Y", .term = "30Y", .missing_levels = {"+100"}}};
    const produced_object_facts facts{
        .kind = derived_kind::ir_vol_surface,
        .name = "USD-SWAPTION",
        .max_error = 0.00001,
        .fits = write(cells),
        .violations = write(std::vector<ores::marketdata::messaging::ir_vol_violation>{}),
        .missing = write(missing)};
    const auto object = produced_object_of(facts);

    CHECK(object.asset_class == "rates");
    CHECK(object.health == "amber");
    CHECK(object.measures.size() == 4);
}

TEST_CASE("a surface whose calibration is not legible is red and says so", produced_object_tags) {
    auto facts = fx_surface_facts();
    facts.fits = "";
    const auto partial_record = produced_object_of(facts);
    CHECK(partial_record.health == "red");
    REQUIRE(partial_record.measures.size() == 1);
    CHECK(partial_record.measures.front().code == "calibration_record_legible");

    facts.fits = "not json";
    CHECK(produced_object_of(facts).health == "red");
}

TEST_CASE("a surface whose calibration record the session cannot see states no health",
          produced_object_tags) {
    auto facts = fx_surface_facts();
    facts.fits = "";
    facts.violations = "";
    facts.missing = "";
    const auto unseen = produced_object_of(facts);
    CHECK(unseen.health == "none");
    CHECK(unseen.measures.empty());

    facts.kind = derived_kind::ir_vol_surface;
    CHECK(produced_object_of(facts).health == "none");
}

TEST_CASE("a curve and a forward ladder state no measure and answer the health none",
          produced_object_tags) {
    const auto curve = produced_object_of({.kind = derived_kind::curve, .name = "USD-SOFR"});
    CHECK(curve.health == "none");
    CHECK(curve.measures.empty());
    CHECK(curve.asset_class == "rates");

    const auto ladder = produced_object_of({.kind = derived_kind::fx_forward, .name = "EURUSD"});
    CHECK(ladder.health == "none");
    CHECK(ladder.asset_class == "fx");
}

TEST_CASE("a page is ordered red, amber, none and green, and by name within a health",
          produced_object_tags) {
    const auto response = page_of_produced_objects({named("D", "green"),
                                                    named("C", "none"),
                                                    named("B", "amber"),
                                                    named("Z", "red"),
                                                    named("A", "red"),
                                                    named("E", "green")},
                                                   {});

    CHECK(response.success);
    CHECK(response.total == 6);
    CHECK(names_of(response.objects) == std::vector<std::string>{"A", "Z", "B", "C", "D", "E"});
}

TEST_CASE("a page is filtered by asset class, kind, health and name", produced_object_tags) {
    const std::vector<produced_object> objects{named("EURUSD_SSVI", "red"),
                                               named("USDTRY_SSVI", "green"),
                                               named("USD-SOFR", "none", "rates"),
                                               named("EUR-ESTR", "none", "rates")};

    CHECK(page_of_produced_objects(objects, {.asset_class = "rates"}).total == 2);
    CHECK(page_of_produced_objects(objects, {.kind = "curve"}).total == 2);
    CHECK(names_of(page_of_produced_objects(objects, {.health = "red"}).objects) ==
          std::vector<std::string>{"EURUSD_SSVI"});
    CHECK(names_of(page_of_produced_objects(objects, {.search = "usdtry"}).objects) ==
          std::vector<std::string>{"USDTRY_SSVI"});
    CHECK(page_of_produced_objects(objects, {.asset_class = "fx", .health = "amber"}).total == 0);
}

TEST_CASE("the total counts the filtered set, and the page is the slice asked for",
          produced_object_tags) {
    const std::vector<produced_object> objects{
        named("A", "green"), named("B", "green"), named("C", "green"), named("D", "green")};

    const auto second = page_of_produced_objects(objects, {.offset = 2, .limit = 1});
    CHECK(second.total == 4);
    CHECK(names_of(second.objects) == std::vector<std::string>{"C"});

    const auto beyond = page_of_produced_objects(objects, {.offset = 9, .limit = 5});
    CHECK(beyond.total == 4);
    CHECK(beyond.objects.empty());
}

TEST_CASE("objects of one name and party page alike whatever order they are read in",
          produced_object_tags) {
    auto first = named("EURUSD", "green");
    first.publish_id = "a";
    auto second = named("EURUSD", "green");
    second.publish_id = "b";

    const auto forward = page_of_produced_objects({first, second}, {});
    const auto backward = page_of_produced_objects({second, first}, {});
    REQUIRE(forward.objects.size() == 2);
    CHECK(forward.objects.front().publish_id == "a");
    CHECK(backward.objects.front().publish_id == "a");
}

TEST_CASE("a page holds at most five hundred objects whatever the request asks",
          produced_object_tags) {
    std::vector<produced_object> objects;
    for (int i = 0; i < 600; ++i)
        objects.push_back(named("N" + std::to_string(i), "green"));

    const auto response = page_of_produced_objects(objects, {.limit = 4000000000U});
    CHECK(response.total == 600);
    CHECK(response.objects.size() == 500);
}

TEST_CASE("a surface takes the fault of the ladder it reads, and names the surface at fault",
          produced_object_tags) {
    using ores::marketdata::service::app::produced_objects_of;
    const std::vector<derived_kind> every_kind{derived_kind::curve,
                                               derived_kind::fx_forward,
                                               derived_kind::fx_vol_surface,
                                               derived_kind::ir_vol_surface};
    auto faulty = fx_surface_facts(
        {{.kind = "butterfly", .expiry = "1W", .description = "negative density"}});
    faulty.subject_id = "blueprint-a";
    faulty.party_id = "party-1";

    produced_object_facts curve{.kind = derived_kind::curve,
                                .name = "USD-SOFR",
                                .subject_id = "config-usd",
                                .publish_id = "publish-usd",
                                .party_id = "party-1"};
    produced_object_facts ladder{
        .kind = derived_kind::fx_forward,
        .name = "EUR/USD",
        .subject_id = "EUR/USD",
        .publish_id = "publish-eurusd-ladder",
        .party_id = "party-1",
        .inputs = {{.kind = derived_kind::curve, .subject_id = "config-usd"},
                   {.kind = derived_kind::curve, .subject_id = "config-eur"}}};
    auto surface = fx_surface_facts();
    surface.name = "EURUSD_SSVI";
    surface.subject_id = "blueprint-b";
    surface.party_id = "party-1";
    surface.inputs = {{.kind = derived_kind::fx_forward, .subject_id = "EUR/USD"}};

    const std::vector<produced_object_facts> facts{faulty, curve, ladder, surface};
    const auto objects = produced_objects_of(facts, every_kind);
    REQUIRE(objects.size() == 4);

    CHECK(objects[0].health == "red");
    CHECK(objects[0].own_health == "red");
    CHECK(objects[0].inherited.empty());

    CHECK(objects[1].health == "none");
    CHECK(objects[1].own_health == "none");

    const auto& read_ladder = objects[2];
    CHECK(read_ladder.own_health == "none");
    CHECK(read_ladder.health == "red");
    REQUIRE(read_ladder.inputs.size() == 2);
    CHECK(read_ladder.inputs[0].name == "USD-SOFR");
    CHECK(read_ladder.inputs[0].in_use);
    CHECK(read_ladder.inputs[1].name == "config-eur");
    CHECK_FALSE(read_ladder.inputs[1].in_use);
    REQUIRE(read_ladder.inherited.size() == 1);
    CHECK(read_ladder.inherited.front().measure == "not_built");
    CHECK(read_ladder.inherited.front().source.subject_id == "config-eur");

    const auto& read_surface = objects[3];
    CHECK(read_surface.own_health == "green");
    CHECK(read_surface.health == "red");
    REQUIRE(read_surface.inherited.size() == 1);
    const auto& issue = read_surface.inherited.front();
    CHECK(issue.source.kind == "curve");
    CHECK(issue.source.subject_id == "config-eur");
    REQUIRE(issue.chain.size() == 2);
    CHECK(issue.chain[0].name == "EUR/USD");
    CHECK(issue.chain[1].subject_id == "config-eur");
}

TEST_CASE("an input of another party is not the input of an object", produced_object_tags) {
    using ores::marketdata::service::app::produced_objects_of;
    const std::vector<derived_kind> kinds{derived_kind::curve, derived_kind::fx_forward};
    const std::vector<produced_object_facts> facts{
        {.kind = derived_kind::curve,
         .name = "USD-SOFR",
         .subject_id = "config-usd",
         .party_id = "party-2"},
        {.kind = derived_kind::fx_forward,
         .name = "EUR/USD",
         .subject_id = "EUR/USD",
         .party_id = "party-1",
         .inputs = {{.kind = derived_kind::curve, .subject_id = "config-usd"}}}};
    const auto objects = produced_objects_of(facts, kinds);

    CHECK(objects[1].health == "red");
    REQUIRE(objects[1].inputs.size() == 1);
    CHECK_FALSE(objects[1].inputs.front().in_use);
}

TEST_CASE("an input of a kind the caller may not read is left out, and is not read as a fault",
          produced_object_tags) {
    using ores::marketdata::service::app::produced_objects_of;
    const std::vector<derived_kind> kinds{derived_kind::fx_forward};
    const std::vector<produced_object_facts> facts{
        {.kind = derived_kind::fx_forward,
         .name = "EUR/USD",
         .subject_id = "EUR/USD",
         .party_id = "party-1",
         .inputs = {{.kind = derived_kind::curve, .subject_id = "config-usd"}}}};
    const auto objects = produced_objects_of(facts, kinds);

    REQUIRE(objects.size() == 1);
    CHECK(objects.front().health == "none");
    CHECK(objects.front().inputs.empty());
    CHECK(objects.front().inherited.empty());
}

TEST_CASE("two sets of one subject and party are both answered, each with its own grade",
          produced_object_tags) {
    using ores::marketdata::service::app::produced_objects_of;
    const std::vector<derived_kind> kinds{derived_kind::fx_vol_surface};
    auto first = fx_surface_facts();
    first.subject_id = "blueprint-a";
    first.publish_id = "one";
    auto second = fx_surface_facts(
        {{.kind = "butterfly", .expiry = "1W", .description = "negative density"}});
    second.subject_id = "blueprint-a";
    second.publish_id = "two";
    const std::vector<produced_object_facts> facts{first, second};
    const auto objects = produced_objects_of(facts, kinds);

    REQUIRE(objects.size() == 2);
    CHECK(objects[0].health == "green");
    CHECK(objects[1].own_health == "red");
    CHECK(objects[1].health == "red");
}

TEST_CASE("a curve is graded from the pillars its publish stored", produced_object_tags) {
    const auto sound = produced_object_of(curve_facts(curve_pillars()));
    CHECK(sound.health == "green");
    CHECK_FALSE(sound.measures.empty());

    const auto faulty = produced_object_of(curve_facts(curve_pillars(-0.5)));
    CHECK(faulty.health == "red");
    const auto floor = std::ranges::find(
        faulty.measures, "forward_floor", &ores::marketdata::messaging::produced_measure::code);
    REQUIRE(floor != faulty.measures.end());
    CHECK(floor->grade == "red");
    CHECK(floor->where == std::vector<std::string>{"10Y"});
}

TEST_CASE("a curve whose publish stored no pillar has no health, and one not legible is red",
          produced_object_tags) {
    CHECK(produced_object_of(curve_facts({})).health == "none");

    auto facts = curve_facts(curve_pillars());
    facts.fits = "{";
    const auto illegible = produced_object_of(facts);
    CHECK(illegible.health == "red");
    REQUIRE(illegible.measures.size() == 1);
}

TEST_CASE("a ladder and its surface inherit the fault of a curve, with the curve as the source",
          produced_object_tags) {
    using ores::marketdata::service::app::produced_objects_of;
    const std::vector<derived_kind> kinds{
        derived_kind::curve, derived_kind::fx_forward, derived_kind::fx_vol_surface};
    produced_object_facts ladder{
        .kind = derived_kind::fx_forward,
        .name = "EUR/USD",
        .subject_id = "EUR/USD",
        .party_id = "party-1",
        .inputs = {{.kind = derived_kind::curve, .subject_id = "config-usd"}}};
    auto surface = fx_surface_facts();
    surface.subject_id = "blueprint-a";
    surface.party_id = "party-1";
    surface.inputs = {{.kind = derived_kind::fx_forward, .subject_id = "EUR/USD"}};
    const std::vector<produced_object_facts> facts{
        curve_facts(curve_pillars(-0.5)), ladder, surface};
    const auto objects = produced_objects_of(facts, kinds);

    REQUIRE(objects.size() == 3);
    CHECK(objects[1].own_health == "none");
    CHECK(objects[1].health == "red");
    CHECK(objects[2].own_health == "green");
    CHECK(objects[2].health == "red");
    REQUIRE_FALSE(objects[2].inherited.empty());
    const auto& issue = objects[2].inherited.front();
    CHECK(issue.source.name == "USD-SOFR");
    CHECK(issue.measure == "forward_floor");
    CHECK(issue.chain.size() == 2);
}

TEST_CASE("a page counts the objects by health and each measure, whatever health it shows",
          produced_object_tags) {
    using ores::marketdata::service::app::produced_objects_of;
    const std::vector<derived_kind> kinds{derived_kind::curve, derived_kind::fx_vol_surface};
    auto faulty = fx_surface_facts(
        {{.kind = "butterfly", .expiry = "1W", .description = "negative density"}});
    faulty.subject_id = "blueprint-a";
    auto sound = fx_surface_facts();
    sound.subject_id = "blueprint-b";
    const std::vector<produced_object_facts> facts{faulty, sound, curve_facts(curve_pillars())};

    const auto page =
        page_of_produced_objects(produced_objects_of(facts, kinds), {.health = "red"});

    CHECK(page.total == 1);
    const auto count_of = [&](const std::string& kind, const std::string& health) {
        std::uint32_t count = 0;
        for (const auto& entry : page.health_counts)
            if (entry.kind == kind && entry.health == health)
                count += entry.count;
        return count;
    };
    CHECK(count_of("fx_vol_surface", "red") == 1);
    CHECK(count_of("fx_vol_surface", "green") == 1);
    CHECK(count_of("curve", "green") == 1);

    const auto butterfly = std::ranges::find_if(page.measure_counts, [](const auto& entry) {
        return entry.code == "butterfly_arbitrage" && entry.asset_class == "fx";
    });
    REQUIRE(butterfly != page.measure_counts.end());
    CHECK(butterfly->stated == 2);
    CHECK(butterfly->not_green == 1);
}

namespace {

using namespace std::chrono_literals;

const std::chrono::system_clock::time_point set_in_use{std::chrono::sys_days{2026y / 12 / 7}};

produced_build_message attempt(std::string severity,
                               std::chrono::system_clock::time_point at,
                               std::string text = "No curve of TRY is published.") {
    return {.severity = std::move(severity),
            .at = at,
            .step = "apply",
            .code = severity == "error" ? "refused" : "deferred",
            .text = std::move(text)};
}

}

TEST_CASE("an attempt before the set in use is not a message of the object", produced_object_tags) {
    const std::vector<recorded_build_message> last{
        {.message = attempt("error", set_in_use - 1h), .as_of = set_in_use}};

    CHECK(messages_after(last, set_in_use, set_in_use).empty());
    CHECK(messages_after(last, set_in_use - 2h, set_in_use).size() == 1);
}

TEST_CASE(
    "an attempt at an older market instant than the set in use is not a message of the object",
    produced_object_tags) {
    const std::vector<recorded_build_message> last{
        {.message = attempt("error", set_in_use + 1h), .as_of = set_in_use - 24h}};

    CHECK(messages_after(last, set_in_use, set_in_use).empty());
    CHECK(messages_after(last, set_in_use, set_in_use - 24h).size() == 1);
}

TEST_CASE("an object whose last build was refused is red, and states the reason",
          produced_object_tags) {
    auto facts = curve_facts(curve_pillars());
    facts.built_at = set_in_use;
    facts.messages = {attempt("error", set_in_use + 1h)};

    const auto object = produced_object_of(facts);

    CHECK(object.own_health == "red");
    const auto stated = std::ranges::find_if(
        object.measures, [](const auto& measure) { return measure.code == last_build_measure; });
    REQUIRE(stated != object.measures.end());
    CHECK(stated->grade == "red");
    REQUIRE(stated->messages.size() == 1);
    CHECK(stated->messages.front().text == "No curve of TRY is published.");
    CHECK(std::ranges::count_if(
              object.measures, [](const auto& measure) { return !measure.messages.empty(); }) == 1);
}

TEST_CASE("an object whose last build waits on an input is amber", produced_object_tags) {
    auto facts = curve_facts(curve_pillars());
    facts.messages = {attempt("warning", set_in_use + 1h, "The inputs have not arrived.")};

    const auto object = produced_object_of(facts);

    CHECK(object.own_health == "amber");
}

TEST_CASE("an object with no message of a build states no measure of its last build",
          produced_object_tags) {
    const auto object = produced_object_of(curve_facts(curve_pillars()));

    CHECK(std::ranges::none_of(
        object.measures, [](const auto& measure) { return measure.code == last_build_measure; }));
}

TEST_CASE("a refused build makes an object red that states no other measure",
          produced_object_tags) {
    produced_object_facts facts{.kind = derived_kind::fx_forward,
                                .name = "EUR/TRY",
                                .subject_id = "EUR/TRY",
                                .party_id = "party-1"};
    CHECK(produced_object_of(facts).own_health == "none");

    facts.messages = {attempt("error", set_in_use + 1h)};

    CHECK(produced_object_of(facts).own_health == "red");
}

TEST_CASE("an object that was never built is red, has no publish, and states its last attempt",
          produced_object_tags) {
    const auto asked = std::chrono::system_clock::time_point{std::chrono::seconds{1'800'000'000}};
    const last_attempt attempt{
        .kind = derived_kind::fx_forward,
        .party_id = "a-party",
        .subject_id = "EUR/TRY",
        .name = "EUR/TRY",
        .messages = {{.message = {.severity = "warning",
                                  .at = asked + std::chrono::hours{1},
                                  .step = "apply",
                                  .code = "deferred",
                                  .text = "The quotes of TRY have not arrived."},
                      .as_of = asked}}};

    const auto object = produced_object_of(never_built_of(attempt));

    CHECK(object.kind == "fx_forward");
    CHECK(object.name == "EUR/TRY");
    CHECK(object.subject_id == "EUR/TRY");
    CHECK(object.publish_id.empty());
    CHECK(object.as_of == asked);
    CHECK(object.health == "red");
    REQUIRE(object.measures.size() == 1);
    CHECK(object.measures.front().code == last_build_measure);
    REQUIRE(object.measures.front().messages.size() == 1);
    CHECK(object.measures.front().messages.front().text == "The quotes of TRY have not arrived.");
}

TEST_CASE("an object that reads one never built takes its fault, and names it as not in use",
          produced_object_tags) {
    const auto asked = std::chrono::system_clock::time_point{std::chrono::seconds{1'800'000'000}};
    auto surface = fx_surface_facts();
    surface.inputs = {{.kind = derived_kind::fx_forward, .subject_id = "EUR/TRY"}};
    const auto ladder = never_built_of({.kind = derived_kind::fx_forward,
                                        .party_id = surface.party_id,
                                        .subject_id = "EUR/TRY",
                                        .name = "EUR/TRY",
                                        .messages = {{.message = {.severity = "error",
                                                                  .at = asked,
                                                                  .step = "raise",
                                                                  .code = "refused",
                                                                  .text = "No curve of TRY."},
                                                      .as_of = asked}}});
    const std::vector<produced_object_facts> facts{surface, ladder};
    const std::vector<derived_kind> kinds{derived_kind::fx_forward, derived_kind::fx_vol_surface};

    const auto objects = produced_objects_of(facts, kinds);

    REQUIRE(objects.size() == 2);
    CHECK(objects.front().health == "red");
    REQUIRE(objects.front().inputs.size() == 1);
    CHECK_FALSE(objects.front().inputs.front().in_use);
    REQUIRE(objects.front().inherited.size() == 1);
    CHECK(objects.front().inherited.front().measure == last_build_measure);
}

namespace {

last_attempt
ladder_attempt(std::string party, std::string pair, std::string kind, std::string key) {
    last_attempt attempt{.kind = derived_kind::fx_forward,
                         .party_id = std::move(party),
                         .subject_id = pair,
                         .name = std::move(pair),
                         .messages = {}};
    attempt.messages.push_back({.message = {.severity = "error",
                                            .at = {},
                                            .step = "raise",
                                            .code = "refused",
                                            .text = "An input is missing.",
                                            .about = {.kind = std::move(kind),
                                                      .key = std::move(key),
                                                      .name = {},
                                                      .party_id = {}}},
                                .as_of = {}});
    return attempt;
}

}

TEST_CASE("a subject that lacks only a spot or a funding curve is told apart from any other fault",
          produced_object_tags) {
    CHECK(lacks_setup(ladder_attempt("p", "EUR/HUF", "funding_curve", "HUF")));
    CHECK(lacks_setup(ladder_attempt("p", "XPT/USD", "fx_spot", "XPT/USD")));
    CHECK_FALSE(lacks_setup(ladder_attempt("p", "EUR/TRY", "curve", "a-config")));
    CHECK_FALSE(lacks_setup(ladder_attempt("p", "EUR/TRY", "", "")));

    auto mixed = ladder_attempt("p", "EUR/HUF", "funding_curve", "HUF");
    mixed.messages.push_back(ladder_attempt("p", "EUR/HUF", "", "").messages.front());
    CHECK_FALSE(lacks_setup(mixed));

    auto silent = ladder_attempt("p", "EUR/HUF", "funding_curve", "HUF");
    silent.messages.clear();
    CHECK_FALSE(lacks_setup(silent));
}

TEST_CASE("the lacks of a party are one line for each missing input, with the objects it stops",
          produced_object_tags) {
    const std::vector<last_attempt> not_set_up{
        ladder_attempt("p", "USD/HUF", "funding_curve", "HUF"),
        ladder_attempt("p", "EUR/HUF", "funding_curve", "HUF"),
        ladder_attempt("p", "XPT/USD", "fx_spot", "XPT/USD"),
        ladder_attempt("q", "EUR/HUF", "funding_curve", "HUF")};

    const auto lacks = lacks_of(not_set_up, {});

    REQUIRE(lacks.size() == 3);
    CHECK(lacks[0].kind == "funding_curve");
    CHECK(lacks[0].key == "HUF");
    CHECK(lacks[0].party_id == "p");
    CHECK(lacks[0].object_kind == "fx_forward");
    CHECK(lacks[0].asset_class == "fx");
    CHECK(lacks[0].objects == std::vector<std::string>{"EUR/HUF", "USD/HUF"});
    CHECK(lacks[1].party_id == "q");
    CHECK(lacks[2].kind == "fx_spot");
    CHECK(lacks[2].objects == std::vector<std::string>{"XPT/USD"});
}

TEST_CASE("the lacks follow the asset class, the kind and the search of the request",
          produced_object_tags) {
    const std::vector<last_attempt> not_set_up{
        ladder_attempt("p", "EUR/HUF", "funding_curve", "HUF"),
        ladder_attempt("p", "XPT/USD", "fx_spot", "XPT/USD")};
    ores::marketdata::messaging::list_produced_objects_request rates;
    rates.asset_class = "rates";
    ores::marketdata::messaging::list_produced_objects_request curves;
    curves.kind = "curve";
    ores::marketdata::messaging::list_produced_objects_request huf;
    huf.search = "huf";
    ores::marketdata::messaging::list_produced_objects_request red;
    red.health = "red";

    CHECK(lacks_of(not_set_up, rates).empty());
    CHECK(lacks_of(not_set_up, curves).empty());
    REQUIRE(lacks_of(not_set_up, huf).size() == 1);
    CHECK(lacks_of(not_set_up, huf).front().key == "HUF");
    CHECK(lacks_of(not_set_up, red).size() == 2);
}

namespace {

using ores::marketdata::service::app::produced_spot_facts;
using ores::marketdata::service::app::produced_spot_of;
using ores::marketdata::service::app::spot_tick;

const std::chrono::system_clock::time_point reader_now{std::chrono::hours{1000}};

/// A spot of a party with observations a second apart, the newest given first.
produced_spot_facts spot_facts(const std::string& series, const std::vector<double>& values) {
    produced_spot_facts facts{.pair_code = "EUR/USD",
                              .party_id = "party-1",
                              .series = {.id = series,
                                         .uri = "oresmd://fx/EUR",
                                         .provider = "bloomberg"},
                              .ticks = {}};
    auto at = reader_now - std::chrono::seconds{2};
    for (const auto value : values) {
        facts.ticks.push_back({.at = at, .value = value});
        at -= std::chrono::seconds{1};
    }
    return facts;
}

}

TEST_CASE("a spot is an FX object named by its pair, with its series and no publish",
          produced_object_tags) {
    const auto spot =
        produced_spot_of(spot_facts("series-1", {1.1602, 1.1601, 1.1603, 1.1600, 1.1604}), reader_now);

    CHECK(spot.kind == "fx_spot");
    CHECK(spot.asset_class == "fx");
    CHECK(spot.name == "EUR/USD");
    CHECK(spot.subject_id == "series-1");
    CHECK(spot.publish_id.empty());
    CHECK(spot.series.id == "series-1");
    CHECK(spot.health == "green");
    CHECK(spot.as_of == reader_now - std::chrono::seconds{2});
}

TEST_CASE("a ladder and the surface that reads it take the fault of a spot, and name the spot",
          produced_object_tags) {
    using ores::marketdata::service::app::produced_objects_of;
    const std::vector<derived_kind> kinds{derived_kind::fx_forward, derived_kind::fx_vol_surface};
    produced_object_facts ladder{.kind = derived_kind::fx_forward,
                                 .name = "EUR/USD",
                                 .subject_id = "EUR/USD",
                                 .publish_id = "publish-ladder",
                                 .party_id = "party-1",
                                 .spot_series = {"series-1"}};
    auto surface = fx_surface_facts();
    surface.subject_id = "blueprint-b";
    surface.party_id = "party-1";
    surface.inputs = {{.kind = derived_kind::fx_forward, .subject_id = "EUR/USD"}};
    const std::vector<produced_object_facts> facts{ladder, surface};
    const std::vector<produced_object> spots{
        produced_spot_of(spot_facts("series-1", {1.16, 1.16, 1.16, 1.16, 1.16}), reader_now)};

    const auto objects = produced_objects_of(facts, kinds, spots);
    REQUIRE(objects.size() == 3);

    CHECK(objects[0].kind == "fx_spot");
    CHECK(objects[0].health == "amber");
    CHECK(objects[0].inherited.empty());

    const auto& read_ladder = objects[1];
    CHECK(read_ladder.own_health == "none");
    CHECK(read_ladder.health == "amber");
    REQUIRE(read_ladder.inputs.size() == 1);
    CHECK(read_ladder.inputs.front().kind == "fx_spot");
    CHECK(read_ladder.inputs.front().in_use);
    REQUIRE(read_ladder.inherited.size() == 1);
    CHECK(read_ladder.inherited.front().source.kind == "fx_spot");
    CHECK(read_ladder.inherited.front().source.name == "EUR/USD");
    CHECK(read_ladder.inherited.front().source.subject_id == "series-1");
    CHECK(read_ladder.inherited.front().source.series.uri == "oresmd://fx/EUR");
    CHECK(read_ladder.inherited.front().source.series.provider == "bloomberg");
    CHECK(read_ladder.inherited.front().measure == "spot_moves");

    const auto& read_surface = objects[2];
    CHECK(read_surface.own_health == "green");
    CHECK(read_surface.health == "amber");
    REQUIRE(read_surface.inherited.size() == 1);
    CHECK(read_surface.inherited.front().source.kind == "fx_spot");
}

TEST_CASE("a ladder takes nothing from a spot that is green", produced_object_tags) {
    using ores::marketdata::service::app::produced_objects_of;
    const std::vector<derived_kind> kinds{derived_kind::fx_forward};
    const std::vector<produced_object_facts> facts{{.kind = derived_kind::fx_forward,
                                                    .name = "EUR/USD",
                                                    .subject_id = "EUR/USD",
                                                    .publish_id = "publish-ladder",
                                                    .party_id = "party-1",
                                                    .spot_series = {"series-1"}}};
    const std::vector<produced_object> spots{produced_spot_of(
        spot_facts("series-1", {1.1602, 1.1601, 1.1603, 1.1600, 1.1604}), reader_now)};

    const auto objects = produced_objects_of(facts, kinds, spots);
    REQUIRE(objects.size() == 2);
    CHECK(objects[1].inherited.empty());
    CHECK(objects[1].health == "none");
    REQUIRE(objects[1].inputs.size() == 1);
}

TEST_CASE("a spot that is not given is no input of the ladder that read it, and no fault",
          produced_object_tags) {
    using ores::marketdata::service::app::produced_objects_of;
    const std::vector<derived_kind> kinds{derived_kind::fx_forward};
    const std::vector<produced_object_facts> facts{{.kind = derived_kind::fx_forward,
                                                    .name = "EUR/USD",
                                                    .subject_id = "EUR/USD",
                                                    .publish_id = "publish-ladder",
                                                    .party_id = "party-1",
                                                    .spot_series = {"series-1"}}};

    const auto objects = produced_objects_of(facts, kinds);
    REQUIRE(objects.size() == 1);
    CHECK(objects[0].inputs.empty());
    CHECK(objects[0].health == "none");
}

TEST_CASE("the spots are counted as a kind of FX of their own", produced_object_tags) {
    using ores::marketdata::service::app::produced_objects_of;
    const std::vector<produced_object> spots{
        produced_spot_of(spot_facts("series-1", {1.1602, 1.1601, 1.1603, 1.1600, 1.1604}),
                         reader_now),
        produced_spot_of(spot_facts("series-2", {}), reader_now)};

    const auto answer =
        page_of_produced_objects(produced_objects_of({}, {}, spots), list_produced_objects_request{});

    REQUIRE(answer.health_counts.size() == 2);
    CHECK(answer.health_counts[0].kind == "fx_spot");
    CHECK(answer.health_counts[0].asset_class == "fx");
    CHECK(answer.objects.front().health == "red");
}
