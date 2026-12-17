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
#include "ores.marketdata.service/app/build_health.hpp"
#include "ores.marketdata.service/app/health_propagation.hpp"
#include <algorithm>
#include <catch2/catch_test_macros.hpp>
#include <stdexcept>
#include <string>
#include <vector>

constexpr const char* health_propagation_tags = "[health_propagation]";

namespace {

using ores::marketdata::service::app::build_measure;
using ores::marketdata::service::app::effective_health;
using ores::marketdata::service::app::health_grade;
using ores::marketdata::service::app::health_node;
using ores::marketdata::service::app::health_propagation;
using ores::marketdata::service::app::inherited_issue;
using ores::marketdata::service::app::propagate_health;

using id_list = std::vector<std::string>;

build_measure failing(std::string code, health_grade grade) {
    return {.code = std::move(code), .grade = grade};
}

health_node healthy(std::string id, id_list inputs = {}) {
    return {.id = id,
            .name = "name of " + id,
            .measures = {{.code = "fit_error_worst"}},
            .inputs = std::move(inputs)};
}

health_node faulty(std::string id, std::string measure, health_grade grade, id_list inputs = {}) {
    auto node = healthy(std::move(id), std::move(inputs));
    node.measures.push_back(failing(std::move(measure), grade));
    return node;
}

const effective_health& health_of(const health_propagation& result, const std::string& id) {
    const auto found = std::ranges::find(result.objects, id, &effective_health::id);
    REQUIRE(found != result.objects.end());
    return *found;
}

}

TEST_CASE("objects with no fault and no faulty input are green on both grades",
          health_propagation_tags) {
    const std::vector<health_node> nodes{healthy("curve"), healthy("ladder", {"curve"})};
    const auto result = propagate_health(nodes);

    REQUIRE(result.objects.size() == 2);
    for (const auto& object : result.objects) {
        CHECK(object.own == health_grade::green);
        CHECK(object.effective == health_grade::green);
        CHECK(object.inherited.empty());
        CHECK_FALSE(object.in_cycle);
    }
    CHECK(result.cycles.empty());
}

TEST_CASE("a fault travels three levels and names the object in which it arose",
          health_propagation_tags) {
    const std::vector<health_node> nodes{
        faulty("curve", "shapes_without_information", health_grade::amber),
        healthy("ladder", {"curve"}),
        healthy("surface", {"ladder"})};
    const auto result = propagate_health(nodes);

    const auto& curve = health_of(result, "curve");
    CHECK(curve.own == health_grade::amber);
    CHECK(curve.effective == health_grade::amber);
    CHECK(curve.inherited.empty());
    CHECK_FALSE(curve.inherited_only());

    const auto& ladder = health_of(result, "ladder");
    CHECK(ladder.own == health_grade::green);
    CHECK(ladder.effective == health_grade::amber);
    CHECK(ladder.inherited_only());

    const auto& surface = health_of(result, "surface");
    CHECK(surface.own == health_grade::green);
    CHECK(surface.effective == health_grade::amber);
    REQUIRE(surface.inherited.size() == 1);
    CHECK(surface.inherited.front() == inherited_issue{.source_id = "curve",
                                                       .source_name = "name of curve",
                                                       .measure = "shapes_without_information",
                                                       .grade = health_grade::amber,
                                                       .chain = {"ladder", "curve"}});
}

TEST_CASE("an object keeps its own grade beside the worse grade it inherits",
          health_propagation_tags) {
    const std::vector<health_node> nodes{
        faulty("curve", "forward_floor", health_grade::red),
        faulty("surface", "pillars_quoted", health_grade::amber, {"curve"})};
    const auto result = propagate_health(nodes);
    const auto& surface = health_of(result, "surface");

    CHECK(surface.own == health_grade::amber);
    CHECK(surface.effective == health_grade::red);
    CHECK_FALSE(surface.inherited_only());
}

TEST_CASE("an object with two faulty inputs states an issue for each source",
          health_propagation_tags) {
    const std::vector<health_node> nodes{
        faulty("domestic", "input_age_oldest", health_grade::amber),
        faulty("foreign", "forward_floor", health_grade::red),
        healthy("ladder", {"domestic", "foreign"})};
    const auto result = propagate_health(nodes);
    const auto& ladder = health_of(result, "ladder");

    CHECK(ladder.effective == health_grade::red);
    REQUIRE(ladder.inherited.size() == 2);
    CHECK(ladder.inherited[0].source_id == "domestic");
    CHECK(ladder.inherited[0].chain == id_list{"domestic"});
    CHECK(ladder.inherited[1].source_id == "foreign");
    CHECK(ladder.inherited[1].grade == health_grade::red);
}

TEST_CASE("a source with two failing measures gives an issue for each measure",
          health_propagation_tags) {
    auto curve = faulty("curve", "forward_jump_worst", health_grade::amber);
    curve.measures.push_back(failing("pillars_unmoved", health_grade::amber));
    const std::vector<health_node> nodes{curve, healthy("ladder", {"curve"})};
    const auto result = propagate_health(nodes);
    const auto& ladder = health_of(result, "ladder");

    REQUIRE(ladder.inherited.size() == 2);
    CHECK(ladder.inherited[0].measure == "forward_jump_worst");
    CHECK(ladder.inherited[1].measure == "pillars_unmoved");
}

TEST_CASE("a source reached by two chains is stated once, with its shortest chain",
          health_propagation_tags) {
    const std::vector<health_node> nodes{faulty("curve", "forward_floor", health_grade::red),
                                         healthy("ladder", {"curve"}),
                                         healthy("surface", {"ladder", "curve"})};
    const auto result = propagate_health(nodes);
    const auto& surface = health_of(result, "surface");

    REQUIRE(surface.inherited.size() == 1);
    CHECK(surface.inherited.front().chain == id_list{"curve"});
}

TEST_CASE("an input that was not built makes each object that reads it red",
          health_propagation_tags) {
    health_node curve{.id = "curve", .name = "USD-SOFR", .built = false};
    const std::vector<health_node> nodes{
        curve, healthy("ladder", {"curve"}), healthy("surface", {"ladder"})};
    const auto result = propagate_health(nodes);

    CHECK(health_of(result, "curve").own == health_grade::red);
    const auto& surface = health_of(result, "surface");
    CHECK(surface.own == health_grade::green);
    CHECK(surface.effective == health_grade::red);
    REQUIRE(surface.inherited.size() == 1);
    CHECK(surface.inherited.front().source_name == "USD-SOFR");
    CHECK(surface.inherited.front().measure == "not_built");
    CHECK(surface.inherited.front().chain == id_list{"ladder", "curve"});
}

TEST_CASE("an input that names no object of the set is an input that was not built",
          health_propagation_tags) {
    const std::vector<health_node> nodes{healthy("ladder", {"missing"})};
    const auto result = propagate_health(nodes);

    REQUIRE(result.objects.size() == 1);
    const auto& ladder = result.objects.front();
    CHECK(ladder.effective == health_grade::red);
    REQUIRE(ladder.inherited.size() == 1);
    CHECK(ladder.inherited.front().source_id == "missing");
    CHECK(ladder.inherited.front().measure == "not_built");
}

TEST_CASE("a cycle among the inputs ends the walk and is reported", health_propagation_tags) {
    const std::vector<health_node> nodes{faulty("a", "forward_floor", health_grade::red, {"b"}),
                                         healthy("b", {"c"}),
                                         healthy("c", {"a"}),
                                         healthy("outside", {"a"})};
    const auto result = propagate_health(nodes);

    REQUIRE(result.cycles.size() == 1);
    CHECK(result.cycles.front() == id_list{"a", "b", "c"});
    CHECK(health_of(result, "a").in_cycle);
    CHECK(health_of(result, "b").in_cycle);
    CHECK_FALSE(health_of(result, "outside").in_cycle);

    const auto& a = health_of(result, "a");
    CHECK(a.inherited.empty());
    const auto& c = health_of(result, "c");
    REQUIRE(c.inherited.size() == 1);
    CHECK(c.inherited.front().chain == id_list{"a"});
    CHECK(health_of(result, "outside").effective == health_grade::red);
}

TEST_CASE("an object that reads itself is a cycle of one", health_propagation_tags) {
    const std::vector<health_node> nodes{healthy("a", {"a"})};
    const auto result = propagate_health(nodes);

    CHECK(result.objects.front().in_cycle);
    CHECK(result.objects.front().effective == health_grade::green);
    REQUIRE(result.cycles.size() == 1);
    CHECK(result.cycles.front() == id_list{"a"});
}

TEST_CASE("a set that names one identifier twice is refused", health_propagation_tags) {
    const std::vector<health_node> nodes{healthy("curve"), healthy("curve")};

    CHECK_THROWS_AS(propagate_health(nodes), std::invalid_argument);
}
