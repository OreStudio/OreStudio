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
#include "ores.marketdata.service/app/curve_family_reader.hpp"
#include <boost/uuid/string_generator.hpp>
#include <boost/uuid/uuid_io.hpp>
#include <algorithm>
#include <catch2/catch_test_macros.hpp>
#include <chrono>
#include <string>
#include <vector>

namespace {

const std::string test_suite("ores.marketdata.service.tests");
const std::string curve_family_tags("[service][curve_family_reader]");

using ores::marketdata::service::app::curve_family_reader;
using ores::marketdata::service::app::curve_family_rows;
using ores::refdata::domain::ir_curve_bootstrap_config;
using namespace std::chrono;

boost::uuids::uuid uuid_of(int n) {
    return boost::uuids::string_generator{}("00000000-0000-4000-8000-" +
                                            std::string(12 - std::to_string(n).size(), '0') +
                                            std::to_string(n));
}

ir_curve_bootstrap_config anchor(int id, std::string name, std::string basis) {
    ir_curve_bootstrap_config c;
    c.id = uuid_of(id);
    c.output_series_id = uuid_of(100 + id);
    c.name = std::move(name);
    c.currency_code = "USD";
    c.curve_family_role = "FUNDING";
    c.funding_basis_code = std::move(basis);
    return c;
}

ir_curve_bootstrap_config projection(int id, std::string name, std::string basis, int anchor_id) {
    auto c = anchor(id, std::move(name), std::move(basis));
    c.curve_family_role = "PROJECTION";
    c.discount_curve_config_id = uuid_of(anchor_id);
    return c;
}

std::vector<std::string> names_of(const auto& members) {
    std::vector<std::string> out;
    for (const auto& m : members)
        out.push_back(m.name);
    return out;
}

}

using namespace ores::logging;

TEST_CASE("a_currency_s_families_are_one_per_anchor_by_basis", curve_family_tags) {
    auto lg(make_logger(test_suite));
    curve_family_rows rows;
    rows.configs = {projection(3, "USD-LIBOR-1M", "OIS", 1),
                    anchor(2, "USD-LIBOR-6M-UNSECURED", "UNSECURED"),
                    anchor(1, "USD-SOFR", "OIS"),
                    projection(4, "USD-LIBOR-1M-UNSECURED", "UNSECURED", 2),
                    projection(5, "USD-LIBOR-6M", "OIS", 1)};

    const auto out = curve_family_reader::compose("USD", {"EUR", "USD"}, rows);
    REQUIRE(out.success);
    CHECK(out.currencies == std::vector<std::string>{"EUR", "USD"});
    REQUIRE(out.families.size() == 2);
    CHECK(out.families[0].funding_basis_code == "OIS");
    CHECK(out.families[0].anchor_name == "USD-SOFR");
    CHECK(out.families[0].member_count == 3);
    CHECK(out.families[1].funding_basis_code == "UNSECURED");
    CHECK(out.families[1].member_count == 2);
    CHECK(out.edges.size() == 3);
}

TEST_CASE("the_members_come_in_the_plan_s_order_anchors_first", curve_family_tags) {
    auto lg(make_logger(test_suite));
    curve_family_rows rows;
    rows.configs = {projection(3, "USD-LIBOR-1M", "OIS", 1),
                    anchor(1, "USD-SOFR", "OIS"),
                    projection(5, "USD-LIBOR-6M", "OIS", 1)};

    const auto out = curve_family_reader::compose("USD", {"USD"}, rows);
    REQUIRE(out.success);
    CHECK(names_of(out.members) ==
          std::vector<std::string>{"USD-SOFR", "USD-LIBOR-1M", "USD-LIBOR-6M"});
    CHECK(out.members[0].level == 0u);
    CHECK(out.members[1].level == 1u);
    CHECK(out.members[1].discount_config_id == boost::uuids::to_string(uuid_of(1)));
    CHECK(out.members[1].blocked_by.empty());
}

TEST_CASE("a_projection_whose_anchor_the_currency_lacks_is_blocked_by_it", curve_family_tags) {
    auto lg(make_logger(test_suite));
    curve_family_rows rows;
    rows.configs = {anchor(1, "USD-SOFR", "OIS"), projection(3, "USD-LIBOR-1M", "OIS", 9)};

    const auto out = curve_family_reader::compose("USD", {"USD"}, rows);
    REQUIRE(out.success);
    REQUIRE(out.members.size() == 2);
    CHECK(out.members[1].name == "USD-LIBOR-1M");
    CHECK_FALSE(out.members[1].level.has_value());
    CHECK(out.members[1].blocked_by == boost::uuids::to_string(uuid_of(9)));
    REQUIRE(out.families.size() == 1);
    CHECK(out.families[0].member_count == 1);
}

TEST_CASE("a_member_carries_its_newest_candidate_and_its_published_set", curve_family_tags) {
    auto lg(make_logger(test_suite));
    curve_family_rows rows;
    rows.configs = {anchor(1, "USD-SOFR", "OIS"), projection(3, "USD-LIBOR-1M", "OIS", 1)};
    const auto as_of = sys_days{2026y / December / 9d} + 12h;

    ores::marketdata::domain::ir_curve_candidate failed;
    failed.as_of = as_of;
    failed.failure_reason = "no quote for pillar '2Y'";
    rows.newest_candidates.emplace(uuid_of(3), failed);

    ores::marketdata::domain::curve_publish published;
    published.as_of = as_of - 24h;
    published.published_at = as_of - 23h;
    rows.published_sets.emplace(uuid_of(1), published);

    const auto out = curve_family_reader::compose("USD", {"USD"}, rows);
    REQUIRE(out.members.size() == 2);
    const auto& sofr = out.members[0];
    CHECK_FALSE(sofr.candidate_as_of.has_value());
    CHECK(sofr.published_as_of == as_of - 24h);
    CHECK(sofr.published_at == as_of - 23h);
    const auto& libor = out.members[1];
    CHECK(libor.candidate_as_of == as_of);
    CHECK(libor.candidate_failure == "no quote for pillar '2Y'");
    CHECK_FALSE(libor.published_as_of.has_value());
}

TEST_CASE("blueprints_that_discount_off_each_other_are_refused", curve_family_tags) {
    auto lg(make_logger(test_suite));
    curve_family_rows rows;
    rows.configs = {projection(3, "USD-A", "OIS", 4), projection(4, "USD-B", "OIS", 3)};

    const auto out = curve_family_reader::compose("USD", {"USD"}, rows);
    CHECK_FALSE(out.success);
    CHECK(out.message.find("cycle") != std::string::npos);
}

TEST_CASE("a_read_names_only_a_party_the_caller_sees", curve_family_tags) {
    auto lg(make_logger(test_suite));
    const auto own = uuid_of(51);
    const auto other = uuid_of(52);
    const auto named = [](const boost::uuids::uuid& id) {
        return boost::uuids::to_string(id);
    };

    CHECK(std::get<boost::uuids::uuid>(curve_family_reader::party_to_read(own, {own}, "")) == own);
    CHECK(std::get<boost::uuids::uuid>(
              curve_family_reader::party_to_read(own, {own, other}, named(other))) == other);
    CHECK(std::get<std::string>(curve_family_reader::party_to_read(own, {own}, named(other))) ==
          "This session cannot read the curve families of that party.");
    CHECK(std::get<boost::uuids::uuid>(
              curve_family_reader::party_to_read(std::nullopt, {}, named(other))) == other);
    CHECK(std::holds_alternative<std::string>(
        curve_family_reader::party_to_read(std::nullopt, {}, "")));
    CHECK(std::holds_alternative<std::string>(
        curve_family_reader::party_to_read(own, {own}, "not-a-uuid")));
}
