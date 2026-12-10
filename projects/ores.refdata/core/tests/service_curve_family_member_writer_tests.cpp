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

#include "ores.refdata.core/service/curve_family_member_writer.hpp"
#include <boost/uuid/string_generator.hpp>
#include <boost/uuid/uuid_io.hpp>
#include <catch2/catch_test_macros.hpp>
#include <stdexcept>
#include <string>
#include <vector>

namespace {

using ores::refdata::domain::ir_curve_bootstrap_config;
using ores::refdata::domain::ir_curve_bootstrap_pillar;
using ores::refdata::service::curve_family_member_writer;
using ores::refdata::workflow::curve_family_member_add_request;

boost::uuids::uuid member_uuid(const std::string& tail) {
    return boost::uuids::string_generator{}("00000000-0000-4000-8000-" + tail);
}

ir_curve_bootstrap_config member_anchor() {
    ir_curve_bootstrap_config c;
    c.id = member_uuid("000000000001");
    c.party_id = member_uuid("000000000099");
    c.name = "USD-LIBOR-6M-UNSECURED";
    c.currency_code = "USD";
    c.curve_family_role = "FUNDING";
    c.funding_basis_code = "UNSECURED";
    return c;
}

ir_curve_bootstrap_config member_source() {
    ir_curve_bootstrap_config c;
    c.id = member_uuid("000000000002");
    c.version = 4;
    c.party_id = member_uuid("000000000099");
    c.name = "USD-LIBOR-3M";
    c.currency_code = "USD";
    c.index_tenor = "3M";
    c.curve_family_role = "PROJECTION";
    c.funding_basis_code = "OIS";
    c.discount_curve_config_id = member_uuid("000000000003");
    c.day_count_convention = "A360";
    return c;
}

std::vector<ir_curve_bootstrap_pillar> member_source_pillars() {
    std::vector<ir_curve_bootstrap_pillar> out;
    for (int i : {1, 0}) {
        ir_curve_bootstrap_pillar p;
        p.id = member_uuid("00000000001" + std::to_string(i));
        p.version = 2;
        p.bootstrap_config_id = member_uuid("000000000002");
        p.sequence_index = i;
        p.end_tenor_code = i == 0 ? "3M" : "1Y";
        p.market_series_id = member_uuid("00000000005" + std::to_string(i));
        out.push_back(p);
    }
    return out;
}

curve_family_member_add_request member_request() {
    curve_family_member_add_request r;
    r.anchor_config_id = "00000000-0000-4000-8000-000000000001";
    r.source_config_id = "00000000-0000-4000-8000-000000000002";
    r.config_id = "00000000-0000-4000-8000-000000000077";
    r.output_series_id = "00000000-0000-4000-8000-000000000078";
    r.name = "USD-LIBOR-3M-UNSECURED";
    r.modified_by = "trader";
    r.change_reason_code = "system.new_record";
    return r;
}

}

TEST_CASE("a_member_discounts_off_the_anchor_and_reads_the_source_quotes",
          "[curve_family_member_writer]") {
    const auto m = curve_family_member_writer::derive(
        member_request(), member_anchor(), member_source(), member_source_pillars());

    CHECK(boost::uuids::to_string(m.config.id) == "00000000-0000-4000-8000-000000000077");
    CHECK(boost::uuids::to_string(m.config.output_series_id) ==
          "00000000-0000-4000-8000-000000000078");
    CHECK(m.config.version == 0);
    CHECK(m.config.name == "USD-LIBOR-3M-UNSECURED");
    CHECK(m.config.curve_family_role == "PROJECTION");
    CHECK(m.config.funding_basis_code == "UNSECURED");
    CHECK(m.config.discount_curve_config_id == member_anchor().id);
    CHECK(m.config.index_tenor == "3M");
    CHECK(m.config.day_count_convention == "A360");
    CHECK(m.config.modified_by == "trader");

    REQUIRE(m.pillars.size() == 2);
    CHECK(m.pillars[0].sequence_index == 0);
    CHECK(m.pillars[1].sequence_index == 1);
    for (const auto& p : m.pillars) {
        CHECK(p.bootstrap_config_id == m.config.id);
        CHECK(p.version == 0);
        CHECK(p.party_id == member_anchor().party_id);
    }
    CHECK(m.pillars[0].market_series_id == member_uuid("000000000050"));
    CHECK(m.pillars[0].id != member_uuid("000000000010"));
}

TEST_CASE("a_member_derived_twice_has_the_same_pillar_identifiers",
          "[curve_family_member_writer]") {
    const auto a = curve_family_member_writer::derive(
        member_request(), member_anchor(), member_source(), member_source_pillars());
    const auto b = curve_family_member_writer::derive(
        member_request(), member_anchor(), member_source(), member_source_pillars());
    REQUIRE(a.pillars.size() == b.pillars.size());
    for (std::size_t i = 0; i < a.pillars.size(); ++i)
        CHECK(a.pillars[i].id == b.pillars[i].id);
    CHECK(a.pillars[0].id != a.pillars[1].id);
}

TEST_CASE("a_member_is_refused_an_anchor_that_is_not_a_funding_curve_of_its_currency",
          "[curve_family_member_writer]") {
    auto projection_anchor = member_anchor();
    projection_anchor.curve_family_role = "PROJECTION";
    CHECK_THROWS_AS(
        curve_family_member_writer::derive(
            member_request(), projection_anchor, member_source(), member_source_pillars()),
        std::invalid_argument);

    auto euro_anchor = member_anchor();
    euro_anchor.currency_code = "EUR";
    CHECK_THROWS_AS(curve_family_member_writer::derive(
                        member_request(), euro_anchor, member_source(), member_source_pillars()),
                    std::invalid_argument);

    CHECK_THROWS_AS(
        curve_family_member_writer::derive(
            member_request(), member_anchor(), member_anchor(), member_source_pillars()),
        std::invalid_argument);

    CHECK_THROWS_AS(
        curve_family_member_writer::derive(member_request(), member_anchor(), member_source(), {}),
        std::invalid_argument);

    auto other_party = member_source();
    other_party.party_id = member_uuid("000000000098");
    CHECK_THROWS_AS(curve_family_member_writer::derive(
                        member_request(), member_anchor(), other_party, member_source_pillars()),
                    std::invalid_argument);
}
