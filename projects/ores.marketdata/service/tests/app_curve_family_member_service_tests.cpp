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
#include "ores.marketdata.service/app/curve_family_member_service.hpp"
#include "ores.marketdata.service/app/curve_member_series.hpp"
#include <boost/uuid/string_generator.hpp>
#include <boost/uuid/uuid_io.hpp>
#include <catch2/catch_test_macros.hpp>
#include <string>
#include <variant>
#include <vector>

namespace {

const std::string member_check_tags("[service][curve_family_member_service]");

using ores::marketdata::service::app::curve_batch_result;
using ores::marketdata::service::app::curve_family_member_service;
using ores::marketdata::service::app::curve_member_series;
using ores::marketdata::service::app::prepared_curve;
using ores::marketdata::service::app::prepared_state;
using ores::refdata::domain::ir_curve_bootstrap_config;
using ores::refdata::workflow::curve_family_member_add_request;

const std::string member_check_anchor = "00000000-0000-4000-8000-0000000000a1";
const std::string member_check_source = "00000000-0000-4000-8000-0000000000a2";
const std::string member_check_ois = "00000000-0000-4000-8000-0000000000a3";

ir_curve_bootstrap_config
member_check_config(const std::string& id, std::string name, std::string role, std::string basis) {
    ir_curve_bootstrap_config c;
    c.id = boost::uuids::string_generator{}(id);
    c.name = std::move(name);
    c.currency_code = "USD";
    c.curve_family_role = std::move(role);
    c.funding_basis_code = std::move(basis);
    c.party_id = boost::uuids::string_generator{}("00000000-0000-4000-8000-0000000000c1");
    return c;
}

std::vector<ir_curve_bootstrap_config> member_check_catalogue() {
    auto ois = member_check_config(member_check_ois, "USD-SOFR", "FUNDING", "OIS");
    auto anchor =
        member_check_config(member_check_anchor, "USD-LIBOR-6M-UNSECURED", "FUNDING", "UNSECURED");
    auto source = member_check_config(member_check_source, "USD-LIBOR-3M", "PROJECTION", "OIS");
    source.discount_curve_config_id = ois.id;
    return {ois, anchor, source};
}

curve_family_member_add_request member_check_request() {
    curve_family_member_add_request r;
    r.anchor_config_id = member_check_anchor;
    r.source_config_id = member_check_source;
    return r;
}

}

TEST_CASE("the_checked_member_takes_the_source_place_and_discounts_off_the_anchor",
          member_check_tags) {
    const auto out = curve_family_member_service::catalogue_with_member(member_check_catalogue(),
                                                                        member_check_request());
    REQUIRE(std::holds_alternative<std::vector<ir_curve_bootstrap_config>>(out));
    const auto& configs = std::get<std::vector<ir_curve_bootstrap_config>>(out);
    REQUIRE(configs.size() == 3);
    const auto& member = configs[2];
    CHECK(boost::uuids::to_string(member.id) == member_check_source);
    CHECK(member.discount_curve_config_id == configs[1].id);
    CHECK(member.funding_basis_code == "UNSECURED");
    CHECK(member.curve_family_role == "PROJECTION");
    CHECK(configs[0].name == "USD-SOFR");
}

TEST_CASE("a_member_already_in_the_family_or_copied_from_an_anchor_is_refused", member_check_tags) {
    auto catalogue = member_check_catalogue();
    catalogue[2].discount_curve_config_id = catalogue[1].id;
    const auto already =
        curve_family_member_service::catalogue_with_member(catalogue, member_check_request());
    REQUIRE(std::holds_alternative<std::string>(already));
    CHECK(std::get<std::string>(already) ==
          "The projection USD-LIBOR-3M already discounts off USD-LIBOR-6M-UNSECURED.");

    auto from_anchor = member_check_request();
    from_anchor.source_config_id = member_check_ois;
    CHECK(std::holds_alternative<std::string>(
        curve_family_member_service::catalogue_with_member(member_check_catalogue(), from_anchor)));

    auto unknown = member_check_request();
    unknown.source_config_id = "00000000-0000-4000-8000-0000000000ff";
    CHECK(std::holds_alternative<std::string>(
        curve_family_member_service::catalogue_with_member(member_check_catalogue(), unknown)));
}

TEST_CASE("the_check_reports_the_member_and_the_input_that_keeps_it_out", member_check_tags) {
    const auto catalogue = member_check_catalogue();
    curve_batch_result batch;
    prepared_curve anchor;
    anchor.config = catalogue[1];
    anchor.state = prepared_state::failed;
    anchor.reason = "no quote for pillar '2Y'";
    prepared_curve member;
    member.config = catalogue[2];
    member.state = prepared_state::deferred;
    member.reason = "funding curve 'USD-LIBOR-6M-UNSECURED' did not build";
    batch.outcomes = {anchor, member};

    const auto out =
        curve_family_member_service::outcome_of(batch, member_check_source, "USD-LIBOR-3M-UNS");
    CHECK(out.name == "USD-LIBOR-3M-UNS");
    CHECK(out.state == "deferred");
    CHECK(out.reason == "funding curve 'USD-LIBOR-6M-UNSECURED' did not build");

    curve_batch_result refused;
    refused.refusal.emplace();
    CHECK(curve_family_member_service::outcome_of(refused, member_check_source, "x").state ==
          "failed");
}

TEST_CASE("a_new_member_needs_a_name_no_blueprint_of_the_party_holds", member_check_tags) {
    const auto catalogue = member_check_catalogue();
    CHECK(curve_family_member_service::name_refusal(catalogue, "") == "Name the new blueprint.");
    CHECK(curve_family_member_service::name_refusal(catalogue, "USD-LIBOR-3M") ==
          "The party already holds a blueprint named USD-LIBOR-3M.");
    CHECK(curve_family_member_service::name_refusal(catalogue, "usd libor&3m") ==
          "A blueprint name holds capital letters, digits and hyphens, not usd libor&3m.");
    CHECK(curve_family_member_service::name_refusal(catalogue, "USD-LIBOR-3M-UNSECURED").empty());
}

TEST_CASE("a_member_series_sits_at_the_curve_address_on_the_member_party", member_check_tags) {
    curve_family_member_add_request r;
    r.party_id = "00000000-0000-4000-8000-0000000000b1";
    r.output_series_id = "00000000-0000-4000-8000-0000000000b2";
    r.currency_code = "USD";
    r.name = "USD-LIBOR-3M-UNSECURED";
    const auto s = curve_member_series::make(r);
    CHECK(boost::uuids::to_string(s.id) == r.output_series_id);
    CHECK(boost::uuids::to_string(s.party_id) == r.party_id);
    CHECK(s.oresmd_uri == "oresmd://ir/USD?type=series&instrument=discount&quote=rate&curve_id="
                          "USD-LIBOR-3M-UNSECURED");
    CHECK(s.provider_code == "ore");
    CHECK(s.series_subclass == "yield");
    CHECK(s.derivation_kind == "OBSERVED");

    r.currency_code.clear();
    CHECK_THROWS(curve_member_series::make(r));
}
