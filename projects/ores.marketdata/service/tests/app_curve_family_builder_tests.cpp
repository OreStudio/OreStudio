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
#include "ores.marketdata.service/app/curve_family_builder.hpp"
#include <boost/uuid/string_generator.hpp>
#include <boost/uuid/uuid_io.hpp>
#include <catch2/catch_test_macros.hpp>
#include <string>
#include <vector>

namespace {

const std::string family_build_suite("ores.marketdata.service.tests");
const std::string curve_family_build_tags("[service][curve_family_builder]");

using ores::marketdata::service::curve_build_refusal;
using ores::marketdata::service::curve_build_refusal_kind;
using ores::marketdata::service::app::curve_batch_result;
using ores::marketdata::service::app::curve_family_builder;
using ores::marketdata::service::app::prepared_curve;
using ores::marketdata::service::app::prepared_state;
using ores::refdata::domain::ir_curve_bootstrap_config;

ir_curve_bootstrap_config family_blueprint(const std::string& id, std::string name) {
    ir_curve_bootstrap_config c;
    c.id = boost::uuids::string_generator{}(id);
    c.name = std::move(name);
    return c;
}

prepared_curve
family_outcome(const ir_curve_bootstrap_config& config, prepared_state state, std::string reason) {
    prepared_curve p;
    p.config = config;
    p.state = state;
    p.reason = std::move(reason);
    return p;
}

const std::string family_anchor_id = "00000000-0000-4000-8000-000000000001";
const std::string family_member_id = "00000000-0000-4000-8000-000000000002";

}

using namespace ores::logging;

TEST_CASE("a_family_build_reports_each_member_in_plan_order", curve_family_build_tags) {
    auto lg(make_logger(family_build_suite));
    const auto anchor = family_blueprint(family_anchor_id, "USD-SOFR");
    const auto member = family_blueprint(family_member_id, "USD-LIBOR-3M");
    curve_batch_result batch;
    batch.outcomes = {family_outcome(anchor, prepared_state::solved, ""),
                      family_outcome(member, prepared_state::failed, "no quote for pillar '2Y'")};

    const auto out = curve_family_builder::answer({anchor, member}, batch);
    REQUIRE(out.success);
    REQUIRE(out.outcomes.size() == 2);
    CHECK(out.outcomes[0].config_id == family_anchor_id);
    CHECK(out.outcomes[0].name == "USD-SOFR");
    CHECK(out.outcomes[0].state == "solved");
    CHECK(out.outcomes[0].reason.empty());
    CHECK(out.outcomes[1].state == "failed");
    CHECK(out.outcomes[1].reason == "no quote for pillar '2Y'");
}

TEST_CASE("a_deferred_member_says_what_kept_it_out", curve_family_build_tags) {
    auto lg(make_logger(family_build_suite));
    const auto member = family_blueprint(family_member_id, "USD-LIBOR-3M");
    curve_batch_result batch;
    batch.outcomes = {family_outcome(member, prepared_state::deferred, "USD-SOFR did not solve")};

    const auto out = curve_family_builder::answer({member}, batch);
    REQUIRE(out.outcomes.size() == 1);
    CHECK(out.outcomes[0].state == "deferred");
    CHECK(out.outcomes[0].reason == "USD-SOFR did not solve");
}

TEST_CASE("a_family_that_cannot_be_ordered_names_its_blueprints", curve_family_build_tags) {
    auto lg(make_logger(family_build_suite));
    const auto anchor = family_blueprint(family_anchor_id, "USD-A");
    const auto member = family_blueprint(family_member_id, "USD-B");
    curve_batch_result batch;
    curve_build_refusal refusal;
    refusal.kind = curve_build_refusal_kind::cycle;
    refusal.node_ids = {family_anchor_id, family_member_id};
    batch.refusal = refusal;

    const auto out = curve_family_builder::answer({anchor, member}, batch);
    CHECK_FALSE(out.success);
    CHECK(out.outcomes.empty());
    CHECK(out.message ==
          "The blueprints of this currency discount off each other in a cycle: USD-A, USD-B.");
}
