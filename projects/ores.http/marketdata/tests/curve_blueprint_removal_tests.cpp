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
#include "ores.http/routes/marketdata/curve_blueprint_removal.hpp"
#include "ores.logging/logger.hpp"
#include "ores.refdata.api/domain/ir_curve_bootstrap_config.hpp"
#include "test_suite.hpp"
#include <boost/uuid/string_generator.hpp>
#include <catch2/catch_test_macros.hpp>
#include <optional>
#include <string>

using ores::http::routes::marketdata::curve_blueprint_removal_refusal;
using ores::refdata::domain::ir_curve_bootstrap_config;
using namespace ores::logging;

namespace {

const std::string anchor = "11111111-2222-4333-8444-555555555555";
const std::string first = "11111111-2222-4333-8444-666666666666";
const std::string second = "11111111-2222-4333-8444-777777777777";

boost::uuids::uuid id_of(const std::string& text) {
    return boost::uuids::string_generator()(text);
}

ir_curve_bootstrap_config blueprint(const std::string& id,
                                    const std::string& name,
                                    const std::optional<std::string>& discounts_off) {
    ir_curve_bootstrap_config r;
    r.id = id_of(id);
    r.name = name;
    if (discounts_off)
        r.discount_curve_config_id = id_of(*discounts_off);
    return r;
}

}

TEST_CASE("a_blueprint_no_member_discounts_off_may_be_removed", "[curve]") {
    auto lg(make_logger(test_suite));
    ORES_LOG_SEV(lg, info) << "Testing the removal of a member that nothing reads";

    CHECK(!curve_blueprint_removal_refusal(
        {blueprint(anchor, "USD-SOFR", std::nullopt), blueprint(first, "USD-LIBOR-3M", anchor)},
        id_of(first)));
    CHECK(!curve_blueprint_removal_refusal({}, id_of(first)));
}

TEST_CASE("a_blueprint_members_discount_off_is_refused_by_the_first_name", "[curve]") {
    auto lg(make_logger(test_suite));
    ORES_LOG_SEV(lg, info) << "Testing the refusal of a blueprint two members read";

    CHECK(curve_blueprint_removal_refusal({blueprint(anchor, "USD-SOFR", std::nullopt),
                                           blueprint(second, "USD-LIBOR-6M", anchor),
                                           blueprint(first, "USD-LIBOR-3M", anchor)},
                                          id_of(anchor)) ==
          "Cannot remove the curve blueprint USD-SOFR: USD-LIBOR-3M discounts off it. "
          "Remove the members that read it first.");
}

TEST_CASE("a_refused_blueprint_that_is_not_listed_is_named_by_its_id", "[curve]") {
    auto lg(make_logger(test_suite));
    ORES_LOG_SEV(lg, info) << "Testing the refusal of a blueprint the list does not hold";

    CHECK(curve_blueprint_removal_refusal({blueprint(first, "USD-LIBOR-3M", anchor)},
                                          id_of(anchor)) ==
          "Cannot remove the curve blueprint " + anchor +
              ": USD-LIBOR-3M discounts off it. Remove the members that read it first.");
}
