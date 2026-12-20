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
#include "ores.refdata.api/domain/ir_curve_bootstrap_config.hpp"
#include "ores.synthetic.service/messaging/provisioning_step_handler.hpp"
#include <boost/lexical_cast.hpp>
#include <boost/uuid/uuid.hpp>
#include <catch2/catch_test_macros.hpp>
#include <stdexcept>
#include <string>
#include <vector>

using ores::refdata::domain::ir_curve_bootstrap_config;
using ores::synthetic::messaging::unsecured_funding_series_of;

namespace {

boost::uuids::uuid an_id(const std::string& text) {
    return boost::lexical_cast<boost::uuids::uuid>(text);
}

const auto uk = an_id("0a6f2b1c-3d4e-4f50-8a91-b2c3d4e5f601");
const auto us = an_id("1b7a3c2d-4e5f-4061-9ba2-c3d4e5f60712");

ir_curve_bootstrap_config a_curve(const boost::uuids::uuid& party, const std::string& series) {
    ir_curve_bootstrap_config c;
    c.party_id = party;
    c.currency_code = "GBP";
    c.output_series_id = an_id(series);
    return c;
}

}

TEST_CASE("a_bond_names_its_own_partys_unsecured_funding_curve", "[provisioning]") {
    const std::vector configs{a_curve(us, "2c8b4d3e-5f60-4172-acb3-d4e5f6071823"),
                              a_curve(uk, "3d9c5e4f-6071-4283-bdc4-e5f607182934")};

    CHECK(unsecured_funding_series_of(configs, uk) ==
          an_id("3d9c5e4f-6071-4283-bdc4-e5f607182934"));
}

TEST_CASE("a_party_with_no_unsecured_funding_curve_names_none", "[provisioning]") {
    const std::vector configs{a_curve(us, "2c8b4d3e-5f60-4172-acb3-d4e5f6071823")};

    CHECK_FALSE(unsecured_funding_series_of(configs, uk).has_value());
}

TEST_CASE("a_party_with_two_unsecured_funding_curves_is_refused", "[provisioning]") {
    const std::vector configs{a_curve(uk, "2c8b4d3e-5f60-4172-acb3-d4e5f6071823"),
                              a_curve(uk, "3d9c5e4f-6071-4283-bdc4-e5f607182934")};

    CHECK_THROWS_AS(unsecured_funding_series_of(configs, uk), std::runtime_error);
}
