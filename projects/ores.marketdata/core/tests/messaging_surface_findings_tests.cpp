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
#include "ores.marketdata.core/messaging/surface_findings.hpp"
#include <catch2/catch_test_macros.hpp>

namespace {

using ores::marketdata::messaging::calibrate_fx_vol_surface_response;
using ores::marketdata::messaging::calibrate_ir_vol_surface_response;
using ores::marketdata::messaging::finding_severity;
using ores::marketdata::messaging::findings_of;
using ores::marketdata::messaging::fx_surface_findings;
using ores::marketdata::messaging::fx_vol_pillar_fit;
using ores::marketdata::messaging::ir_surface_findings;
using ores::marketdata::messaging::severity_of;

calibrate_fx_vol_surface_response clean() {
    calibrate_fx_vol_surface_response out;
    out.success = true;
    out.converged = true;
    out.pillars.push_back(fx_vol_pillar_fit{.point = "1M ATM", .error = 0.0001});
    return out;
}

}

TEST_CASE("every kind shares one list of findings and their severities", "[surface_findings]") {
    for (const auto kind : {fx_surface_findings, ir_surface_findings}) {
        CHECK(severity_of("butterfly", kind) == finding_severity::hard);
        CHECK(severity_of("density", kind) == finding_severity::hard);
        CHECK(severity_of("positive_volatility", kind) == finding_severity::hard);
        CHECK(severity_of("beyond_tolerance", kind) == finding_severity::soft);
        CHECK(severity_of("not_converged", kind) == finding_severity::soft);
        CHECK(severity_of("a_check_nobody_classified", kind) == finding_severity::hard);
    }
    // A falling total variance is arbitrage only where the kind links its expiries.
    CHECK(severity_of("calendar", fx_surface_findings) == finding_severity::hard);
    CHECK(severity_of("calendar", ir_surface_findings) == finding_severity::soft);
}

TEST_CASE("a clean calibration is published with nothing to sign off", "[surface_findings]") {
    const auto findings = findings_of(clean());
    CHECK(!findings.held_back());
    CHECK(!findings.to_sign_off());
}

TEST_CASE("a calibration with arbitrage is held back, naming each condition",
          "[surface_findings]") {
    auto c = clean();
    c.violations.push_back({.kind = "butterfly", .expiry = "3M", .description = "g < 0"});
    const auto reason = findings_of(c).held_back();
    REQUIRE(reason);
    CHECK(*reason == "breaks 1 arbitrage condition(s): butterfly at 3M;");
}

TEST_CASE("a fit that did not converge is signed off, not held back", "[surface_findings]") {
    auto c = clean();
    c.converged = false;
    const auto findings = findings_of(c);
    CHECK(!findings.held_back());
    CHECK(findings.to_sign_off() == std::optional<std::string>("the fit did not converge"));
}

TEST_CASE("pillars beyond the tolerance are signed off, counting them", "[surface_findings]") {
    auto c = clean();
    c.pillars.push_back(
        fx_vol_pillar_fit{.point = "1Y 10P", .error = 0.02, .beyond_tolerance = true});
    c.pillars.push_back(
        fx_vol_pillar_fit{.point = "1Y 10C", .error = 0.03, .beyond_tolerance = true});
    c.max_abs_error = 0.03;
    const auto findings = findings_of(c);
    CHECK(!findings.held_back());
    const auto signed_off = findings.to_sign_off();
    REQUIRE(signed_off);
    CHECK(signed_off->starts_with("2 pillar(s) beyond the tolerance"));
}

TEST_CASE("a hard finding holds a surface back whatever it also has to sign off",
          "[surface_findings]") {
    auto c = clean();
    c.converged = false;
    c.violations.push_back({.kind = "calendar", .expiry = "6M", .description = "w falls"});
    CHECK(findings_of(c).held_back() ==
          std::optional<std::string>("breaks 1 arbitrage condition(s): calendar at 6M;"));
}

TEST_CASE("an interest rate surface with a butterfly is held back", "[surface_findings]") {
    calibrate_ir_vol_surface_response c;
    c.success = true;
    c.violations.push_back(
        {.kind = "butterfly", .expiry = "3M", .term = "5Y", .description = "psi too large"});
    CHECK(findings_of(c).held_back() ==
          std::optional<std::string>("breaks 1 arbitrage condition(s): butterfly at 3M 5Y;"));
}

TEST_CASE("an interest rate calendar fall and cells beyond the tolerance are signed off",
          "[surface_findings]") {
    calibrate_ir_vol_surface_response c;
    c.success = true;
    c.violations.push_back(
        {.kind = "calendar", .expiry = "3M", .term = "5Y", .description = "v > w"});
    c.cells_beyond_tolerance = 2;
    c.max_cell_error = 0.0021;
    const auto findings = findings_of(c);
    CHECK(!findings.held_back());
    const auto signed_off = findings.to_sign_off();
    REQUIRE(signed_off);
    CHECK(signed_off->starts_with("calendar at 3M 5Y; 2 cell(s) beyond the tolerance"));
}

TEST_CASE("a clean interest rate surface is published", "[surface_findings]") {
    calibrate_ir_vol_surface_response c;
    c.success = true;
    c.cells.push_back({.expiry = "1Y", .term = "5Y", .quotes = 3});
    const auto findings = findings_of(c);
    CHECK(!findings.held_back());
    CHECK(!findings.to_sign_off());
}
