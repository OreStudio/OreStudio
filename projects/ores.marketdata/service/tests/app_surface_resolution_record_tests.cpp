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
#include "ores.iam.api/generators/account_generator.hpp"
#include "ores.iam.core/repository/account_repository.hpp"
#include "ores.marketdata.api/generators/market_observation_generator.hpp"
#include "ores.marketdata.api/generators/market_series_generator.hpp"
#include "ores.marketdata.core/repository/market_observation_repository.hpp"
#include "ores.marketdata.core/repository/market_series_repository.hpp"
#include "ores.marketdata.core/repository/surface_resolution_repository.hpp"
#include "ores.marketdata.service/app/surface_resolution_record.hpp"
#include "ores.refdata.api/generators/ir_vol_surface_blueprint_generator.hpp"
#include "ores.refdata.api/generators/party_generator.hpp"
#include "ores.refdata.core/repository/fx_vol_surface_blueprint_repository.hpp"
#include "ores.refdata.core/repository/fx_vol_surface_pillar_repository.hpp"
#include "ores.refdata.core/repository/fx_vol_surface_pillar_source_repository.hpp"
#include "ores.refdata.core/repository/ir_vol_surface_blueprint_repository.hpp"
#include "ores.refdata.core/repository/party_repository.hpp"
#include "ores.testing/fx_vol_surface_fixture.hpp"
#include "ores.testing/make_generation_context.hpp"
#include "ores.testing/scoped_database_helper.hpp"
#include <boost/uuid/random_generator.hpp>
#include <boost/uuid/uuid_io.hpp>
#include <catch2/catch_test_macros.hpp>
#include <chrono>
#include <optional>
#include <string>

using ores::marketdata::service::app::record_surface_resolution;
using ores::marketdata::service::app::standing_surface_resolutions;
using ores::marketdata::service::app::surface_resolution_statement;
using ores::marketdata::service::app::withdraw_surface_resolution;

namespace {

constexpr const char* resolution_tags = "[surface_resolution_record]";

/// A quote of the surface's source series, which an exclusion names.
constexpr const char* resolution_quote_address =
    "oresmd://ir/"
    "USD?type=quote&instrument=swaption&quote=rate_nvol&expiry=5Y&term=10Y&dimension=Smile&strike_"
    "level=1";

/// A point of the surface's output series, which an override marks.
constexpr const char* resolution_marked_address =
    "oresmd://ir/"
    "USD?type=quote&instrument=swaption&quote=rate_nvol&quote_tag=SURFACE-USD&expiry=5Y&term=10Y&"
    "dimension=Smile&strike_level=-1";

/// One party of a tenant, the person who resolves its surfaces, and a swaption blueprint it owns.
struct resolution_fixture {
    resolution_fixture()
        : gctx(ores::testing::make_generation_context(h))
        , party_id(boost::uuids::random_generator{}()) {
        ores::refdata::repository::party_repository parties;
        auto p = ores::refdata::generators::generate_synthetic_party(gctx);
        p.id = party_id;
        p.version = 0;
        p.is_registration_default = false;
        for (const auto& e : parties.read_latest(h.context()))
            if (e.tenant_id == h.tenant_id() && !e.parent_party_id) {
                p.parent_party_id = e.id;
                break;
            }
        p.change_reason_code = "system.test";
        p.change_commentary = "surface resolution fixture";
        parties.write(h.context(), p);

        auto trader = ores::iam::generators::generate_synthetic_account(gctx);
        trader.account_type = "service";
        trader.change_reason_code = "system.test";
        trader.change_commentary = "surface resolution fixture";
        ores::iam::repository::account_repository{}.write(h.context(), trader);
        username = trader.username;
        party = h.context().with_party(h.tenant_id(), party_id, {party_id}, trader.username);

        auto series = ores::marketdata::generators::generate_synthetic_market_series(gctx);
        series.party_id = party_id;
        series.oresmd_uri = "oresmd://ir/USD?type=quote&instrument=swaption&quote=rate_nvol";
        ores::marketdata::repository::market_series_repository{}.write(*party, series);
        auto quote = ores::marketdata::generators::generate_synthetic_market_observation(gctx);
        quote.party_id = party_id;
        quote.series_id = series.id;
        quote.observation_datetime = as_of - std::chrono::hours{1};
        quote.oresmd_uri = resolution_quote_address;
        quote.value = "0.0131";
        quote.source = "derived";
        ores::marketdata::repository::market_observation_repository{}.write(*party, quote);

        auto output = ores::marketdata::generators::generate_synthetic_market_series(gctx);
        output.party_id = party_id;
        output.oresmd_uri =
            "oresmd://ir/USD?type=series&instrument=swaption&quote=rate_nvol&quote_tag=SURFACE-USD";
        ores::marketdata::repository::market_series_repository{}.write(*party, output);

        auto b = ores::refdata::generators::generate_synthetic_ir_vol_surface_blueprint(gctx);
        b.party_id = party_id;
        b.source_series_id = series.id;
        b.output_series_id = output.id;
        b.output_expiries = "1Y,5Y";
        b.output_terms = "2Y,10Y";
        b.output_strike_levels = "-1,ATM,+1";
        b.smile_model = "normal_essvi";
        b.currency_code = "USD";
        b.version = 0;
        b.change_reason_code = "system.test";
        b.change_commentary = "surface resolution fixture";
        ores::refdata::repository::ir_vol_surface_blueprint_repository{}.write(*party, b);
        blueprint_id = b.id;
        source_series_id = series.id;
        output_series_id = output.id;
    }

    /// A series the party holds, from another provider, at an address.
    [[nodiscard]] boost::uuids::uuid series_of(const std::string& provider,
                                               const std::string& address) {
        auto s = ores::marketdata::generators::generate_synthetic_market_series(gctx);
        s.party_id = party_id;
        s.provider_code = provider;
        s.oresmd_uri = address;
        ores::marketdata::repository::market_series_repository{}.write(*party, s);
        return s.id;
    }

    /// An FX surface of the party whose pillars read the source series, with fresh ids; its id.
    [[nodiscard]] boost::uuids::uuid fx_surface() {
        auto rows = ores::testing::eur_usd_ssvi_surface(
            party_id, source_series_id, {"1Y"}, {"ATM", "25RR", "25BF"});
        boost::uuids::random_generator ids;
        rows.blueprint.id = ids();
        rows.blueprint.output_series_id = output_series_id;
        rows.blueprint.version = 0;
        rows.blueprint.change_reason_code = "system.test";
        rows.blueprint.change_commentary = "surface resolution fixture";
        ores::refdata::repository::fx_vol_surface_blueprint_repository{}.write(*party,
                                                                               rows.blueprint);
        for (std::size_t i = 0; i < rows.pillars.size(); ++i) {
            auto& p = rows.pillars[i];
            auto& src = rows.sources[i];
            p.id = ids();
            p.blueprint_id = rows.blueprint.id;
            p.change_reason_code = src.change_reason_code = "system.test";
            p.change_commentary = src.change_commentary = "surface resolution fixture";
            src.id = ids();
            src.pillar_id = p.id;
            ores::refdata::repository::fx_vol_surface_pillar_repository{}.write(*party, p);
            ores::refdata::repository::fx_vol_surface_pillar_source_repository{}.write(*party, src);
        }
        return rows.blueprint.id;
    }

    [[nodiscard]] surface_resolution_statement source_switch(const boost::uuids::uuid& to) const {
        auto s = exclusion();
        s.resolution_kind = "switch_source";
        s.target = boost::uuids::to_string(to);
        s.reason_code = "surface.outlier_quote";
        s.commentary = "The usual vendor sent no swaption quotes today; the desk reads ICE.";
        return s;
    }

    [[nodiscard]] surface_resolution_statement exclusion() const {
        return surface_resolution_statement{
            .surface_kind = "ir_vol_surface",
            .blueprint_id = boost::uuids::to_string(blueprint_id),
            .as_of = as_of,
            .resolution_kind = "exclude_quote",
            .target = resolution_quote_address,
            .reason_code = "surface.outlier_quote",
            .commentary = "The vendor's 5Y 10Y +50 quote is 40 bp from the rest of the smile."};
    }

    [[nodiscard]] surface_resolution_statement override_mark() const {
        auto s = exclusion();
        s.resolution_kind = "override_mark";
        s.target = resolution_marked_address;
        s.value = 0.0142;
        s.reason_code = "surface.outlier_quote";
        s.commentary = "No quote supports 5Y 10Y -50; the desk marks it from the broker run.";
        return s;
    }

    ores::testing::scoped_database_helper h;
    ores::utility::generation::generation_context gctx;
    boost::uuids::uuid party_id;
    std::optional<ores::database::context> party;
    std::string username;
    boost::uuids::uuid blueprint_id;
    boost::uuids::uuid source_series_id;
    boost::uuids::uuid output_series_id;
    std::chrono::system_clock::time_point as_of =
        std::chrono::sys_days{std::chrono::year{2031} / 3 / 5} + std::chrono::hours{18};
};

}

TEST_CASE("a recorded resolution stands for its blueprint and as-of, with who and why",
          resolution_tags) {
    resolution_fixture f;
    const auto recorded = record_surface_resolution(*f.party, f.exclusion());
    INFO(recorded.message);
    REQUIRE(recorded.success);

    const auto standing = standing_surface_resolutions(*f.party, f.blueprint_id, f.as_of);
    REQUIRE(standing.size() == 1);
    CHECK(boost::uuids::to_string(standing.front().id) == recorded.id);
    CHECK(standing.front().party_id == f.party_id);
    CHECK(standing.front().target == resolution_quote_address);
    CHECK(standing.front().modified_by == f.username);
    CHECK(standing.front().change_reason_code == "surface.outlier_quote");
    CHECK(standing.front().change_commentary == f.exclusion().commentary);

    // Another as-of of the same blueprint has no resolution.
    CHECK(standing_surface_resolutions(*f.party, f.blueprint_id, f.as_of + std::chrono::hours{24})
              .empty());
}

TEST_CASE("a point that already carries a resolution is refused", resolution_tags) {
    resolution_fixture f;
    REQUIRE(record_surface_resolution(*f.party, f.exclusion()).success);
    const auto again = record_surface_resolution(*f.party, f.exclusion());
    CHECK_FALSE(again.success);
    CHECK(again.message.find("Withdraw it first") != std::string::npos);
}

TEST_CASE("a resolution with no reason, or one that names the wrong point, is refused",
          resolution_tags) {
    resolution_fixture f;

    auto no_commentary = f.exclusion();
    no_commentary.commentary.clear();
    CHECK_FALSE(record_surface_resolution(*f.party, no_commentary).success);

    auto wrong_category = f.exclusion();
    wrong_category.reason_code = "fixing.not_published";
    CHECK_FALSE(record_surface_resolution(*f.party, wrong_category).success);

    auto delete_reason = f.exclusion();
    delete_reason.reason_code = "surface.recorded_in_error";
    CHECK_FALSE(record_surface_resolution(*f.party, delete_reason).success);

    auto fx_exclusion = f.exclusion();
    fx_exclusion.surface_kind = "fx_vol_surface";
    const auto fx_refused = record_surface_resolution(*f.party, fx_exclusion);
    CHECK_FALSE(fx_refused.success);
    CHECK(fx_refused.message.find("series=<series id>&point=1Y/25RR") != std::string::npos);

    auto unquoted = f.exclusion();
    unquoted.target = "oresmd://ir/"
                      "USD?type=quote&instrument=swaption&quote=rate_nvol&expiry=5Y&term=10Y&"
                      "dimension=Smile&strike_level=2";
    const auto unquoted_refused = record_surface_resolution(*f.party, unquoted);
    CHECK_FALSE(unquoted_refused.success);
    CHECK(unquoted_refused.message.find("nothing to exclude") != std::string::npos);

    auto fx_roll = f.exclusion();
    fx_roll.surface_kind = "fx_vol_surface";
    fx_roll.resolution_kind = "roll_forward";
    fx_roll.target.clear();
    CHECK_FALSE(record_surface_resolution(*f.party, fx_roll).success);

    auto roll_with_point = f.exclusion();
    roll_with_point.resolution_kind = "roll_forward";
    CHECK_FALSE(record_surface_resolution(*f.party, roll_with_point).success);

    auto unknown_blueprint = f.exclusion();
    unknown_blueprint.blueprint_id = boost::uuids::to_string(boost::uuids::random_generator{}());
    CHECK_FALSE(record_surface_resolution(*f.party, unknown_blueprint).success);

    CHECK(standing_surface_resolutions(*f.party, f.blueprint_id, f.as_of).empty());
}

TEST_CASE("a withdrawn resolution stops standing, and its history keeps who withdrew it and why",
          resolution_tags) {
    resolution_fixture f;
    const auto recorded = record_surface_resolution(*f.party, f.exclusion());
    REQUIRE(recorded.success);

    CHECK_FALSE(
        withdraw_surface_resolution(*f.party, recorded.id, "surface.outlier_quote", "Not needed")
            .success);
    const auto withdrawn = withdraw_surface_resolution(
        *f.party, recorded.id, "surface.source_corrected", "The vendor resent the quote.");
    INFO(withdrawn.message);
    REQUIRE(withdrawn.success);
    CHECK(standing_surface_resolutions(*f.party, f.blueprint_id, f.as_of).empty());

    const auto history = ores::marketdata::repository::surface_resolution_repository{}.read_all(
        *f.party, recorded.id);
    REQUIRE(history.size() == 2);
    bool found_withdrawal = false;
    for (const auto& v : history)
        if (v.change_reason_code == "surface.source_corrected") {
            found_withdrawal = true;
            CHECK(v.modified_by == f.username);
            CHECK(v.change_commentary == "The vendor resent the quote.");
        }
    CHECK(found_withdrawal);

    // A withdrawn resolution may be recorded again.
    CHECK(record_surface_resolution(*f.party, f.exclusion()).success);
}

TEST_CASE("another party can neither see, record on nor withdraw a party's resolutions",
          resolution_tags) {
    resolution_fixture f;
    const auto recorded = record_surface_resolution(*f.party, f.exclusion());
    REQUIRE(recorded.success);

    const auto stranger_id = boost::uuids::random_generator{}();
    const auto stranger =
        f.h.context().with_party(f.h.tenant_id(), stranger_id, {stranger_id}, f.username);

    CHECK(standing_surface_resolutions(stranger, f.blueprint_id, f.as_of).empty());
    auto roll = f.exclusion();
    roll.resolution_kind = "roll_forward";
    roll.target.clear();
    CHECK_FALSE(record_surface_resolution(stranger, roll).success);
    CHECK_FALSE(withdraw_surface_resolution(
                    stranger, recorded.id, "surface.source_corrected", "Not this party's surface.")
                    .success);

    CHECK(standing_surface_resolutions(*f.party, f.blueprint_id, f.as_of).size() == 1);
}

TEST_CASE("an override stands with its mark at a point of the surface", resolution_tags) {
    resolution_fixture f;
    const auto recorded = record_surface_resolution(*f.party, f.override_mark());
    INFO(recorded.message);
    REQUIRE(recorded.success);

    const auto standing = standing_surface_resolutions(*f.party, f.blueprint_id, f.as_of);
    REQUIRE(standing.size() == 1);
    CHECK(standing.front().resolution_kind == "override_mark");
    CHECK(standing.front().target == resolution_marked_address);
    CHECK(standing.front().value == 0.0142);
    CHECK(standing.front().modified_by == f.username);
}

TEST_CASE("an override off the surface, or with no mark, is refused", resolution_tags) {
    resolution_fixture f;

    auto no_mark = f.override_mark();
    no_mark.value = 0.0;
    CHECK_FALSE(record_surface_resolution(*f.party, no_mark).success);

    auto negative = f.override_mark();
    negative.value = -0.01;
    CHECK_FALSE(record_surface_resolution(*f.party, negative).success);

    auto percent = f.override_mark();
    percent.value = 1.42;
    const auto slip = record_surface_resolution(*f.party, percent);
    CHECK_FALSE(slip.success);
    CHECK(slip.message.find("State it in decimal") != std::string::npos);

    auto source_quote = f.override_mark();
    source_quote.target = resolution_quote_address;
    const auto refused = record_surface_resolution(*f.party, source_quote);
    CHECK_FALSE(refused.success);
    CHECK(refused.message.find("output series") != std::string::npos);

    auto off_grid = f.override_mark();
    off_grid.target = "oresmd://ir/"
                      "USD?type=quote&instrument=swaption&quote=rate_nvol&quote_tag=SURFACE-USD&"
                      "expiry=7Y&term=10Y&dimension=Smile&strike_level=-1";
    CHECK_FALSE(record_surface_resolution(*f.party, off_grid).success);

    auto fx = f.override_mark();
    fx.surface_kind = "fx_vol_surface";
    CHECK_FALSE(record_surface_resolution(*f.party, fx).success);

    auto valued_exclusion = f.exclusion();
    valued_exclusion.value = 0.01;
    CHECK_FALSE(record_surface_resolution(*f.party, valued_exclusion).success);
}

TEST_CASE("a pin stands with its value for a cell of the surface", resolution_tags) {
    resolution_fixture f;
    auto pin = f.exclusion();
    pin.resolution_kind = "pin_parameter";
    pin.target = "parameter=rho&expiry=5Y&term=10Y";
    pin.value = 0.0;
    pin.commentary = "Two quotes cannot fix the skew; the desk holds it flat.";
    const auto recorded = record_surface_resolution(*f.party, pin);
    INFO(recorded.message);
    REQUIRE(recorded.success);

    const auto standing = standing_surface_resolutions(*f.party, f.blueprint_id, f.as_of);
    REQUIRE(standing.size() == 1);
    CHECK(standing.front().resolution_kind == "pin_parameter");
    CHECK(standing.front().target == "expiry=5Y&term=10Y&parameter=rho");
    CHECK(standing.front().value == 0.0);

    auto off_grid = pin;
    off_grid.target = "expiry=7Y&term=10Y&parameter=rho";
    CHECK_FALSE(record_surface_resolution(*f.party, off_grid).success);

    auto out_of_bound = pin;
    out_of_bound.target = "expiry=1Y&term=2Y&parameter=rho";
    out_of_bound.value = 1.5;
    CHECK_FALSE(record_surface_resolution(*f.party, out_of_bound).success);

    auto level = pin;
    level.target = "expiry=1Y&term=2Y&parameter=theta";
    CHECK_FALSE(record_surface_resolution(*f.party, level).success);
}

TEST_CASE("a source switch stands for a series that quotes what the source quotes",
          resolution_tags) {
    resolution_fixture f;
    const auto ice =
        f.series_of("ice", "oresmd://ir/USD?type=quote&instrument=swaption&quote=rate_nvol");
    const auto recorded = record_surface_resolution(*f.party, f.source_switch(ice));
    INFO(recorded.message);
    REQUIRE(recorded.success);

    const auto standing = standing_surface_resolutions(*f.party, f.blueprint_id, f.as_of);
    REQUIRE(standing.size() == 1);
    CHECK(standing.front().resolution_kind == "switch_source");
    CHECK(standing.front().target == boost::uuids::to_string(ice));

    const auto tradeweb =
        f.series_of("tradeweb", "oresmd://ir/USD?type=quote&instrument=swaption&quote=rate_nvol");
    const auto second = record_surface_resolution(*f.party, f.source_switch(tradeweb));
    CHECK_FALSE(second.success);
    CHECK(second.message.find("the source of this calibration") != std::string::npos);
}

TEST_CASE("a source switch to the source, the output or another quote is refused",
          resolution_tags) {
    resolution_fixture f;
    const auto to_source = record_surface_resolution(*f.party, f.source_switch(f.source_series_id));
    CHECK_FALSE(to_source.success);
    CHECK(to_source.message.find("already the source") != std::string::npos);

    const auto to_output = record_surface_resolution(*f.party, f.source_switch(f.output_series_id));
    CHECK_FALSE(to_output.success);
    CHECK(to_output.message.find("the surface") != std::string::npos);

    const auto lognormal =
        f.series_of("ice", "oresmd://ir/USD?type=quote&instrument=swaption&quote=rate_lnvol");
    const auto other_quote = record_surface_resolution(*f.party, f.source_switch(lognormal));
    CHECK_FALSE(other_quote.success);
    CHECK(other_quote.message.find("rate_lnvol") != std::string::npos);

    auto not_an_id = f.source_switch(lognormal);
    not_an_id.target = "ice";
    CHECK_FALSE(record_surface_resolution(*f.party, not_an_id).success);

    CHECK(standing_surface_resolutions(*f.party, f.blueprint_id, f.as_of).empty());
}

TEST_CASE("an FX exclusion names a source of a pillar, and an FX roll forward stands",
          resolution_tags) {
    resolution_fixture f;
    const auto fx = f.fx_surface();
    auto exclusion = f.exclusion();
    exclusion.surface_kind = "fx_vol_surface";
    exclusion.blueprint_id = boost::uuids::to_string(fx);
    exclusion.target = "point=1Y/25RR&series=" + boost::uuids::to_string(f.source_series_id);
    const auto recorded = record_surface_resolution(*f.party, exclusion);
    INFO(recorded.message);
    REQUIRE(recorded.success);
    const auto standing = standing_surface_resolutions(*f.party, fx, f.as_of);
    REQUIRE(standing.size() == 1);
    CHECK(standing.front().target ==
          "series=" + boost::uuids::to_string(f.source_series_id) + "&point=1Y/25RR");

    auto not_a_source = exclusion;
    not_a_source.target = "series=" + boost::uuids::to_string(f.output_series_id) + "&point=1Y/ATM";
    const auto refused = record_surface_resolution(*f.party, not_a_source);
    CHECK_FALSE(refused.success);
    CHECK(refused.message.find("is not a source") != std::string::npos);

    auto off_surface = exclusion;
    off_surface.target = "series=" + boost::uuids::to_string(f.source_series_id) + "&point=5Y/25RR";
    CHECK_FALSE(record_surface_resolution(*f.party, off_surface).success);

    auto roll = exclusion;
    roll.resolution_kind = "roll_forward";
    roll.target = "";
    roll.commentary = "Every contributor's 1Y quotes are stale; the desk rolls yesterday forward.";
    const auto rolled = record_surface_resolution(*f.party, roll);
    INFO(rolled.message);
    CHECK(rolled.success);
}
