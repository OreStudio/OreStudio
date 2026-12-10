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
#include "curve_publish_fixture.hpp"
#include "ores.database/pq/statement.hpp"
#include "ores.marketdata.core/repository/curve_publish_repository.hpp"
#include "ores.marketdata.core/repository/market_observation_repository.hpp"
#include "ores.marketdata.core/service/ore_export_service.hpp"
#include "ores.marketdata.core/service/published_curve_set.hpp"
#include "ores.marketdata.core/service/series_evolution_reader.hpp"
#include "ores.marketdata.service/app/build_health.hpp"
#include "ores.marketdata.service/app/curve_batch_service.hpp"
#include "ores.marketdata.service/app/curve_candidate_service.hpp"
#include "ores.marketdata.service/app/curve_republish_service.hpp"
#include "ores.marketdata.service/app/publication_kind.hpp"
#include "ores.marketdata.service/app/publication_lifecycle.hpp"
#include "ores.refdata.core/repository/ir_curve_bootstrap_config_repository.hpp"
#include "ores.utility/codec/json_codec.hpp"
#include <boost/uuid/uuid_io.hpp>
#include <algorithm>
#include <catch2/catch_approx.hpp>
#include <catch2/catch_test_macros.hpp>
#include <catch2/matchers/catch_matchers_string.hpp>
#include <chrono>
#include <sstream>
#include <stdexcept>
#include <string>
#include <vector>

constexpr const char* curve_batch_tags = "[curve_batch_service]";

namespace {

using ores::marketdata::service::app::curve_batch_service;
using ores::marketdata::service::app::prepared_state;
using ores::marketdata::service::tests::as_of;
using ores::marketdata::service::tests::curve_fixture;

/// The catalogue the batch is given: the configs as the store holds them.
std::vector<ores::refdata::domain::ir_curve_bootstrap_config>
configs_of(const ores::database::context& ctx, const std::vector<boost::uuids::uuid>& ids) {
    ores::refdata::repository::ir_curve_bootstrap_config_repository repo;
    std::vector<ores::refdata::domain::ir_curve_bootstrap_config> out;
    out.reserve(ids.size());
    for (const auto& id : ids) {
        const auto configs = repo.read_latest(ctx, boost::uuids::to_string(id));
        if (configs.empty())
            throw std::runtime_error("no config " + boost::uuids::to_string(id));
        out.push_back(configs.front());
    }
    return out;
}

const ores::marketdata::service::app::prepared_curve&
outcome_of(const ores::marketdata::service::app::curve_batch_result& built,
           const boost::uuids::uuid& config_id) {
    const auto found = std::ranges::find_if(
        built.outcomes, [&](const auto& outcome) { return outcome.config.id == config_id; });
    if (found == built.outcomes.end())
        throw std::runtime_error("the batch states no outcome for " +
                                 boost::uuids::to_string(config_id));
    return *found;
}

}

TEST_CASE("a_batch_solves_a_funding_curve_and_the_projection_that_reads_it_in_one_pass",
          curve_batch_tags) {
    curve_fixture f;
    const auto projection_id = f.seed_projection_curve();

    // Nothing has been published, so a projection built on its own has no set to
    // discount off and would defer. The batch solves the funding curve first and the
    // projection reads it out of the pass, which is the whole point of stating one
    // instant for the firing.
    const auto built = curve_batch_service::build(
        *f.party, configs_of(*f.party, {f.config_id, projection_id}), as_of);

    REQUIRE_FALSE(built.refusal.has_value());
    REQUIRE(built.outcomes.size() == 2);
    // The funding curve is solved before the projection that names it.
    CHECK(built.outcomes[0].config.id == f.config_id);
    CHECK(built.outcomes[0].state == prepared_state::solved);
    CHECK(built.outcomes[1].config.id == projection_id);
    CHECK(built.outcomes[1].state == prepared_state::solved);
    CHECK(built.outcomes[1].points.size() == 2);

    // The projection states the quotes it read and the set it discounted off.
    const auto& sources = built.outcomes[1].source_series_ids;
    CHECK(std::ranges::find(sources, boost::uuids::to_string(f.output_series_id)) != sources.end());

    // A build states what it would publish; it does not publish.
    CHECK(f.output_point_count() == 0);
}

TEST_CASE("a_batch_places_a_usd_collateral_curve_against_the_usd_curve_by_forward_points",
          curve_batch_tags) {
    curve_fixture f;
    const auto eur_id = f.seed_usd_collateral_curve(1.10);

    const auto built =
        curve_batch_service::build(*f.party, configs_of(*f.party, {eur_id, f.config_id}), as_of);

    REQUIRE_FALSE(built.refusal.has_value());
    const auto& usd = outcome_of(built, f.config_id);
    const auto& eur = outcome_of(built, eur_id);
    REQUIRE(usd.state == prepared_state::solved);
    REQUIRE(eur.state == prepared_state::solved);
    REQUIRE(eur.points.size() == 2);
    REQUIRE(usd.points.size() == 2);

    // The market quotes EUR/USD, with EUR the base, so by covered interest parity a
    // EUR factor is the USD one times the forward over the spot at each date.
    const double spot = 1.10;
    for (std::size_t i = 0; i < 2; ++i) {
        const double points =
            i == 0 ? curve_fixture::forward_points_12m : curve_fixture::forward_points_2y;
        const double forward = spot + points / 10000.0;
        CHECK(eur.points[i].date == usd.points[i].date);
        CHECK(eur.points[i].discount_factor ==
              Catch::Approx(usd.points[i].discount_factor * forward / spot).epsilon(1e-12));
    }

    // The curve states the USD curve it was placed against among what it read.
    CHECK(std::ranges::find(eur.source_series_ids, boost::uuids::to_string(f.output_series_id)) !=
          eur.source_series_ids.end());
}

TEST_CASE("a_batch_defers_a_usd_collateral_curve_whose_pair_has_no_spot", curve_batch_tags) {
    curve_fixture f;
    const auto eur_id = f.seed_usd_collateral_curve(std::nullopt);

    const auto built =
        curve_batch_service::build(*f.party, configs_of(*f.party, {f.config_id, eur_id}), as_of);

    REQUIRE_FALSE(built.refusal.has_value());
    const auto& eur = outcome_of(built, eur_id);
    CHECK(eur.state == prepared_state::deferred);
    CHECK_THAT(eur.reason, Catch::Matchers::ContainsSubstring("has no spot of EUR against USD"));
}

TEST_CASE("a_batch_anchors_the_funding_curve_it_solved_at_its_reference_date", curve_batch_tags) {
    curve_fixture f;
    // The projection's first deposit is 6M and the funding curve's first point is
    // 12M, so that pillar lies between the reference date and the first point. A
    // solved curve states no reference date either, so the batch puts it back.
    const auto projection_id = f.seed_projection_curve_with_a_short_pillar();

    const auto built = curve_batch_service::build(
        *f.party, configs_of(*f.party, {f.config_id, projection_id}), as_of);

    REQUIRE_FALSE(built.refusal.has_value());
    CHECK(outcome_of(built, f.config_id).state == prepared_state::solved);
    const auto& projection = outcome_of(built, projection_id);
    CHECK(projection.state == prepared_state::solved);
    CHECK(projection.points.size() == 2);
}

TEST_CASE("a_batch_issues_as_many_statements_for_three_curves_as_for_one", curve_batch_tags) {
    curve_fixture f;
    const auto projection_id = f.seed_projection_curve();
    const auto short_projection_id = f.seed_projection_curve_with_a_short_pillar();
    const auto one = configs_of(*f.party, {f.config_id});
    const auto three = configs_of(*f.party, {f.config_id, projection_id, short_projection_id});

    const auto statements_of = [&](const auto& configs) {
        ores::database::pq::statement_tally tally;
        const auto built = curve_batch_service::build(*f.party, configs, as_of);
        REQUIRE_FALSE(built.refusal.has_value());
        for (const auto& outcome : built.outcomes)
            REQUIRE(outcome.state == prepared_state::solved);
        return tally.executions();
    };

    // The invariant is that the count does not grow with the curves, not the count
    // itself: a read added once for the whole batch moves both sides together.
    const auto for_one = statements_of(one);
    const auto for_three = statements_of(three);
    INFO("one curve: " << for_one << " statements, three curves: " << for_three);
    CHECK(for_one > 0);
    CHECK(for_three == for_one);
}

TEST_CASE("a_batch_defers_a_curve_whose_pillars_have_no_quote_at_the_instant", curve_batch_tags) {
    curve_fixture f;
    // The fixture's quotes are stamped at its own instant, so an earlier instant has
    // none of them: the curve waits rather than failing on a grid it did not read.
    const auto built = curve_batch_service::build(
        *f.party, configs_of(*f.party, {f.config_id}), as_of - std::chrono::hours{1});

    REQUIRE_FALSE(built.refusal.has_value());
    REQUIRE(built.outcomes.size() == 1);
    CHECK(outcome_of(built, f.config_id).state == prepared_state::deferred);
    CHECK(outcome_of(built, f.config_id).reason.contains("has no quote for pillar"));
    CHECK(f.output_point_count() == 0);
}

TEST_CASE("a_batch_defers_a_projection_whose_funding_member_did_not_build", curve_batch_tags) {
    curve_fixture f;
    // A configuration with no pillars cannot build, and the projection names it. The
    // projection is deferred with the member that kept it out, so a read of the log
    // says which curve to look at.
    const auto broken_id = f.seed_second_curve();
    const auto projection_id = f.seed_projection_curve(broken_id);

    const auto built = curve_batch_service::build(
        *f.party, configs_of(*f.party, {f.config_id, broken_id, projection_id}), as_of);

    REQUIRE_FALSE(built.refusal.has_value());
    REQUIRE(built.outcomes.size() == 3);

    CHECK(outcome_of(built, broken_id).state == prepared_state::failed);
    const auto& projection = outcome_of(built, projection_id);
    CHECK(projection.state == prepared_state::deferred);
    CHECK(projection.reason.contains("which this firing did not build"));
    // One broken curve does not cost the firing the ones that can build.
    CHECK(outcome_of(built, f.config_id).state == prepared_state::solved);
}

TEST_CASE("a_batch_fails_a_projection_its_funding_curve_cannot_span", curve_batch_tags) {
    curve_fixture f;
    // The projection's ladder reaches 5Y and the funding curve's last point is 2Y.
    // Its own pillars are quoted, so nothing waits for the market: the pair itself
    // does not hold, and a deferral would retry the same refusal for ever.
    const auto projection_id = f.seed_projection_curve_past_its_funding_curve();

    const auto built = curve_batch_service::build(
        *f.party, configs_of(*f.party, {f.config_id, projection_id}), as_of);

    REQUIRE_FALSE(built.refusal.has_value());
    const auto& projection = outcome_of(built, projection_id);
    CHECK(projection.state == prepared_state::failed);
    CHECK(projection.reason.contains("does not cover it"));
}

namespace {

namespace app = ores::marketdata::service::app;

/// A context that acts for the fixture's party as @p user.
ores::database::context acting_for(curve_fixture& f, const std::string& user) {
    return f.h.context().with_party(f.h.tenant_id(), f.party_id, {f.party_id}, user);
}

/// The fixture's curve, solved by a batch at the as-of.
app::prepared_curve solved_curve(curve_fixture& f) {
    const auto built =
        curve_batch_service::build(*f.party, configs_of(*f.party, {f.config_id}), as_of);
    REQUIRE(built.outcomes.size() == 1);
    REQUIRE(built.outcomes[0].state == prepared_state::solved);
    return built.outcomes[0];
}

/// A raise and, under a rule that needs no person, its apply.
app::publication_answer publish_the_fixture(const ores::database::context& ctx, curve_fixture& f) {
    return app::answer_publication(ctx,
                                   app::derived_kind::curve,
                                   boost::uuids::to_string(f.config_id),
                                   as_of,
                                   {},
                                   "A curve a person publishes",
                                   {},
                                   {},
                                   "manual");
}

/// The pillars the publish of the fixture's curve stored, as the read grades them.
std::vector<app::curve_pillar> stored_pillars(const ores::database::context& ctx,
                                              const boost::uuids::uuid& config_id) {
    ores::marketdata::messaging::curve_publishes_filter by_config;
    by_config.bootstrap_config_id = config_id;
    const auto records = ores::marketdata::repository::curve_publish_repository{}.read_latest(
        ctx, 0, 10, {}, by_config);
    REQUIRE(records.size() == 1);
    return ores::utility::codec::json::read<std::vector<app::curve_pillar>>(
        records.front().health_pillars);
}

}

TEST_CASE("an_apply_publishes_the_points_its_candidate_stored", curve_batch_tags) {
    curve_fixture f;
    ores::marketdata::service::tests::zero_approval_kind zeroed(f.h);
    const auto maker = ores::marketdata::service::tests::seed_person(f.h);
    const auto ctx = acting_for(f, maker.account.username);

    // A factor no market behind the fixture can produce. The published set holds it
    // only if the apply publishes the candidate and does not build the curve again.
    auto planted = solved_curve(f);
    planted.points.front().discount_factor = 0.5;
    REQUIRE(app::curve_candidate_service::store(ctx, planted).has_value());

    REQUIRE(publish_the_fixture(ctx, f).outcome == app::publication_outcome::published);

    const auto written =
        ores::marketdata::repository::market_observation_repository{}.read_latest_for_series(
            ctx, f.output_series_id);
    CHECK(written.size() == planted.points.size());
    CHECK(std::ranges::any_of(written, [](const auto& o) { return o.value == "0.5"; }));
}

TEST_CASE("a_publish_of_one_curve_stores_the_pillars_of_its_candidate", curve_batch_tags) {
    curve_fixture f;
    ores::marketdata::service::tests::zero_approval_kind zeroed(f.h);
    const auto maker = ores::marketdata::service::tests::seed_person(f.h);
    const auto ctx = acting_for(f, maker.account.username);

    const auto computed = app::curve_candidate_service::compute(ctx, f.config_id, as_of);
    REQUIRE(computed.state == prepared_state::solved);
    REQUIRE(publish_the_fixture(ctx, f).outcome == app::publication_outcome::published);

    const auto pillars = stored_pillars(ctx, f.config_id);
    const auto written =
        ores::marketdata::repository::market_observation_repository{}.read_latest_for_series(
            ctx, f.output_series_id);
    REQUIRE_FALSE(pillars.empty());
    CHECK(pillars.size() == written.size());
    for (const auto& pillar : pillars) {
        CHECK(pillar.discount_factor > 0.0);
        CHECK(pillar.input_age_hours.has_value());
    }
}

TEST_CASE("an_apply_stores_the_pillars_its_candidate_stated", curve_batch_tags) {
    curve_fixture f;
    ores::marketdata::service::tests::zero_approval_kind zeroed(f.h);
    const auto maker = ores::marketdata::service::tests::seed_person(f.h);
    const auto ctx = acting_for(f, maker.account.username);

    // A tenor no pillar of the fixture has. The record holds it only if the publish
    // stores the candidate's pillars and does not build the curve again.
    auto planted = solved_curve(f);
    REQUIRE_FALSE(planted.health_pillars.empty());
    planted.health_pillars.front().tenor = "planted";
    REQUIRE(app::curve_candidate_service::store(ctx, planted).has_value());

    REQUIRE(publish_the_fixture(ctx, f).outcome == app::publication_outcome::published);

    const auto pillars = stored_pillars(ctx, f.config_id);
    REQUIRE(pillars.size() == planted.health_pillars.size());
    CHECK(pillars.front().tenor == "planted");
}

TEST_CASE("a_raise_refuses_a_curve_with_no_candidate", curve_batch_tags) {
    curve_fixture f;
    ores::marketdata::service::tests::zero_approval_kind zeroed(f.h);
    const auto maker = ores::marketdata::service::tests::seed_person(f.h);

    CHECK_THROWS_WITH(publish_the_fixture(acting_for(f, maker.account.username), f),
                      Catch::Matchers::ContainsSubstring("Compute it first"));
}

TEST_CASE("a_raise_refuses_a_candidate_that_did_not_converge", curve_batch_tags) {
    curve_fixture f;
    ores::marketdata::service::tests::zero_approval_kind zeroed(f.h);
    const auto maker = ores::marketdata::service::tests::seed_person(f.h);
    const auto ctx = acting_for(f, maker.account.username);

    auto broken = solved_curve(f);
    broken.state = prepared_state::failed;
    broken.reason = "the pillars cross";
    const auto stored = app::curve_candidate_service::store(ctx, broken);
    REQUIRE(stored.has_value());
    CHECK(stored->failure_reason == "the pillars cross");

    CHECK_THROWS_WITH(publish_the_fixture(ctx, f),
                      Catch::Matchers::ContainsSubstring("the pillars cross"));
}

TEST_CASE("an_apply_refuses_a_candidate_computed_again_after_the_raise", curve_batch_tags) {
    curve_fixture f;
    ores::marketdata::service::tests::zero_approval_kind zeroed(f.h);
    const auto maker = ores::marketdata::service::tests::seed_person(f.h);
    const auto ctx = acting_for(f, maker.account.username);

    auto curve = solved_curve(f);
    REQUIRE(app::curve_candidate_service::store(ctx, curve).has_value());
    const auto raised = app::raise_publication(
        ctx,
        app::derived_kind::curve,
        {{.subject_key = boost::uuids::to_string(f.config_id), .as_of = as_of}},
        "A curve a person publishes",
        {},
        app::set_raise::whole_set);
    REQUIRE(raised.state_code == "approved");

    // The candidate moves on after the decision, so the decision covers numbers
    // the curve no longer holds.
    curve.points.front().discount_factor = 0.5;
    curve.health_pillars.front().discount_factor = 0.5;
    REQUIRE(app::curve_candidate_service::store(ctx, curve).has_value());

    const auto applied = app::apply_publication(
        ctx, app::derived_kind::curve, raised.request_id, raised.raised.front());
    CHECK(applied.status == app::publication_status::refused);
    CHECK(applied.message.find("computed again after the raise") != std::string::npos);
}

TEST_CASE("a_compute_that_finds_the_same_curve_writes_no_new_version", curve_batch_tags) {
    curve_fixture f;
    const auto maker = ores::marketdata::service::tests::seed_person(f.h);
    const auto ctx = acting_for(f, maker.account.username);

    const auto curve = solved_curve(f);
    const auto first = app::curve_candidate_service::store(ctx, curve);
    const auto second = app::curve_candidate_service::store(ctx, curve);
    REQUIRE(first.has_value());
    REQUIRE(second.has_value());
    CHECK(second->version == first->version);
}

TEST_CASE("a_deferred_curve_stores_no_candidate", curve_batch_tags) {
    curve_fixture f;
    const auto maker = ores::marketdata::service::tests::seed_person(f.h);
    const auto ctx = acting_for(f, maker.account.username);

    auto waiting = solved_curve(f);
    waiting.state = prepared_state::deferred;
    waiting.reason = "a pillar has no quote yet";
    CHECK_FALSE(app::curve_candidate_service::store(ctx, waiting).has_value());
    CHECK_FALSE(app::curve_candidate_service::read(ctx, f.config_id, as_of).has_value());
}

TEST_CASE("a_compute_that_moves_a_published_curve_is_refused", curve_batch_tags) {
    curve_fixture f;
    ores::marketdata::service::tests::zero_approval_kind zeroed(f.h);
    const auto maker = ores::marketdata::service::tests::seed_person(f.h);
    const auto ctx = acting_for(f, maker.account.username);

    auto curve = solved_curve(f);
    REQUIRE(app::curve_candidate_service::store(ctx, curve).has_value());
    REQUIRE(publish_the_fixture(ctx, f).outcome == app::publication_outcome::published);

    // The same numbers are no new version, so the published set is untouched.
    CHECK_NOTHROW(app::curve_candidate_service::store(ctx, curve));

    // Other numbers at the published as-of would move the points readers read.
    curve.health_pillars.front().discount_factor = 0.5;
    CHECK_THROWS_WITH(app::curve_candidate_service::store(ctx, curve),
                      Catch::Matchers::ContainsSubstring("already published"));
}

namespace {

/// Whether the export wrote a discount factor of @p value.
bool exports_a_factor_of(const std::string& market_data, std::string_view value) {
    std::istringstream lines(market_data);
    std::string line;
    while (std::getline(lines, line))
        if (line.contains("DISCOUNT/") && line.ends_with(value))
            return true;
    return false;
}

/// The fixture's curve, solved at the as-of and planted with a factor no market gives,
/// then stored as a candidate @p later than the as-of.
app::prepared_curve planted_candidate(curve_fixture& f,
                                      const ores::database::context& ctx,
                                      std::chrono::system_clock::duration later) {
    auto curve = solved_curve(f);
    curve.as_of = as_of + later;
    curve.points.front().discount_factor = 0.5;
    curve.health_pillars.front().discount_factor = 0.5;
    REQUIRE(app::curve_candidate_service::store(ctx, curve).has_value());
    return curve;
}

}

TEST_CASE("a_read_of_a_curve_serves_its_published_set_and_not_a_later_candidate",
          curve_batch_tags) {
    curve_fixture f;
    ores::marketdata::service::tests::zero_approval_kind zeroed(f.h);
    const auto maker = ores::marketdata::service::tests::seed_person(f.h);
    const auto ctx = acting_for(f, maker.account.username);

    REQUIRE(app::curve_candidate_service::compute(ctx, f.config_id, as_of).state ==
            prepared_state::solved);
    REQUIRE(publish_the_fixture(ctx, f).outcome == app::publication_outcome::published);
    planted_candidate(f, ctx, std::chrono::hours{1});
    const auto read_at = as_of + std::chrono::hours{2};

    const auto resolved =
        ores::marketdata::service::published_curve_set::read(ctx, f.output_series_id, read_at);
    REQUIRE(resolved.has_value());
    CHECK(resolved->set.as_of == as_of);
    REQUIRE_FALSE(resolved->points.empty());
    CHECK(std::ranges::none_of(resolved->points, [](const auto& o) { return o.value == "0.5"; }));

    const auto snapshot = f.snapshot(read_at);
    REQUIRE(snapshot.success);
    CHECK(snapshot.published_as_of == as_of);
    CHECK(std::ranges::none_of(snapshot.values, [](const auto& v) { return v == "0.5"; }));
    CHECK(std::ranges::any_of(snapshot.values, [](const auto& v) { return !v.empty(); }));

    const auto exported =
        ores::marketdata::service::ore_export_service(ctx).write_all(std::nullopt);
    CHECK(exported.market_data.contains("DISCOUNT/"));
    CHECK_FALSE(exports_a_factor_of(exported.market_data, "0.5"));
    // The curve's points are lines of the file, so the file states the curve's measure.
    CHECK(exported.market_data.contains(
        "\toresmd://ir/"
        "USD?type=series&instrument=discount&quote=rate&curve_id=USD-SOFR-FIXTURE\n"));
}

TEST_CASE("a_read_of_a_curve_that_holds_only_a_candidate_serves_nothing", curve_batch_tags) {
    curve_fixture f;
    const auto maker = ores::marketdata::service::tests::seed_person(f.h);
    const auto ctx = acting_for(f, maker.account.username);
    planted_candidate(f, ctx, {});

    CHECK_FALSE(ores::marketdata::service::published_curve_set::read(ctx, f.output_series_id, as_of)
                    .has_value());

    const auto snapshot = f.snapshot();
    CHECK_FALSE(snapshot.success);
    CHECK(snapshot.message.find("no published set") != std::string::npos);

    const auto exported =
        ores::marketdata::service::ore_export_service(ctx).write_all(std::nullopt);
    CHECK_FALSE(exports_a_factor_of(exported.market_data, "0.5"));
}

TEST_CASE("a_curves_evolution_shows_its_published_sets_and_no_candidate", curve_batch_tags) {
    curve_fixture f;
    ores::marketdata::service::tests::zero_approval_kind zeroed(f.h);
    const auto maker = ores::marketdata::service::tests::seed_person(f.h);
    const auto ctx = acting_for(f, maker.account.username);

    REQUIRE(app::curve_candidate_service::compute(ctx, f.config_id, as_of).state ==
            prepared_state::solved);
    REQUIRE(publish_the_fixture(ctx, f).outcome == app::publication_outcome::published);
    planted_candidate(f, ctx, std::chrono::hours{1});

    ores::marketdata::messaging::get_series_evolution_request range;
    range.series_identity = f.identity();
    range.from_instant = as_of - std::chrono::hours{1};
    range.to_instant = as_of + std::chrono::hours{2};
    const auto evolution = ores::marketdata::service::series_evolution_reader::read(ctx, range);
    REQUIRE(evolution.success);
    REQUIRE(evolution.instants.size() == 1);
    CHECK(evolution.instants.front().as_of == as_of);

    // An instant the caller names is shown even outside the range, when a set was published there.
    range.from_instant = as_of + std::chrono::hours{1};
    range.instants = {as_of};
    const auto outside = ores::marketdata::service::series_evolution_reader::read(ctx, range);
    REQUIRE(outside.success);
    REQUIRE(outside.instants.size() == 1);
    CHECK(outside.instants.front().as_of == as_of);

    // An instant the caller names that is only a candidate's shows nothing.
    range.instants = {as_of + std::chrono::hours{1}};
    const auto named = ores::marketdata::service::series_evolution_reader::read(ctx, range);
    REQUIRE(named.success);
    CHECK(named.instants.empty());
}

TEST_CASE(
    "one_curve_built_on_its_own_places_a_usd_collateral_curve_against_the_published_usd_curve",
    curve_batch_tags) {
    curve_fixture f;
    ores::marketdata::service::tests::zero_approval_kind zeroed(f.h);
    const auto maker = ores::marketdata::service::tests::seed_person(f.h);
    const auto ctx = acting_for(f, maker.account.username);
    const auto eur_id = f.seed_usd_collateral_curve(1.10);

    REQUIRE(app::curve_candidate_service::compute(ctx, f.config_id, as_of).state ==
            prepared_state::solved);
    REQUIRE(publish_the_fixture(ctx, f).outcome == app::publication_outcome::published);

    // Built on its own, the curve reads the USD curve it is placed against as it was
    // published, and comes to the factors the batch solves both curves to.
    const auto alone = app::curve_republish_service::prepare(ctx, eur_id, as_of);
    INFO(alone.reason);
    REQUIRE(alone.state == prepared_state::solved);
    const auto together =
        curve_batch_service::build(*f.party, configs_of(*f.party, {eur_id, f.config_id}), as_of);
    const auto& eur = outcome_of(together, eur_id);
    REQUIRE(eur.state == prepared_state::solved);
    REQUIRE(alone.points.size() == eur.points.size());
    for (std::size_t i = 0; i < eur.points.size(); ++i)
        CHECK(alone.points[i].discount_factor ==
              Catch::Approx(eur.points[i].discount_factor).epsilon(1e-12));
}

TEST_CASE("one_curve_built_on_its_own_waits_for_the_usd_curve_it_is_placed_against",
          curve_batch_tags) {
    curve_fixture f;
    const auto eur_id = f.seed_usd_collateral_curve(1.10);

    // Nothing is published, so the USD curve the EUR curve reads is not there yet:
    // the build waits for it rather than failing.
    const auto alone = app::curve_republish_service::prepare(*f.party, eur_id, as_of);
    CHECK(alone.state == prepared_state::deferred);
    CHECK_THAT(alone.reason, Catch::Matchers::ContainsSubstring("has published nothing yet"));
}
