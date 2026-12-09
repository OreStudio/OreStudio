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
#include "ores.marketdata.service/app/build_health.hpp"
#include "ores.marketdata.service/app/curve_batch_service.hpp"
#include "ores.marketdata.service/app/publication_kind.hpp"
#include "ores.marketdata.service/app/publication_lifecycle.hpp"
#include "ores.refdata.core/repository/ir_curve_bootstrap_config_repository.hpp"
#include "ores.utility/codec/json_codec.hpp"
#include <boost/uuid/uuid_io.hpp>
#include <algorithm>
#include <catch2/catch_test_macros.hpp>
#include <chrono>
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

TEST_CASE("an_apply_writes_the_curve_a_firing_built_instead_of_building_it_again",
          curve_batch_tags) {
    curve_fixture f;
    ores::marketdata::service::tests::zero_approval_kind zeroed(f.h);
    const auto maker = ores::marketdata::service::tests::seed_person(f.h);
    const auto configs = configs_of(*f.party, {f.config_id});
    const auto built = curve_batch_service::build(*f.party, configs, as_of);
    REQUIRE_FALSE(built.refusal.has_value());
    REQUIRE(built.outcomes.size() == 1);
    REQUIRE(built.outcomes[0].state == prepared_state::solved);

    // A factor no market behind the fixture can produce. The apply writes it only
    // if it writes what the firing stated; a rebuild would write its own solved
    // factor and this one would reach no row.
    constexpr double planted = 0.5;
    ores::marketdata::service::app::prepared_curve prepared;
    prepared.config = configs.front();
    prepared.as_of = as_of;
    prepared.state = prepared_state::solved;
    prepared.points = built.outcomes[0].points;
    prepared.source_series_ids = built.outcomes[0].source_series_ids;
    prepared.points.front().discount_factor = planted;

    const auto ctx =
        f.h.context().with_party(f.h.tenant_id(), f.party_id, {f.party_id}, maker.account.username);
    const auto answered = ores::marketdata::service::app::answer_publication(
        ctx,
        ores::marketdata::service::app::derived_kind::curve,
        boost::uuids::to_string(f.config_id),
        as_of,
        {},
        "A curve a firing built",
        {},
        {},
        "manual",
        &prepared);
    REQUIRE(answered.outcome == ores::marketdata::service::app::publication_outcome::published);

    ores::marketdata::repository::market_observation_repository repo;
    const auto written = repo.read_latest_for_series(ctx, f.output_series_id);
    CHECK(written.size() == prepared.points.size());
    const auto holds_planted = std::ranges::any_of(
        written, [](const auto& observation) { return observation.value == "0.5"; });
    CHECK(holds_planted);
}

namespace {

/// The pillars the publish of the fixture's curve stored, as the read grades them.
std::vector<ores::marketdata::service::app::curve_pillar>
stored_pillars(const ores::database::context& ctx, const boost::uuids::uuid& config_id) {
    ores::marketdata::messaging::curve_publishes_filter by_config;
    by_config.bootstrap_config_id = config_id;
    const auto records = ores::marketdata::repository::curve_publish_repository{}.read_latest(
        ctx, 0, 10, {}, by_config);
    REQUIRE(records.size() == 1);
    return ores::utility::codec::json::read<
        std::vector<ores::marketdata::service::app::curve_pillar>>(records.front().health_pillars);
}

}

TEST_CASE("a_publish_of_one_curve_stores_the_pillars_of_the_curve_it_built", curve_batch_tags) {
    curve_fixture f;
    ores::marketdata::service::tests::zero_approval_kind zeroed(f.h);
    const auto maker = ores::marketdata::service::tests::seed_person(f.h);
    const auto ctx =
        f.h.context().with_party(f.h.tenant_id(), f.party_id, {f.party_id}, maker.account.username);

    const auto answered = ores::marketdata::service::app::answer_publication(
        ctx,
        ores::marketdata::service::app::derived_kind::curve,
        boost::uuids::to_string(f.config_id),
        as_of,
        {},
        "A curve a person publishes",
        {},
        {},
        "manual");
    REQUIRE(answered.outcome == ores::marketdata::service::app::publication_outcome::published);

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

TEST_CASE("an_apply_stores_the_pillars_a_firing_stated", curve_batch_tags) {
    curve_fixture f;
    ores::marketdata::service::tests::zero_approval_kind zeroed(f.h);
    const auto maker = ores::marketdata::service::tests::seed_person(f.h);
    const auto configs = configs_of(*f.party, {f.config_id});
    const auto built = curve_batch_service::build(*f.party, configs, as_of);
    REQUIRE(built.outcomes.size() == 1);
    REQUIRE(built.outcomes[0].state == prepared_state::solved);
    REQUIRE_FALSE(built.outcomes[0].health_pillars.empty());

    // A tenor no pillar of the fixture has. The record holds it only if the
    // apply stores what the firing stated and does not build the curve again.
    ores::marketdata::service::app::prepared_curve prepared;
    prepared.config = configs.front();
    prepared.as_of = as_of;
    prepared.state = prepared_state::solved;
    prepared.points = built.outcomes[0].points;
    prepared.source_series_ids = built.outcomes[0].source_series_ids;
    prepared.health_pillars = built.outcomes[0].health_pillars;
    prepared.health_pillars.front().tenor = "planted";

    const auto ctx =
        f.h.context().with_party(f.h.tenant_id(), f.party_id, {f.party_id}, maker.account.username);
    const auto answered = ores::marketdata::service::app::answer_publication(
        ctx,
        ores::marketdata::service::app::derived_kind::curve,
        boost::uuids::to_string(f.config_id),
        as_of,
        {},
        "A curve a firing built",
        {},
        {},
        "manual",
        &prepared);
    REQUIRE(answered.outcome == ores::marketdata::service::app::publication_outcome::published);

    const auto pillars = stored_pillars(ctx, f.config_id);
    REQUIRE(pillars.size() == prepared.health_pillars.size());
    CHECK(pillars.front().tenor == "planted");
}

TEST_CASE("an_apply_refuses_a_built_curve_that_is_not_the_one_it_applies", curve_batch_tags) {
    curve_fixture f;
    const auto second_id = f.seed_second_curve();
    const auto configs = configs_of(*f.party, {f.config_id});
    const auto built = curve_batch_service::build(*f.party, configs, as_of);
    REQUIRE(built.outcomes.size() == 1);

    const auto& kind = ores::marketdata::service::app::publication_kind_of(
        ores::marketdata::service::app::derived_kind::curve);
    const auto subject =
        kind.resolve_subject(*f.party, {}, boost::uuids::to_string(second_id), as_of);

    // The points belong to another curve. Applying them under this one would put a
    // curve's set under another's name, so the apply refuses rather than writes.
    ores::marketdata::service::app::prepared_curve prepared;
    prepared.config = configs.front();
    prepared.as_of = as_of;
    prepared.state = prepared_state::solved;
    prepared.points = built.outcomes[0].points;

    CHECK_THROWS_AS(kind.prepare_with(*f.party, subject, &prepared), std::invalid_argument);
}
