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
#include "ores.database/query_builder/execute.hpp"
#include "ores.inbox.api/domain/approval_kind.hpp"
#include "ores.inbox.core/repository/approval_kind_repository.hpp"
#include "ores.inbox.core/service/approval_lifecycle.hpp"
#include "ores.marketdata.api/messaging/operations_protocol.hpp"
#include "ores.marketdata.core/repository/curve_publish_repository.hpp"
#include "ores.marketdata.core/repository/publication_repository.hpp"
#include "ores.marketdata.service/messaging/publish_due_curves_handler.hpp"
#include "ores.utility/uuid/tenant_id.hpp"
#include <algorithm>
#include <catch2/catch_test_macros.hpp>
#include <chrono>
#include <stdexcept>
#include <string>

constexpr const char* curve_republish_tags = "[curve_republish]";

namespace {

using ores::inbox::service::approval_lifecycle;
using ores::marketdata::service::app::curve_publish_kind_code;
using ores::marketdata::service::tests::curve_fixture;
using ores::marketdata::service::tests::seed_person;
using ores::marketdata::service::tests::zero_approval_kind;


}

using namespace ores::marketdata::messaging;

TEST_CASE("the_sweep_publishes_each_curve_and_names_the_one_that_cannot_build",
          curve_republish_tags) {
    curve_fixture f;
    zero_approval_kind zeroed(f.h);
    const auto maker = seed_person(f.h);
    // A second config with no pillars: its bootstrap cannot run, so the sweep
    // must name it and leave the first curve's publish in place.
    f.seed_second_curve();

    const auto ctx =
        f.h.context().with_party(f.h.tenant_id(), f.party_id, {f.party_id}, maker.account.username);
    const auto resp = publish_due_curves_handler::publish_all(ctx);

    // One curve cannot build, so the firing did not do everything it was asked
    // even though the other curve published.
    CHECK_FALSE(resp.success);
    REQUIRE(resp.curves.size() == 2);

    const auto first = std::ranges::find_if(resp.curves, [&](const auto& one) {
        return one.bootstrap_config_id == boost::uuids::to_string(f.config_id);
    });
    REQUIRE(first != resp.curves.end());
    CHECK(first->status == "published");
    CHECK(first->duration_ms >= 0);
    CHECK(f.output_point_count() == 2);

    const auto second = std::ranges::find_if(resp.curves, [&](const auto& one) {
        return one.bootstrap_config_id != boost::uuids::to_string(f.config_id);
    });
    REQUIRE(second != resp.curves.end());
    CHECK(second->status == "failed");
    CHECK_FALSE(second->message.empty());
}

TEST_CASE("one_firing_builds_the_funding_curve_and_the_projection_that_reads_it",
          curve_republish_tags) {
    curve_fixture f;
    zero_approval_kind zeroed(f.h);
    const auto maker = seed_person(f.h);
    // The projection discounts off the fixture's funding curve, so the plan must
    // visit the funding curve first: its set has to be live before the projection
    // can read it, and nothing but the order makes that true.
    const auto projection_id = f.seed_projection_curve();

    const auto ctx =
        f.h.context().with_party(f.h.tenant_id(), f.party_id, {f.party_id}, maker.account.username);
    const auto resp = publish_due_curves_handler::publish_all(ctx);

    std::string detail = "firing message: " + resp.message;
    for (const auto& curve : resp.curves)
        detail += " | " + curve.bootstrap_config_id + ": " + curve.status + ", " + curve.message;
    INFO(detail);
    REQUIRE(resp.success);
    REQUIRE(resp.curves.size() == 2);
    CHECK(resp.message.contains("published 2 of 2"));

    CHECK(resp.curves[0].bootstrap_config_id == boost::uuids::to_string(f.config_id));
    CHECK(resp.curves[0].status == "published");
    CHECK(resp.curves[1].bootstrap_config_id == boost::uuids::to_string(projection_id));
    CHECK(resp.curves[1].status == "published");
}

TEST_CASE("one_firing_publishes_every_set_it_moves_under_one_act", curve_republish_tags) {
    curve_fixture f;
    zero_approval_kind zeroed(f.h);
    const auto maker = seed_person(f.h);
    const auto projection_id = f.seed_projection_curve();

    const auto ctx =
        f.h.context().with_party(f.h.tenant_id(), f.party_id, {f.party_id}, maker.account.username);
    const auto resp = publish_due_curves_handler::publish_all(ctx);
    std::string detail = "firing message: " + resp.message;
    for (const auto& curve : resp.curves)
        detail += " | " + curve.bootstrap_config_id + ": " + curve.status + ", " + curve.message;
    INFO(detail);
    REQUIRE(resp.success);
    REQUIRE(resp.curves.size() == 2);

    // The sets the firing moved: the two curves of the fixture, and no other
    // case's rows, because a test run shares one tenant.
    const auto sets = ores::marketdata::repository::curve_publish_repository{}.read_latest(ctx);
    const auto live = [&] {
        std::vector<ores::marketdata::domain::curve_publish> out;
        for (const auto& set : sets)
            if (set.published_at && set.withdrawn_at == std::nullopt &&
                (set.bootstrap_config_id == f.config_id ||
                 set.bootstrap_config_id == projection_id))
                out.push_back(set);
        return out;
    }();
    REQUIRE(live.size() == 2);
    // One act, one row, and both sets name it.
    CHECK_FALSE(live[0].publication_id.is_nil());
    CHECK(live[0].publication_id == live[1].publication_id);

    const auto act = ores::marketdata::repository::publication_repository{}.read_latest(
        ctx, boost::uuids::to_string(live[0].publication_id));
    REQUIRE_FALSE(act.empty());
    CHECK(act.front().party_id == f.party_id);
    CHECK(act.front().origin_code == "scheduled");
    CHECK(act.front().published_by == maker.account.username);
    // The act states one instant and one as-of for every set it moved. The set
    // states its instant as an optional, so the value is asserted present first:
    // comparing against the optional prints the expectation as {?} and leaves a
    // failure unreadable.
    REQUIRE(live[0].published_at.has_value());
    REQUIRE(live[1].published_at.has_value());
    CHECK(act.front().published_at == *live[0].published_at);
    CHECK(*live[1].published_at == *live[0].published_at);
    CHECK(act.front().as_of == live[0].as_of);
}

TEST_CASE("a_projection_reads_its_funding_curve_from_that_curves_reference_date",
          curve_republish_tags) {
    curve_fixture f;
    zero_approval_kind zeroed(f.h);
    const auto maker = seed_person(f.h);
    // The projection's first deposit is 6M and the funding curve's first point is
    // 12M, so the pillar falls between the funding curve's reference date, where the
    // discount factor is one by definition, and its first stored point. A stored set
    // states no reference date, so the projection must anchor the curve it reads.
    const auto projection_id = f.seed_projection_curve_with_a_short_pillar();

    const auto ctx =
        f.h.context().with_party(f.h.tenant_id(), f.party_id, {f.party_id}, maker.account.username);
    const auto resp = publish_due_curves_handler::publish_all(ctx);

    INFO(resp.message);
    for (const auto& curve : resp.curves) {
        INFO(curve.name << ": " << curve.status << " " << curve.message);
        CHECK(curve.status == "published");
    }
    REQUIRE(resp.success);
    const auto projection = std::ranges::find_if(resp.curves, [&](const auto& one) {
        return one.bootstrap_config_id == boost::uuids::to_string(projection_id);
    });
    REQUIRE(projection != resp.curves.end());
    CHECK(projection->status == "published");
}

TEST_CASE("a_projection_whose_funding_curve_cannot_build_is_deferred_not_failed",
          curve_republish_tags) {
    curve_fixture f;
    zero_approval_kind zeroed(f.h);
    const auto maker = seed_person(f.h);
    // A configuration with no pillars cannot build, and the projection reads it.
    // Its input never publishes, so the projection is deferred rather than failed:
    // an input that has not arrived is not a break.
    const auto broken_id = f.seed_second_curve();
    const auto projection_id = f.seed_projection_curve(broken_id);

    const auto ctx =
        f.h.context().with_party(f.h.tenant_id(), f.party_id, {f.party_id}, maker.account.username);
    const auto resp = publish_due_curves_handler::publish_all(ctx);

    // The funding curve of the fixture still publishes, so the firing broke once.
    CHECK_FALSE(resp.success);
    REQUIRE(resp.curves.size() == 3);

    const auto projection = std::ranges::find_if(resp.curves, [&](const auto& one) {
        return one.bootstrap_config_id == boost::uuids::to_string(projection_id);
    });
    REQUIRE(projection != resp.curves.end());
    CHECK(projection->status == "deferred");
    // The deferral names the member that kept the projection out, so a reader of
    // the firing knows which curve to look at and not only that one is missing.
    CHECK(projection->message.contains("which this firing did not build"));

    // A curve that waits writes nothing, so it cannot cost the firing the curves
    // that did build: the set this one published stands.
    CHECK(f.output_point_count() > 0);

    const auto broken = std::ranges::find_if(resp.curves, [&](const auto& one) {
        return one.bootstrap_config_id == boost::uuids::to_string(broken_id);
    });
    REQUIRE(broken != resp.curves.end());
    CHECK(broken->status == "failed");
}

TEST_CASE("a_projection_the_funding_curve_cannot_span_fails_rather_than_waits",
          curve_republish_tags) {
    curve_fixture f;
    zero_approval_kind zeroed(f.h);
    const auto maker = seed_person(f.h);
    // The projection's ladder reaches 5Y and the funding curve's last point is 2Y.
    // Its own pillars are quoted, so nothing waits for the market: the pair itself
    // does not hold, and a deferral here would retry the same refusal for ever.
    const auto projection_id = f.seed_projection_curve_past_its_funding_curve();

    const auto ctx =
        f.h.context().with_party(f.h.tenant_id(), f.party_id, {f.party_id}, maker.account.username);
    const auto resp = publish_due_curves_handler::publish_all(ctx);

    CHECK_FALSE(resp.success);
    const auto projection = std::ranges::find_if(resp.curves, [&](const auto& one) {
        return one.bootstrap_config_id == boost::uuids::to_string(projection_id);
    });
    REQUIRE(projection != resp.curves.end());
    CHECK(projection->status == "failed");
    CHECK(projection->message.contains("does not cover it"));
}

TEST_CASE("each_firing_supersedes_the_publish_the_one_before_it_made", curve_republish_tags) {
    curve_fixture f;
    zero_approval_kind zeroed(f.h);
    const auto maker = seed_person(f.h);
    const auto ctx =
        f.h.context().with_party(f.h.tenant_id(), f.party_id, {f.party_id}, maker.account.username);

    // Two past instants, so the reader that serves the curve sees both sets.
    const auto first_at = std::chrono::system_clock::now() - std::chrono::hours(2);
    REQUIRE(publish_due_curves_handler::publish_all(ctx, first_at).success);
    REQUIRE(publish_due_curves_handler::publish_all(ctx, first_at + std::chrono::hours(1)).success);

    auto lg = ores::logging::make_logger("test.curve_republish");
    const auto rows = ores::database::query_builder::execute_parameterized_multi_column_query(
        ctx,
        "select (count(*) = 2)::text, (count(*) filter (where superseded_at is null) = 1)::text, "
        "(max(as_of) > min(as_of))::text "
        "from ores_marketdata_curve_publishes_tbl where output_series_id = $1::uuid "
        "and valid_to = ores_utility_infinity_timestamp_fn()",
        {boost::uuids::to_string(f.output_series_id)},
        lg,
        "reading the curve publishes of two firings");

    REQUIRE(rows.size() == 1);
    REQUIRE(rows.front().size() == 3);
    // Two sets were written, exactly one is live, and the live one is the later.
    CHECK(rows.front()[0].value_or("") == "true");
    CHECK(rows.front()[1].value_or("") == "true");
    CHECK(rows.front()[2].value_or("") == "true");
}
