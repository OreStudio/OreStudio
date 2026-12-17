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
#include "ores.marketdata.service/app/publication_kind.hpp"
#include "ores.marketdata.service/app/publication_lifecycle.hpp"
#include "ores.marketdata.service/app/publication_refusals.hpp"
#include "ores.testing/scoped_database_helper.hpp"
#include <boost/uuid/random_generator.hpp>
#include <catch2/catch_test_macros.hpp>
#include <catch2/matchers/catch_matchers_string.hpp>
#include <chrono>
#include <string>

constexpr const char* publication_refusals_tags = "[publication_refusals]";

using namespace ores::marketdata::service::app;

namespace {

constexpr auto refused_at = std::chrono::system_clock::time_point{std::chrono::seconds{1796000000}};

/// A subject of one kind, with an id no row holds, at a stated as-of.
publication_subject subject_of(derived_kind kind, const std::string& name) {
    static boost::uuids::random_generator uuid;
    return publication_subject{.kind = kind,
                               .subject_id = uuid(),
                               .subject_key = name,
                               .subject_name = name,
                               .as_of = refused_at};
}

}

TEST_CASE("a_refusal_names_the_candidate_and_the_check_that_refused_it",
          publication_refusals_tags) {
    // The reader of a refusal is the person who asked, so the words say which
    // candidate was refused and why, and never only that something was refused.
    ores::testing::scoped_database_helper h;
    for (const auto kind : {derived_kind::ir_vol_surface, derived_kind::fx_vol_surface}) {
        const auto why = publication_kind_of(kind).refusal_of_raise(
            h.context(), subject_of(kind, "USD-SOFOR-SURFACE"));
        REQUIRE(why);
        CHECK(why->find("calibration of USD-SOFOR-SURFACE") != std::string::npos);
        CHECK(why->find("as of ") != std::string::npos);
        CHECK(why->find("no candidate") != std::string::npos);
    }
}

TEST_CASE("one_check_reads_the_same_whichever_kind_refused_it", publication_refusals_tags) {
    // The page that states the checks quotes one sentence per check, so the two
    // surfaces cannot drift into two ways of saying the same thing.
    ores::testing::scoped_database_helper h;
    const auto ir =
        publication_kind_of(derived_kind::ir_vol_surface)
            .refusal_of_raise(h.context(), subject_of(derived_kind::ir_vol_surface, "EUR-SURFACE"));
    const auto fx =
        publication_kind_of(derived_kind::fx_vol_surface)
            .refusal_of_raise(h.context(), subject_of(derived_kind::fx_vol_surface, "EUR-SURFACE"));
    REQUIRE(ir);
    REQUIRE(fx);
    CHECK(*ir == *fx);
    CHECK(*ir == publication_refusals::no_candidate(publication_refusals::candidate_named(
                     "calibration", "EUR-SURFACE", refused_at)));
}

TEST_CASE("a_kind_with_no_candidate_before_the_raise_answers_no_candidate_check",
          publication_refusals_tags) {
    // The page states this departure and says why: a forward's ladder is computed
    // in the raise's own transaction, so there is no stored candidate to check
    // first. Whoever moves the compute before the raise changes this case and the
    // page together.
    ores::testing::scoped_database_helper h;
    CHECK_FALSE(
        publication_kind_of(derived_kind::fx_forward)
            .refusal_of_raise(h.context(), subject_of(derived_kind::fx_forward, "EUR/USD")));
}

TEST_CASE("a_curve_with_no_stored_candidate_is_refused_at_the_raise", publication_refusals_tags) {
    ores::testing::scoped_database_helper h;
    const auto refused =
        publication_kind_of(derived_kind::curve)
            .refusal_of_raise(h.context(), subject_of(derived_kind::curve, "EUR/USD"));
    REQUIRE(refused);
    CHECK(refused->find("Compute it first") != std::string::npos);
}

TEST_CASE("a_forward_set_of_a_pair_the_party_holds_no_blueprint_of_is_not_a_subject",
          publication_refusals_tags) {
    ores::testing::scoped_database_helper h;
    const auto party = boost::uuids::random_generator{}();

    CHECK_THROWS_WITH(publication_kind_of(derived_kind::fx_forward)
                          .resolve_subject(h.context(), party, "EUR/USD", refused_at),
                      Catch::Matchers::ContainsSubstring("holds no forward blueprint of EUR/USD"));
}

TEST_CASE("each_check_states_its_words_once_so_the_page_can_quote_them",
          publication_refusals_tags) {
    // The page quotes these sentences, so they are pinned here; a change to one
    // is a change to the page, which is the point of holding them in one place.
    const auto candidate =
        publication_refusals::candidate_named("calibration", "EUR-SURFACE", refused_at);
    CHECK(candidate == "calibration of EUR-SURFACE as of 2026-11-30T00:53:20.000000Z");
    CHECK(publication_refusals::another_party(candidate) ==
          "The calibration of EUR-SURFACE as of 2026-11-30T00:53:20.000000Z belongs to another "
          "party, "
          "and only a person acting for that party publishes it.");
    CHECK(publication_refusals::no_candidate(candidate) ==
          "There is no candidate to decide: the calibration of EUR-SURFACE as of "
          "2026-11-30T00:53:20.000000Z does not exist. Compute it first.");
    CHECK(publication_refusals::blocking_check(candidate, "It breaks 2 arbitrage conditions.") ==
          "The calibration of EUR-SURFACE as of 2026-11-30T00:53:20.000000Z failed a blocking "
          "check, so "
          "no rule may publish it: It breaks 2 arbitrage conditions.");
    CHECK(publication_refusals::second_open_request(candidate, "3F1B", "waiting") ==
          "Request 3F1B already asks to publish the calibration of EUR-SURFACE as of "
          "2026-11-30T00:53:20.000000Z, and it is waiting.");
}
