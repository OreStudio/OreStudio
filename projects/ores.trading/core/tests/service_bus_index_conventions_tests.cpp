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
#include "ores.trading.core/service/bus_index_conventions.hpp"
#include <boost/uuid/random_generator.hpp>
#include <catch2/catch_test_macros.hpp>
#include <cstdint>
#include <string>
#include <utility>
#include <vector>

namespace {

using ores::analytics::quant::domain::fixing_observation;
using ores::refdata::domain::ibor_index_convention;
using ores::refdata::domain::overnight_index_convention;
using ores::trading::service::all_pages;
using ores::trading::service::index_conventions_of;

const std::string index_conventions_family = "oresmd://ir/USD?type=fixing&index=ibor&name=LIBOR";

ibor_index_convention
index_conventions_term(const std::string& address, const std::string& calendar, int days) {
    ibor_index_convention row;
    row.oresmd_uri = address;
    row.fixing_calendar = calendar;
    row.settlement_days = days;
    return row;
}

overnight_index_convention index_conventions_overnight(const std::string& address,
                                                       const std::string& calendar) {
    overnight_index_convention row;
    row.oresmd_uri = address;
    row.fixing_calendar = calendar;
    return row;
}

/// A list of the given size, and the offsets it was asked from.
struct index_conventions_paged_list final {
    std::size_t size;
    std::vector<std::uint32_t> offsets{};

    std::pair<std::vector<int>, std::uint64_t> operator()(std::uint32_t offset,
                                                          std::uint32_t limit) {
        offsets.push_back(offset);
        std::vector<int> rows;
        for (std::size_t i = offset; i < size && rows.size() < limit; ++i)
            rows.push_back(static_cast<int>(i));
        return {std::move(rows), size};
    }
};

} // namespace

TEST_CASE("an_index_convention_answers_the_address_it_states", "[service]") {
    const std::vector term{index_conventions_term(index_conventions_family + "&tenor=3M", "UK", 2)};
    const std::vector<overnight_index_convention> overnight;
    const std::vector<std::string> addresses{index_conventions_family + "&tenor=3M"};

    const auto answers = index_conventions_of(addresses, term, overnight);

    REQUIRE(answers.size() == 1);
    REQUIRE(answers[0]);
    CHECK(answers[0]->observation == fixing_observation::per_period);
    CHECK(answers[0]->fixing_calendar == "UK");
    CHECK(answers[0]->fixing_days == 2);
}

TEST_CASE("an_index_convention_of_a_family_answers_each_tenor", "[service]") {
    const std::vector term{index_conventions_term(index_conventions_family, "UK", 2),
                           index_conventions_term(index_conventions_family + "&tenor=1M", "US", 1)};
    const std::vector<overnight_index_convention> overnight;
    const std::vector<std::string> addresses{
        index_conventions_family + "&tenor=6M",
        index_conventions_family + "&tenor=1M",
        "oresmd://ir/USD?tenor=6M&type=fixing&index=ibor&name=LIBOR",
        "oresmd://ir/USD?type=fixing&tenor=6M&index=ibor&name=LIBOR"};

    const auto answers = index_conventions_of(addresses, term, overnight);

    REQUIRE(answers[0]);
    CHECK(answers[0]->fixing_calendar == "UK");
    REQUIRE(answers[1]);
    CHECK(answers[1]->fixing_calendar == "US");
    REQUIRE(answers[2]);
    CHECK(answers[2]->fixing_calendar == "UK");
    REQUIRE(answers[3]);
    CHECK(answers[3]->fixing_calendar == "UK");
}

TEST_CASE("an_overnight_index_convention_fixes_daily", "[service]") {
    const std::vector<ibor_index_convention> term;
    const std::vector overnight{
        index_conventions_overnight("oresmd://ir/USD?type=fixing&index=ibor&name=SOFR", "US")};
    const std::vector<std::string> addresses{"oresmd://ir/USD?type=fixing&index=ibor&name=SOFR"};

    const auto answers = index_conventions_of(addresses, term, overnight);

    REQUIRE(answers[0]);
    CHECK(answers[0]->observation == fixing_observation::daily);
    CHECK(answers[0]->fixing_calendar == "US");
}

TEST_CASE("an_index_convention_of_the_party_is_read_before_one_of_the_platform", "[service]") {
    auto own = index_conventions_term(index_conventions_family, "OWN", 1);
    own.tenant_id =
        ores::utility::uuid::tenant_id::from_uuid(boost::uuids::random_generator()()).value();
    const std::vector term{own, index_conventions_term(index_conventions_family, "PLATFORM", 2)};
    const std::vector<overnight_index_convention> overnight;
    const std::vector<std::string> addresses{index_conventions_family};

    const auto answers = index_conventions_of(addresses, term, overnight);

    REQUIRE(answers[0]);
    CHECK(answers[0]->fixing_calendar == "OWN");
}

TEST_CASE("an_address_no_index_convention_states_has_a_reason", "[service]") {
    const std::vector term{index_conventions_term(index_conventions_family, "UK", 2)};
    const std::vector<overnight_index_convention> overnight;
    const std::vector<std::string> addresses{"oresmd://ir/JPY?type=fixing&index=ibor&name=TIBOR",
                                             "TERM"};

    const auto answers = index_conventions_of(addresses, term, overnight);

    REQUIRE(answers.size() == 2);
    CHECK_FALSE(answers[0]);
    CHECK(answers[0].error().find("TIBOR") != std::string::npos);
    CHECK_FALSE(answers[1]);
}

TEST_CASE("a_paged_list_is_read_until_a_short_page_or_its_total", "[service]") {
    index_conventions_paged_list longer{25};
    const auto all = all_pages<int>(10, longer);
    REQUIRE(all.size() == 25);
    CHECK(all.front() == 0);
    CHECK(all.back() == 24);
    CHECK(longer.offsets == std::vector<std::uint32_t>{0, 10, 20});

    index_conventions_paged_list exact{20};
    CHECK(all_pages<int>(10, exact).size() == 20);
    CHECK(exact.offsets == std::vector<std::uint32_t>{0, 10});

    index_conventions_paged_list empty{0};
    CHECK(all_pages<int>(10, empty).empty());
    CHECK(empty.offsets == std::vector<std::uint32_t>{0});
}
