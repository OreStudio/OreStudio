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
 * FOR A PARTICULAR PURPOSE. See the GNU General Public License for more details.
 *
 * You should have received a copy of the GNU General Public License along with
 * this program; if not, write to the Free Software Foundation, Inc., 51 Franklin
 * Street, Fifth Floor, Boston, MA 02110-1301, USA.
 *
 */
#include "ores.marketdata.api/domain/market_series.hpp"
#include "ores.marketdata.api/domain/observation_lineage.hpp"
#include "ores.marketdata.api/generators/market_series_generator.hpp"
#include "ores.marketdata.api/generators/observation_lineage_generator.hpp"
#include "ores.marketdata.core/repository/market_series_repository.hpp"
#include "ores.marketdata.core/repository/observation_lineage_repository.hpp"
#include "ores.marketdata.service/app/series_source_reader.hpp"
#include "ores.testing/make_generation_context.hpp"
#include "ores.testing/scoped_database_helper.hpp"
#include <boost/uuid/uuid_io.hpp>
#include <catch2/catch_test_macros.hpp>
#include <chrono>
#include <stdexcept>
#include <string>
#include <vector>

namespace {

constexpr const char* series_source_tags = "[series_sources]";

using ores::marketdata::domain::market_series;
using ores::marketdata::generators::generate_synthetic_market_series;
using ores::marketdata::generators::generate_synthetic_observation_lineage;
using time_point = std::chrono::system_clock::time_point;

/**
 * @brief The series and the lineage a case states, and the read of them.
 */
struct source_fixture final {
    ores::testing::scoped_database_helper h;
    ores::utility::generation::generation_context gctx = ores::testing::make_generation_context(h);

    market_series
    series(const std::string& uri, const std::string& provider, const std::string& derivation) {
        auto s = generate_synthetic_market_series(gctx);
        s.oresmd_uri = uri;
        s.provider_code = provider;
        s.derivation_kind = derivation;
        if (derivation != "OBSERVED") {
            s.derivation_config_id = gctx.generate_uuid();
            s.derivation_config_version = 1;
        }
        ores::marketdata::repository::market_series_repository{}.write(h.context(), s);
        return s;
    }

    /// One point of a series at an instant, with the sources it read.
    void point(const market_series& made,
               const time_point at,
               const std::string& pillar,
               const std::vector<std::string>& sources) {
        auto l = generate_synthetic_observation_lineage(gctx);
        l.party_id = made.party_id;
        l.series_id = made.id;
        l.observation_datetime = at;
        l.oresmd_uri = made.oresmd_uri + "&term=" + pillar;
        std::string ids("[");
        for (const auto& id : sources)
            ids += (ids.size() > 1 ? ",\"" : "\"") + id + "\"";
        l.source_series_ids = ids + "]";
        l.change_reason_code = "system.test";
        l.change_commentary = "series source reader test";
        ores::marketdata::repository::observation_lineage_repository{}.write(h.context(), l);
    }

    ores::marketdata::messaging::list_series_sources_response read(const std::string& uri) {
        ores::marketdata::messaging::list_series_sources_request request;
        request.oresmd_uri = uri;
        return ores::marketdata::service::app::list_series_sources(h.context(), request);
    }
};

std::string id_of(const market_series& s) {
    return boost::uuids::to_string(s.id);
}

/// The address of a curve series no other case of the run writes to: the cases
/// share one tenant, and the read answers for every series of an address.
std::string new_curve_uri(source_fixture& f) {
    return "oresmd://ir/JPY?type=series&instrument=discount&quote=rate&curve_id=T-" +
           boost::uuids::to_string(f.gctx.generate_uuid());
}

}

TEST_CASE("a read names each source of the last set once, with the points that read it",
          series_source_tags) {
    source_fixture f;
    const auto curve_uri = new_curve_uri(f);
    const auto made = f.series(curve_uri, "ore", "IR_CURVE_BOOTSTRAP");
    const auto swap =
        f.series("oresmd://ir/JPY?type=series&instrument=ir_swap&quote=rate&fwd_start=1M&tenor=1M",
                 "tradeweb",
                 "OBSERVED");
    const auto funding = f.series("oresmd://ir/"
                                  "JPY?type=series&instrument=discount&quote=rate&curve_id=TEST-F",
                                  "ore",
                                  "IR_CURVE_BOOTSTRAP");
    const auto old =
        f.series("oresmd://ir/JPY?type=series&instrument=ir_swap&quote=rate&fwd_start=0M&tenor=1M",
                 "tradeweb",
                 "OBSERVED");
    const auto now = std::chrono::system_clock::now();
    f.point(made, now - std::chrono::hours(1), "1Y", {id_of(old)});
    f.point(made, now, "1Y", {id_of(swap), id_of(funding)});
    f.point(made, now, "2Y", {id_of(funding)});

    const auto answer = f.read(curve_uri);

    REQUIRE(answer.success);
    REQUIRE(answer.as_of);
    REQUIRE(answer.sources.size() == 2);
    CHECK(answer.sources[0].oresmd_uri == funding.oresmd_uri);
    CHECK(answer.sources[0].derivation_kind == "IR_CURVE_BOOTSTRAP");
    CHECK(answer.sources[0].points == 2);
    CHECK(answer.sources[1].oresmd_uri == swap.oresmd_uri);
    CHECK(answer.sources[1].provider_code == "tradeweb");
    CHECK(answer.sources[1].points == 1);
}

TEST_CASE("a source the store holds no series for is named by its id alone", series_source_tags) {
    source_fixture f;
    const auto curve_uri = new_curve_uri(f);
    const auto made = f.series(curve_uri, "ore", "IR_CURVE_BOOTSTRAP");
    const std::string missing = "00000000-0000-4000-8000-00000000abcd";
    f.point(made, std::chrono::system_clock::now(), "1Y", {missing});

    const auto answer = f.read(curve_uri);

    REQUIRE(answer.sources.size() == 1);
    CHECK(answer.sources[0].series_id == missing);
    CHECK(answer.sources[0].oresmd_uri.empty());
    CHECK(answer.sources[0].points == 1);
}

TEST_CASE("two parties' series of one address each answer with their own last set",
          series_source_tags) {
    source_fixture f;
    const auto curve_uri = new_curve_uri(f);
    const auto first = f.series(curve_uri, "ore", "IR_CURVE_BOOTSTRAP");
    const auto second = f.series(curve_uri, "ore", "IR_CURVE_BOOTSTRAP");
    const std::string swap_uri =
        "oresmd://ir/JPY?type=series&instrument=ir_swap&quote=rate&fwd_start=1M&tenor=1M";
    const auto swap_of_first = f.series(swap_uri, "tradeweb", "OBSERVED");
    const auto swap_of_second = f.series(swap_uri, "tradeweb", "OBSERVED");
    const auto only_second =
        f.series("oresmd://ir/JPY?type=series&instrument=ir_swap&quote=rate&fwd_start=2M&tenor=1M",
                 "tradeweb",
                 "OBSERVED");
    const auto now = std::chrono::system_clock::now();
    f.point(first, now, "1Y", {id_of(swap_of_first)});
    f.point(second, now - std::chrono::hours(2), "1Y", {id_of(swap_of_second), id_of(only_second)});

    const auto answer = f.read(curve_uri);

    REQUIRE(answer.sources.size() == 2);
    CHECK(answer.sources[0].oresmd_uri == swap_uri);
    CHECK(answer.sources[0].points == 2);
    CHECK(answer.sources[1].oresmd_uri == only_second.oresmd_uri);
    CHECK(answer.sources[1].points == 1);
}

TEST_CASE("a series with no lineage answers no source and no instant", series_source_tags) {
    source_fixture f;
    const std::string uri =
        "oresmd://ir/JPY?type=series&instrument=ir_swap&quote=rate&fwd_start=9M&tenor=1M";
    f.series(uri, "tradeweb", "OBSERVED");

    const auto answer = f.read(uri);

    CHECK(answer.success);
    CHECK(answer.sources.empty());
    CHECK_FALSE(answer.as_of);
}

TEST_CASE("a read that names no series is refused", series_source_tags) {
    source_fixture f;

    CHECK_THROWS_AS(f.read(""), std::invalid_argument);
}
