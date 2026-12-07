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
#include "ores.marketdata.core/terms/provider_terms.hpp"
#include "ores.marketdata.service/app/demand_calculator.hpp"
#include <boost/uuid/random_generator.hpp>
#include <algorithm>
#include <catch2/catch_test_macros.hpp>
#include <chrono>
#include <string>

namespace {

using namespace std::chrono_literals;
using ores::marketdata::service::app::compute_demand;
using ores::marketdata::service::app::demand_catalogue;
using ores::marketdata::service::app::demand_policy;

const std::string eur_usd = "oresmd://fx/EUR?type=quote&instrument=fx_spot&quote=rate&ccy=USD";
const std::string gbp_usd = "oresmd://fx/GBP?type=quote&instrument=fx_spot&quote=rate&ccy=USD";

struct app_demand_calculator_world {
    demand_catalogue c;
    boost::uuids::random_generator gen;
    std::chrono::system_clock::time_point now = std::chrono::system_clock::now();
    ores::marketdata::domain::feed sim;
    ores::marketdata::domain::feed live;

    app_demand_calculator_world() {
        sim.id = gen();
        sim.name = "bloomberg-sim";
        sim.publisher_code = "bloomberg";
        sim.session_code = "synthetic-local";
        live.id = gen();
        live.name = "bloomberg-live";
        live.publisher_code = "bloomberg";
        live.session_code = "frankfurter-eu";
        c.feeds = {sim, live};
        instrument("bloomberg", "EURUSD Curncy", eur_usd);
        instrument("bloomberg", "GBPUSD Curncy", gbp_usd);
        instrument("lseg", "EUR=", eur_usd);
    }

    void instrument(const std::string& provider, const std::string& id, const std::string& uri) {
        ores::marketdata::domain::market_data_vendor_instrument v;
        v.id = gen();
        v.provider_code = provider;
        v.id_scheme = provider == "lseg" ? "ric" : "bbg_ticker";
        v.external_id = id;
        v.field = provider == "lseg" ? "BID" : "PX_LAST";
        ores::marketdata::domain::market_data_mapping m;
        m.id = gen();
        m.vendor_instrument_id = v.id;
        m.oresmd_uri = uri;
        m.effective_from = now - 24h;
        c.instruments.push_back(v);
        c.mappings.push_back(m);
    }

    boost::uuids::uuid party_routed_to(const ores::marketdata::domain::feed& source,
                                       bool subscribed = true,
                                       bool derived_only = false) {
        const auto party = gen();
        ores::marketdata::domain::route r;
        r.id = gen();
        r.party_id = party;
        r.publisher_code = source.publisher_code;
        r.feed_id = source.id;
        c.routes.push_back(r);
        if (subscribed) {
            ores::marketdata::domain::subscription s;
            s.id = gen();
            s.party_id = party;
            s.provider_code = source.publisher_code;
            s.display = !derived_only;
            s.derived = derived_only;
            c.subscriptions.push_back(s);
        }
        return party;
    }
};

}

TEST_CASE("the_demand_of_an_adapter_is_the_mapped_ids_of_its_provider",
          "[app][demand_calculator]") {
    app_demand_calculator_world w;
    w.party_routed_to(w.sim);

    const auto result = compute_demand(w.c, w.now);

    REQUIRE(result.by_adapter.contains("bloomberg-sim"));
    const auto& ids = result.by_adapter.at("bloomberg-sim");
    REQUIRE(ids.size() == 2);
    CHECK(ids[0].external_id == "EURUSD Curncy");
    CHECK(ids[1].external_id == "GBPUSD Curncy");
    CHECK(result.refused.empty());
}

TEST_CASE("the_demand_holds_no_id_of_another_provider", "[app][demand_calculator]") {
    app_demand_calculator_world w;
    w.party_routed_to(w.sim);

    const auto result = compute_demand(w.c, w.now);

    for (const auto& id : result.by_adapter.at("bloomberg-sim"))
        CHECK(id.id_scheme == "bbg_ticker");
}

TEST_CASE("the_demand_is_the_union_over_the_parties_and_holds_no_id_twice",
          "[app][demand_calculator]") {
    app_demand_calculator_world w;
    w.party_routed_to(w.sim);
    w.party_routed_to(w.sim);

    const auto result = compute_demand(w.c, w.now);

    CHECK(result.by_adapter.at("bloomberg-sim").size() == 2);
}

TEST_CASE("parties_of_two_sources_give_each_adapter_its_own_set", "[app][demand_calculator]") {
    app_demand_calculator_world w;
    w.party_routed_to(w.sim);
    w.party_routed_to(w.live);

    const auto result = compute_demand(w.c, w.now);

    const auto& sim = result.by_adapter.at("bloomberg-sim");
    const auto& live = result.by_adapter.at("bloomberg-live");
    REQUIRE(sim.size() == live.size());
    for (std::size_t i = 0; i < sim.size(); ++i)
        CHECK(sim[i].external_id == live[i].external_id);
    CHECK(result.by_adapter.size() == 2);
}

TEST_CASE("a_subscribed_route_to_a_provider_whose_terms_are_not_accepted_demands_nothing",
          "[app][demand_calculator]") {
    app_demand_calculator_world w;
    ores::marketdata::domain::provider bloomberg;
    bloomberg.code = "bloomberg";
    bloomberg.terms_url = "https://example.org/terms";
    bloomberg.allows_storage = true;
    w.c.providers = {bloomberg};
    const auto party = w.party_routed_to(w.sim);

    const auto result = compute_demand(w.c, w.now);

    CHECK(result.by_adapter.at("bloomberg-sim").empty());
    REQUIRE(result.refused.size() == 1);
    CHECK(result.refused.front().party_id == party);
    CHECK(result.refused.front().reason == "terms_not_accepted");
}

TEST_CASE("an_accepted_provider_is_demanded_until_its_credit_changes", "[app][demand_calculator]") {
    app_demand_calculator_world w;
    ores::marketdata::domain::provider bloomberg;
    bloomberg.code = "bloomberg";
    bloomberg.terms_url = "https://example.org/terms";
    bloomberg.terms_credit = "Source: Example";
    bloomberg.allows_storage = true;
    w.c.providers = {ores::marketdata::terms::accept_terms(bloomberg, "super_admin", w.now)};
    w.party_routed_to(w.sim);

    const auto accepted = compute_demand(w.c, w.now);
    w.c.providers.front().terms_credit = "Source: Example, revised";
    const auto changed = compute_demand(w.c, w.now);

    CHECK(accepted.refused.empty());
    CHECK(accepted.by_adapter.at("bloomberg-sim").size() == 2);
    REQUIRE(changed.refused.size() == 1);
    CHECK(changed.refused.front().reason == "terms_not_accepted");
    CHECK(changed.by_adapter.at("bloomberg-sim").empty());
}

TEST_CASE("a_provider_with_no_terms_page_is_demanded_as_before", "[app][demand_calculator]") {
    app_demand_calculator_world w;
    ores::marketdata::domain::provider bloomberg;
    bloomberg.code = "bloomberg";
    w.c.providers = {bloomberg};
    w.party_routed_to(w.sim);

    const auto result = compute_demand(w.c, w.now);

    CHECK(result.refused.empty());
    CHECK(result.by_adapter.at("bloomberg-sim").size() == 2);
}

TEST_CASE("a_route_without_a_subscription_is_refused_as_not_entitled", "[app][demand_calculator]") {
    app_demand_calculator_world w;
    const auto party = w.party_routed_to(w.sim, false);

    const auto result = compute_demand(w.c, w.now);

    REQUIRE(result.refused.size() == 1);
    CHECK(result.refused.front().party_id == party);
    CHECK(result.refused.front().adapter_id == "bloomberg-sim");
    CHECK(result.refused.front().reason == "not_entitled");
    REQUIRE(result.by_adapter.contains("bloomberg-sim"));
    CHECK(result.by_adapter.at("bloomberg-sim").empty());
}

TEST_CASE("a_subscription_with_only_the_derived_right_still_entitles_a_party",
          "[app][demand_calculator]") {
    app_demand_calculator_world w;
    w.party_routed_to(w.sim, true, true);

    const auto result = compute_demand(w.c, w.now);

    CHECK(result.refused.empty());
    CHECK(result.by_adapter.at("bloomberg-sim").size() == 2);
}

TEST_CASE("a_subscription_with_no_right_does_not_entitle_a_party", "[app][demand_calculator]") {
    app_demand_calculator_world w;
    w.party_routed_to(w.sim);
    w.c.subscriptions.front().display = false;

    const auto result = compute_demand(w.c, w.now);

    CHECK(result.refused.size() == 1);
}

TEST_CASE("a_mapping_that_does_not_hold_now_adds_no_id", "[app][demand_calculator]") {
    app_demand_calculator_world w;
    w.party_routed_to(w.sim);
    w.c.mappings.front().effective_to = w.now - 1h;

    const auto result = compute_demand(w.c, w.now);

    REQUIRE(result.by_adapter.at("bloomberg-sim").size() == 1);
    CHECK(result.by_adapter.at("bloomberg-sim").front().external_id == "GBPUSD Curncy");
}

TEST_CASE("a_party_restricted_to_an_item_demands_only_its_ids", "[app][demand_calculator]") {
    app_demand_calculator_world w;
    w.party_routed_to(w.sim);
    demand_policy policy;
    policy.requirements = [](const auto&, const auto&) {
        return std::optional<std::set<std::string>>(std::set<std::string>{eur_usd});
    };

    const auto result = compute_demand(w.c, w.now, policy);

    REQUIRE(result.by_adapter.at("bloomberg-sim").size() == 1);
    CHECK(result.by_adapter.at("bloomberg-sim").front().external_id == "EURUSD Curncy");
}

TEST_CASE("the_inputs_of_a_composite_join_the_demand", "[app][demand_calculator]") {
    app_demand_calculator_world w;
    w.party_routed_to(w.sim);
    demand_policy policy;
    policy.requirements = [](const auto&, const auto&) {
        return std::optional<std::set<std::string>>(std::set<std::string>{
            "oresmd://fx/EUR?type=quote&instrument=fx_spot&quote=rate&ccy=CHF"});
    };
    policy.composite_inputs = [](const std::string&) {
        return std::vector<std::string>{eur_usd, gbp_usd};
    };

    const auto result = compute_demand(w.c, w.now, policy);

    CHECK(result.by_adapter.at("bloomberg-sim").size() == 2);
}

TEST_CASE("a_route_to_a_source_the_catalogue_lacks_adds_nothing", "[app][demand_calculator]") {
    app_demand_calculator_world w;
    w.party_routed_to(w.sim);
    w.c.routes.front().feed_id = w.gen();

    const auto result = compute_demand(w.c, w.now);

    CHECK(result.by_adapter.empty());
}

TEST_CASE("a_scoped_feed_is_asked_only_for_the_items_of_its_scope", "[app][demand_calculator]") {
    app_demand_calculator_world w;
    ores::marketdata::domain::feed_scope scope;
    scope.id = w.gen();
    scope.feed_id = w.live.id;
    scope.asset_class = "fx";
    scope.item = eur_usd;
    w.c.scopes.push_back(scope);
    w.party_routed_to(w.live);
    w.party_routed_to(w.sim);

    const auto result = compute_demand(w.c, w.now);

    const auto& live = result.by_adapter.at("bloomberg-live");
    REQUIRE(live.size() == 1);
    CHECK(live[0].external_id == "EURUSD Curncy");
    CHECK(result.by_adapter.at("bloomberg-sim").size() == 2);
}

TEST_CASE("a_party_that_newly_needs_an_id_puts_it_in_the_image_once", "[app][demand_calculator]") {
    using ores::marketdata::service::app::image_of;
    app_demand_calculator_world w;
    w.party_routed_to(w.sim);
    const auto first = compute_demand(w.c, w.now);
    const auto& before = first.served_by_adapter.at("bloomberg-sim");

    CHECK(image_of({}, before).size() == 2);
    CHECK(image_of(before, before).empty());

    w.party_routed_to(w.sim);
    w.party_routed_to(w.sim);
    const auto second = compute_demand(w.c, w.now);
    const auto image = image_of(before, second.served_by_adapter.at("bloomberg-sim"));
    REQUIRE(image.size() == 2);
    CHECK(image[0].external_id != image[1].external_id);
}

TEST_CASE("an_id_the_adapter_rejected_is_in_the_next_image_again", "[app][demand_calculator]") {
    using ores::marketdata::service::app::image_of;
    using ores::marketdata::service::app::served_after;
    app_demand_calculator_world w;
    w.party_routed_to(w.sim);
    const auto demanded = compute_demand(w.c, w.now).served_by_adapter.at("bloomberg-sim");
    REQUIRE(demanded.size() == 2);

    ores::marketdata::messaging::rejected_id refused;
    const auto& first = *demanded.begin();
    refused.id = {first.id_scheme, first.external_id, first.field};
    refused.reason = "unknown";
    const auto served = served_after(demanded, {refused});

    CHECK(served.size() == 1);
    CHECK_FALSE(served.contains(first));
    const auto image = image_of(served, demanded);
    REQUIRE(image.size() == 1);
    CHECK(image[0].external_id == first.external_id);
}

TEST_CASE("an_id_is_held_through_the_oldest_last_date_of_the_parties_that_need_it",
          "[app][demand_calculator]") {
    using namespace std::chrono_literals;
    using ores::marketdata::service::app::held_key;
    using ores::marketdata::service::app::held_through;
    using ores::marketdata::service::app::served_id;
    const boost::uuids::uuid alpha{{1}};
    const boost::uuids::uuid beta{{2}};
    const std::string tenant = "t";
    const std::set<served_id> served{
        {tenant, alpha, "iso4217", "USD", "rate"},
        {tenant, beta, "iso4217", "USD", "rate"},
        {tenant, alpha, "iso4217", "GBP", "rate"},
    };
    const std::map<std::tuple<std::string, std::string, std::string>, std::string> item_of{
        {{"iso4217", "USD", "rate"}, "usd"},
        {{"iso4217", "GBP", "rate"}, "gbp"},
    };
    const std::map<held_key, std::chrono::year_month_day> held{
        {{tenant, alpha, "usd"}, 2026y / 12 / 4},
        {{tenant, beta, "usd"}, 2026y / 11 / 30},
        {{tenant, alpha, "gbp"}, 2026y / 12 / 4},
    };

    const auto result = held_through(served, item_of, held);

    REQUIRE(result.size() == 2);
    const auto usd = std::ranges::find(
        result, std::string("USD"), [](const auto& h) { return h.id.external_id; });
    REQUIRE(usd != result.end());
    CHECK(usd->date == 2026y / 11 / 30);
}

TEST_CASE("an_id_one_of_its_parties_holds_nothing_of_is_left_out", "[app][demand_calculator]") {
    using namespace std::chrono_literals;
    using ores::marketdata::service::app::held_key;
    using ores::marketdata::service::app::held_through;
    using ores::marketdata::service::app::served_id;
    const boost::uuids::uuid alpha{{1}};
    const boost::uuids::uuid beta{{2}};
    const std::set<served_id> served{
        {"t", alpha, "iso4217", "USD", "rate"},
        {"t", beta, "iso4217", "USD", "rate"},
        {"t", alpha, "iso4217", "JPY", "rate"},
    };
    const std::map<std::tuple<std::string, std::string, std::string>, std::string> item_of{
        {{"iso4217", "USD", "rate"}, "usd"},
    };
    const std::map<held_key, std::chrono::year_month_day> held{
        {{"t", alpha, "usd"}, 2026y / 12 / 4},
    };

    CHECK(held_through(served, item_of, held).empty());
}

TEST_CASE("a_series_whose_id_an_adapter_rejects_is_refused_with_the_reason",
          "[app][demand_calculator]") {
    app_demand_calculator_world w;
    ores::marketdata::messaging::adapter_status sim;
    sim.adapter_id = "bloomberg-sim";
    sim.provider_code = "bloomberg";
    sim.rejected = {{{"bbg_ticker", "GBPUSD Curncy", "PX_LAST"}, "underivable: no publisher"},
                    {{"bbg_ticker", "EURUSD Curncy", "PX_LAST"}, "not_ready"}};

    const auto refused = ores::marketdata::service::app::refused_series(w.c, {sim}, w.now);

    REQUIRE(refused.size() == 1);
    CHECK(refused.at(
              {"bloomberg", "oresmd://fx/GBP?type=series&instrument=fx_spot&quote=rate&ccy=USD"}) ==
          "underivable: no publisher");
}

TEST_CASE("a_series_one_adapter_of_the_provider_accepts_is_not_refused",
          "[app][demand_calculator]") {
    app_demand_calculator_world w;
    ores::marketdata::messaging::adapter_status sim;
    sim.adapter_id = "bloomberg-sim";
    sim.provider_code = "bloomberg";
    sim.rejected = {{{"bbg_ticker", "GBPUSD Curncy", "PX_LAST"}, "unknown"}};
    ores::marketdata::messaging::adapter_status live;
    live.adapter_id = "bloomberg-live";
    live.provider_code = "bloomberg";
    live.accepted = {{"bbg_ticker", "GBPUSD Curncy", "PX_LAST"}};

    CHECK(ores::marketdata::service::app::refused_series(w.c, {sim, live}, w.now).empty());
}

TEST_CASE("an_id_rejected_by_an_adapter_of_another_provider_refuses_nothing_of_this_one",
          "[app][demand_calculator]") {
    app_demand_calculator_world w;
    ores::marketdata::messaging::adapter_status other;
    other.adapter_id = "lseg-sim";
    other.provider_code = "lseg";
    other.rejected = {{{"bbg_ticker", "GBPUSD Curncy", "PX_LAST"}, "unknown"}};

    CHECK(ores::marketdata::service::app::refused_series(w.c, {other}, w.now).empty());
}
