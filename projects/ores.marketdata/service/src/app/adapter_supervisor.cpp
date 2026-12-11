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
#include "ores.marketdata.service/app/adapter_supervisor.hpp"
#include "ores.database/query_builder/execute.hpp"
#include "ores.database/service/tenant_context.hpp"
#include "ores.marketdata.api/datum/oresmd_uri_codec.hpp"
#include "ores.marketdata.api/domain/adapter_subjects.hpp"
#include "ores.marketdata.api/domain/provider.hpp"
#include "ores.marketdata.core/repository/adapter_repository.hpp"
#include "ores.marketdata.core/terms/provider_terms.hpp"
#include "ores.marketdata.service/app/demand_catalogue_reader.hpp"
#include "ores.marketdata.service/app/feed_health.hpp"
#include "ores.nats/domain/wire_codec.hpp"
#include "ores.platform/time/datetime.hpp"
#include "ores.service/messaging/handler_helpers.hpp"
#include <boost/uuid/string_generator.hpp>
#include <algorithm>
#include <tuple>

namespace ores::marketdata::service::app {

using namespace ores::logging;

namespace {

constexpr auto demand_retry_delay = std::chrono::seconds(2);

/// The last fixing date each party holds of each named item of one provider, in one tenant.
/// The items arrive as one text, a line each, so a URI's own punctuation needs no quoting.
constexpr auto held_through_sql = R"sql(
select s.party_id::text, s.oresmd_uri, last_fixing.fixing_date::text
from ores_marketdata_market_series_tbl s
cross join lateral (
    select f.fixing_date
      from ores_marketdata_market_fixings_tbl f
     where f.tenant_id = s.tenant_id
       and f.party_id = s.party_id
       and f.series_id = s.id
       and f.valid_to = ores_utility_infinity_timestamp_fn()
     order by f.fixing_date desc
     limit 1
) last_fixing
where s.valid_to = ores_utility_infinity_timestamp_fn()
  and s.provider_code = $1
  and s.oresmd_uri = any(string_to_array($2, E'\n')))sql";

}

/// What the supervisor reads from the database: the demand catalogue and the provider codes.
struct adapter_supervisor::snapshot {
    demand_catalogue catalogue;
    std::set<std::string> providers;
    /// The adapter modules the catalogue defines. A module outside it is refused.
    std::set<std::string> adapter_codes;
    /// The vendor ids of the catalogue as provider, scheme, id and field, for the universe check.
    std::set<std::tuple<std::string, std::string, std::string, std::string>> ids;
    /// The routes that name each source, by source name. A route that names no catalogue
    /// source is not counted.
    std::map<std::string, std::uint32_t> routes_by_source;
};

adapter_supervisor::adapter_supervisor(ores::nats::service::client& nats,
                                       const ores::database::context& ctx,
                                       std::chrono::milliseconds heartbeat_timeout)
    : nats_(nats)
    , ctx_(ctx)
    , registry_(heartbeat_timeout)
    , snapshot_(std::make_shared<snapshot>())
    , health_(ctx) {}

adapter_supervisor::~adapter_supervisor() {
    stop_.store(true, std::memory_order_relaxed);
    subs_.announce.reset();
    subs_.heartbeat.reset();
    if (monitor_.joinable())
        monitor_.join();
}

void adapter_supervisor::start() {
    health_.since = std::chrono::system_clock::now();
    refresh();
    const auto announce = domain::adapter_announce_subject();
    const auto heartbeat = domain::adapter_heartbeat_subject_all();
    ORES_LOG_SEV(lg(), info) << "Starting adapter supervisor: '" << announce << "' and '"
                             << heartbeat << "'";
    subs_.announce =
        nats_.subscribe(announce, [this](ores::nats::message msg) { announce_message(msg); });
    subs_.heartbeat =
        nats_.subscribe(heartbeat, [this](ores::nats::message msg) { heartbeat_message(msg); });
    monitor_ = std::thread(&adapter_supervisor::monitor_loop, this);
}

void adapter_supervisor::refresh() {
    const auto system_ctx = ores::database::service::tenant_context::with_system_tenant(ctx_);
    auto next = std::make_shared<snapshot>();
    for (const auto& adapter : repository::adapter_repository{}.read_latest(system_ctx))
        next->adapter_codes.insert(adapter.code);
    next->catalogue = read_demand_catalogue(ctx_);
    for (const auto& provider : next->catalogue.providers)
        next->providers.insert(provider.code);
    for (const auto& v : next->catalogue.instruments)
        next->ids.emplace(v.provider_code, v.id_scheme, v.external_id, v.field);

    std::map<boost::uuids::uuid, std::string> source_names;
    for (const auto& source : next->catalogue.feeds)
        source_names.emplace(source.id, source.name);
    for (const auto& route : next->catalogue.routes)
        if (const auto found = source_names.find(route.feed_id); found != source_names.end())
            ++next->routes_by_source[found->second];

    {
        std::lock_guard lock(mu_);
        snapshot_ = next;
        for (const auto& id : registry_.demandable())
            needs_demand_[id] = std::chrono::steady_clock::now();
    }
    if (listener_)
        listener_(next->catalogue, std::chrono::system_clock::now());
}

void adapter_supervisor::owe_demand(const std::string& adapter_id,
                                    std::chrono::steady_clock::time_point from) {
    std::lock_guard lock(mu_);
    needs_demand_[adapter_id] = from;
}

std::shared_ptr<const adapter_supervisor::snapshot> adapter_supervisor::current() const {
    std::lock_guard lock(mu_);
    return snapshot_;
}

std::vector<messaging::adapter_status> adapter_supervisor::status() const {
    auto adapters = registry_.status();
    const auto snap = current();
    std::map<std::string, feed_cause> causes;
    {
        std::lock_guard lock(health_.causes_mu);
        causes = health_.causes;
    }
    for (auto& adapter : adapters) {
        adapter.routes_seen = routes_for(adapter.adapter_id);
        // The board states the same cause the notices state, so a person who opens it after
        // reading a notice reads the same sentence about the same feed.
        if (const auto found = causes.find(adapter.adapter_id); found != causes.end())
            adapter.cause = std::string(to_string(found->second));
    }
    return adapters;
}

std::map<std::pair<std::string, std::string>, std::string>
adapter_supervisor::refused_series() const {
    return app::refused_series(
        current()->catalogue, registry_.status(), std::chrono::system_clock::now());
}

std::uint32_t adapter_supervisor::routes_for(const std::string& adapter_id) const {
    const auto snap = current();
    const auto found = snap->routes_by_source.find(adapter_id);
    return found != snap->routes_by_source.end() ? found->second : 0;
}

messaging::adapter_announce_response
adapter_supervisor::on_announce(const messaging::adapter_announce_request& request,
                                std::chrono::system_clock::time_point now) {
    const auto snap = current();
    universe_check check;
    check.adapter_known = [&](const std::string& adapter) {
        return snap->adapter_codes.contains(adapter);
    };
    check.provider_known = [&](const std::string& provider) {
        return snap->providers.contains(provider);
    };
    check.id_known = [&](const std::string& provider, const messaging::vendor_id& id) {
        return snap->ids.contains({provider, id.id_scheme, id.external_id, id.field});
    };
    const auto response = registry_.announce(request, check, now);
    ORES_LOG_SEV(lg(), response.success ? info : warn)
        << "Adapter '" << request.adapter_id << "' of provider '" << request.provider_code
        << "' announced: " << (response.success ? "ready" : response.message) << " ("
        << response.served_count << " served, " << response.unknown_count << " unknown)";
    if (response.success)
        owe_demand(request.adapter_id);
    return response;
}

void adapter_supervisor::on_heartbeat(const std::string& adapter_id,
                                      std::uint64_t counter,
                                      std::chrono::system_clock::time_point now) {
    const auto outcome = registry_.heartbeat(adapter_id, counter, now);
    if (outcome.recovered) {
        ORES_LOG_SEV(lg(), info) << "Adapter '" << adapter_id << "' recovered: sending its demand";
        owe_demand(adapter_id);
    } else if (!outcome.known) {
        bool first = false;
        {
            std::lock_guard lock(mu_);
            first = unknown_reported_.insert(adapter_id).second;
        }
        if (first)
            ORES_LOG_SEV(lg(), warn)
                << "Heartbeat of adapter '" << adapter_id
                << "' that has not announced itself: ignored until it announces";
    }
}

void adapter_supervisor::announce_message(const ores::nats::message& msg) {
    auto request =
        ores::nats::default_wire_codec().decode<messaging::adapter_announce_request>(msg.data);
    if (!request) {
        ORES_LOG_SEV(lg(), warn) << "Failed to decode an announce on '" << msg.subject
                                 << "': " << request.error().what();
        return;
    }
    const auto response = on_announce(*request, std::chrono::system_clock::now());
    ores::service::messaging::reply(nats_, msg, response);
}

void adapter_supervisor::heartbeat_message(const ores::nats::message& msg) {
    const auto adapter = domain::adapter_heartbeat_subject_adapter(msg.subject);
    if (!adapter) {
        ORES_LOG_SEV(lg(), warn) << "Dropping a heartbeat on '" << msg.subject
                                 << "': not a heartbeat subject of an adapter";
        return;
    }
    auto beat = ores::nats::default_wire_codec().decode<messaging::adapter_heartbeat>(msg.data);
    if (!beat) {
        ORES_LOG_SEV(lg(), warn) << "Failed to decode a heartbeat on '" << msg.subject
                                 << "': " << beat.error().what();
        return;
    }
    on_heartbeat(*adapter, beat->counter, std::chrono::system_clock::now());
}

bool adapter_supervisor::send_demand(const std::string& adapter_id) {
    const auto snap = current();
    const auto result = compute_demand(snap->catalogue, std::chrono::system_clock::now());
    for (const auto& refused : result.refused) {
        if (refused.adapter_id == adapter_id)
            ORES_LOG_SEV(lg(), warn)
                << "Party " << boost::uuids::to_string(refused.party_id) << " is routed to '"
                << adapter_id << "' with no right to its provider: " << refused.reason;
    }

    messaging::adapter_demand_request request;
    const auto found = result.by_adapter.find(adapter_id);
    if (found != result.by_adapter.end())
        request.ids = found->second;
    const auto served_now = result.served_by_adapter.contains(adapter_id) ?
                                result.served_by_adapter.at(adapter_id) :
                                std::set<served_id>{};
    {
        std::lock_guard lock(mu_);
        request.image = image_of(served_[adapter_id], served_now);
    }
    request.held_through = read_held_through(*snap, adapter_id, served_now);

    try {
        const auto bytes = ores::nats::default_wire_codec().encode(request);
        const auto reply = nats_.request_sync(domain::adapter_demand_subject(adapter_id),
                                              std::span<const std::byte>(bytes),
                                              {},
                                              std::chrono::seconds(2));
        auto response =
            ores::nats::default_wire_codec().decode<messaging::adapter_demand_response>(reply.data);
        if (!response) {
            ORES_LOG_SEV(lg(), warn) << "Failed to decode the demand reply of '" << adapter_id
                                     << "': " << response.error().what();
            return false;
        }
        registry_.demand_replied(adapter_id, request.ids.size(), *response);
        {
            std::lock_guard lock(mu_);
            served_[adapter_id] = served_after(served_now, response->rejected);
        }
        ORES_LOG_SEV(lg(), info) << "Adapter '" << adapter_id << "' accepted "
                                 << response->accepted.size() << " and rejected "
                                 << response->rejected.size() << " of " << request.ids.size()
                                 << " id(s)";
        // An adapter that is up, that routes name, and that is sent nothing is the
        // shape of the 2026-10-23 failure. Say it once, not once a minute.
        const auto routes = routes_for(adapter_id);
        bool warned_now = false;
        {
            std::lock_guard lock(mu_);
            if (request.ids.empty() && routes > 0)
                warned_now = no_demand_warned_.insert(adapter_id).second;
            else
                no_demand_warned_.erase(adapter_id);
        }
        if (warned_now)
            ORES_LOG_SEV(lg(), warn)
                << "Adapter '" << adapter_id << "' is up with " << routes
                << " route(s) naming it and no demand: no routed party's ids reached it";
        return true;
    } catch (const std::exception& e) {
        ORES_LOG_SEV(lg(), warn) << "Failed to send the demand to '" << adapter_id
                                 << "': " << e.what();
        return false;
    }
}

std::vector<messaging::held_id>
adapter_supervisor::read_held_through(const snapshot& snap,
                                      const std::string& adapter_id,
                                      const std::set<served_id>& demanded) const {
    // A fixing is stored once, under the system party, so where the store stops is where the
    // system party's series stop. Another party's demand holds nothing of its own to start after.
    std::set<served_id> served;
    const auto system_tenant = utility::uuid::tenant_id::system().to_string();
    for (const auto& s : demanded)
        if (s.tenant_id == system_tenant)
            served.insert(s);
    const auto feed = std::ranges::find(snap.catalogue.feeds, adapter_id, &domain::feed::name);
    if (feed == snap.catalogue.feeds.end() || served.empty())
        return {};
    const auto& provider = feed->publisher_code;

    std::map<boost::uuids::uuid, const domain::market_data_vendor_instrument*> instruments;
    for (const auto& instrument : snap.catalogue.instruments)
        if (instrument.provider_code == provider)
            instruments.emplace(instrument.id, &instrument);
    // Only a durable value has a history the store keeps, so the items are the indices: a
    // quote has no date an adapter could start after.
    const auto now = std::chrono::system_clock::now();
    std::map<std::tuple<std::string, std::string, std::string>, std::string> item_of;
    for (const auto& mapping : snap.catalogue.mappings) {
        if (mapping.effective_from > now || (mapping.effective_to && now >= *mapping.effective_to))
            continue;
        const auto instrument = instruments.find(mapping.vendor_instrument_id);
        if (instrument == instruments.end() ||
            !datum::oresmd_uri_codec::read_index(mapping.oresmd_uri))
            continue;
        item_of.insert_or_assign({instrument->second->id_scheme,
                                  instrument->second->external_id,
                                  instrument->second->field},
                                 mapping.oresmd_uri);
    }

    std::map<std::string, std::set<std::string>> items_by_tenant;
    for (const auto& s : served)
        if (const auto item = item_of.find({s.id_scheme, s.external_id, s.field});
            item != item_of.end())
            items_by_tenant[s.tenant_id].insert(item->second);

    std::map<held_key, std::chrono::year_month_day> held;
    for (const auto& [tenant, items] : items_by_tenant) {
        const auto tenant_id = utility::uuid::tenant_id::from_string(tenant);
        if (!tenant_id)
            continue;
        std::string lines;
        for (const auto& item : items) {
            if (!lines.empty())
                lines += '\n';
            lines += item;
        }
        try {
            const auto rows = database::query_builder::execute_parameterized_multi_column_query(
                ctx_.with_tenant(*tenant_id, "ores.marketdata.service"),
                held_through_sql,
                {provider, lines},
                lg(),
                "Reading where the stored fixings of '" + adapter_id + "' stop");
            for (const auto& row : rows) {
                if (row.size() < 3 || !row[0] || !row[1] || !row[2])
                    continue;
                held.insert_or_assign(
                    held_key{tenant, boost::uuids::string_generator{}(*row[0]), *row[1]},
                    platform::time::datetime::from_iso8601_date(*row[2]));
            }
        } catch (const std::exception& e) {
            // Without the dates the adapter reads its whole window, which the store skips: slow,
            // and never wrong.
            ORES_LOG_SEV(lg(), warn) << "Cannot read where the stored fixings of '" << adapter_id
                                     << "' stop for tenant " << tenant << ": " << e.what();
        }
    }
    return held_through(served, item_of, held);
}

void adapter_supervisor::check_feeds(std::chrono::system_clock::time_point now) {
    using namespace std::chrono;
    const auto snap = current();
    std::map<std::string, source_health> health;
    if (health_.source)
        health = health_.source();

    std::map<std::string, const domain::feed*> feed_of;
    for (const auto& feed : snap->catalogue.feeds)
        feed_of.emplace(feed.name, &feed);
    std::map<std::string, const domain::provider*> provider_of;
    for (const auto& provider : snap->catalogue.providers)
        provider_of.emplace(provider.code, &provider);

    std::vector<feed_state> states;
    for (const auto& adapter : registry_.status()) {
        const auto feed = feed_of.find(adapter.adapter_id);
        if (feed == feed_of.end())
            continue;
        std::optional<std::chrono::system_clock::time_point> newest;
        auto watching_since = health_.since;
        if (const auto found = health.find(adapter.adapter_id); found != health.end()) {
            if (found->second.last_tick_age_ms >= 0)
                newest = now - milliseconds(found->second.last_tick_age_ms);
            watching_since = now - milliseconds(found->second.watching_for_ms);
        }

        const auto silence = silence_of(feed->second->service, newest, watching_since, now);
        const auto provider = provider_of.find(adapter.provider_code);
        // A provider whose terms are not accepted is not read at all, so its silence is
        // the platform's own doing and not the publisher's.
        const bool terms_refused =
            provider != provider_of.end() && !ores::marketdata::terms::may_fetch(*provider->second);
        const auto accepted = static_cast<std::uint32_t>(adapter.accepted.size());
        const auto cause = cause_of(terms_refused, adapter.demanded_count, accepted, silence);

        feed_state state;
        state.source_name = adapter.adapter_id;
        state.provider_code = adapter.provider_code;
        state.service = feed->second->service;
        state.cause = cause;
        state.quiet_for = silence.quiet_for;
        state.allowed = silence.allowed;
        state.refused = adapter.demanded_count > accepted ? adapter.demanded_count - accepted : 0;
        states.push_back(std::move(state));
    }
    {
        std::lock_guard lock(health_.causes_mu);
        for (const auto& state : states)
            health_.causes.insert_or_assign(state.source_name, state.cause);
    }
    health_.notices.announce(states);
    // A tenant hears about its own feeds: the same states, read as the tenants that route to
    // each of them.
    if (health_.tenants)
        health_.notices.announce_tenants(tenant_states_of(states, health_.tenants()));
}

void adapter_supervisor::monitor_loop() {
    using namespace std::chrono;
    constexpr auto slice = milliseconds(200);
    constexpr auto health_interval = minutes(1);
    auto next_refresh = steady_clock::now() + refresh_interval;
    auto next_health = steady_clock::now() + health_interval;
    while (!stop_.load(std::memory_order_relaxed)) {
        std::this_thread::sleep_for(slice);

        for (const auto& id : registry_.expire(system_clock::now()))
            ORES_LOG_SEV(lg(), warn) << "Adapter '" << id << "' missed its heartbeat: stale";

        // Re-read the catalogue on a timer as well as on events, so a missed event
        // delays a demand set by one interval instead of losing it.
        if (refresh_requested_.exchange(false, std::memory_order_acq_rel) ||
            steady_clock::now() >= next_refresh) {
            next_refresh = steady_clock::now() + refresh_interval;
            try {
                refresh();
            } catch (const std::exception& e) {
                ORES_LOG_SEV(lg(), warn) << "Periodic catalogue refresh failed: " << e.what();
            }
        }

        if (steady_clock::now() >= next_health) {
            next_health = steady_clock::now() + health_interval;
            try {
                check_feeds(system_clock::now());
            } catch (const std::exception& e) {
                ORES_LOG_SEV(lg(), warn) << "The feed health check failed: " << e.what();
            }
        }

        std::vector<std::string> due;
        {
            const auto now = std::chrono::steady_clock::now();
            std::lock_guard lock(mu_);
            for (auto it = needs_demand_.begin(); it != needs_demand_.end();) {
                if (it->second <= now) {
                    due.push_back(it->first);
                    it = needs_demand_.erase(it);
                } else
                    ++it;
            }
        }
        for (const auto& id : due) {
            if (stop_.load(std::memory_order_relaxed))
                break;
            const auto state = registry_.state_of(id);
            if (!state || *state == adapter_state::stale || *state == adapter_state::rejected)
                continue;
            // A demand that did not arrive is sent again after a wait, because the adapter holds
            // none until it does.
            if (!send_demand(id))
                owe_demand(id, std::chrono::steady_clock::now() + demand_retry_delay);
        }
    }
}

}
