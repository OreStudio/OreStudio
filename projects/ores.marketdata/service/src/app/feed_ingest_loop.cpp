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
#include "ores.marketdata.service/app/feed_ingest_loop.hpp"
#include "ores.database/domain/context.hpp"
#include "ores.database/service/tenant_context.hpp"
#include "ores.marketdata.api/datum/oresmd_uri_codec.hpp"
#include "ores.marketdata.api/datum/series_stream.hpp"
#include "ores.marketdata.api/domain/adapter_subjects.hpp"
#include "ores.marketdata.api/domain/market_series.hpp"
#include "ores.marketdata.api/domain/tick_subjects.hpp"
#include "ores.marketdata.core/repository/feed_repository.hpp"
#include "ores.marketdata.core/repository/live_tenant_repository.hpp"
#include "ores.marketdata.core/repository/market_data_mapping_repository.hpp"
#include "ores.marketdata.core/repository/market_data_vendor_instrument_repository.hpp"
#include "ores.marketdata.core/repository/market_series_repository.hpp"
#include "ores.marketdata.core/repository/route_repository.hpp"
#include "ores.marketdata.core/repository/series_classification_rule_repository.hpp"
#include "ores.marketdata.core/repository/tick_coords_repository.hpp"
#include "ores.marketdata.service/app/batch_size.hpp"
#include "ores.marketdata.service/app/feed_health.hpp"
#include "ores.marketdata.service/app/live_tenants.hpp"
#include "ores.marketdata.service/app/tick_plan.hpp"
#include "ores.nats/domain/message.hpp"
#include "ores.nats/domain/wire_codec.hpp"
#include "ores.refdata.core/repository/currency_pair_convention_repository.hpp"
#include "ores.refdata.core/repository/currency_repository.hpp"
#include <boost/functional/hash.hpp>
#include <boost/uuid/random_generator.hpp>
#include <boost/uuid/uuid_io.hpp>
#include <algorithm>
#include <chrono>
#include <cstdint>
#include <format>
#include <optional>
#include <set>
#include <string_view>
#include <unordered_map>
#include <vector>

namespace ores::marketdata::service::app {

using namespace ores::logging;

/// One consumer of one accepted tick: the route it is stored under and the series it lands
/// in. A tick that has several consumers makes several items.
struct feed_ingest_loop::item {
    std::size_t tick_index = 0;
    const tick_plan* plan = nullptr;
    const tick_target* target = nullptr;
    boost::uuids::uuid series_id{};
    bool stored = false;
    /// The store did not answer, so the tick is republished and not stored.
    bool unavailable = false;
};

/// A batch between its two stages. The first stage fills it and the second reads it, so the
/// second can copy this batch while the first prepares the next. The items point into @c plans,
/// whose elements stay where they are when the batch is handed on, and the rows view the text of
/// the targets and of @c stream_text.
struct feed_ingest_loop::prepared_batch {
    std::vector<ores::marketdata::messaging::market_tick> ticks;
    std::vector<std::optional<tick_plan>> plans;
    std::vector<item> items;
    std::map<std::string, ores::database::context> tenant_ctxs;
    std::unordered_map<boost::uuids::uuid, std::string, boost::hash<boost::uuids::uuid>>
        stream_text;
    std::vector<tick_row> rows;
    /// Why the rows could not be prepared, or empty when they could.
    std::string failure;
    std::chrono::steady_clock::time_point started;
};

feed_ingest_loop::feed_ingest_loop(ores::nats::service::client& nats,
                                   const ores::database::context& ctx,
                                   std::shared_ptr<crm_ingest_bridge> crm_bridge,
                                   std::shared_ptr<tick_writer> tick_writer,
                                   bool pipelined)
    : nats_(nats)
    , ctx_(ctx)
    , crm_bridge_(crm_bridge)
    , tick_writer_(tick_writer)
    , pipelined_(pipelined)
    , handoff_(1)
    , announce_handoff_(1)
    , fixings_(std::make_unique<fixing_ingest>(ctx_, [this](const std::string& source) {
        std::lock_guard lock(mu_);
        const auto found = consumers_by_source_->by_source.find(source);
        if (found == consumers_by_source_->by_source.end())
            return std::vector<consumer>{};
        auto owners = fixing_owners(found->second.consumers);
        if (owners.empty() && !found->second.consumers.empty() &&
            ownerless_fixing_sources_.insert(source).second)
            ORES_LOG_SEV(lg(), warn) << "Fixings of '" << source << "' are not stored: a party "
                                     << "routes the source and the system party does not.";
        return owners;
    })) {}

feed_ingest_loop::~feed_ingest_loop() {
    // The callback of the subscription queues into queue_, which is destroyed before
    // tick_sub_. Stopping the subscription first leaves no callback to run after that.
    tick_sub_.reset();
    adapter_sub_.reset();
    // The fixings still queued are stored before the loop goes.
    fixings_.reset();
    drain_deadline_rep_.store(
        (std::chrono::steady_clock::now() + shutdown_drain).time_since_epoch().count(),
        std::memory_order_relaxed);
    stop_flag_.store(true, std::memory_order_relaxed);
    queue_.close();
    if (worker_.joinable())
        worker_.join();
    // The second stage finishes the batch it holds and the one that waits, and then stops.
    handoff_.close();
    if (commit_thread_.joinable())
        commit_thread_.join();
    announce_handoff_.close();
    if (announce_thread_.joinable())
        announce_thread_.join();
    if (status_thread_.joinable())
        status_thread_.join();
}

void feed_ingest_loop::start() {
    // subscribe() prefixes its subject for this environment, so the wildcards
    // stay relative here. subjects_below() returns the prefixed form a stream
    // filter needs, and passed to subscribe() it is prefixed twice and matches
    // no tick. The families come from the domain so that a test can prove a
    // publisher's subject is one of them.
    const auto ingested = domain::ingest_subject_wildcards();
    const auto& wildcard = ingested.producers;
    ORES_LOG_SEV(lg(), info) << "Starting feed ingest loop: subscribing to '" << wildcard << "'";
    watch_.since = std::chrono::system_clock::now();
    refresh();
    if (pipelined_) {
        announce_thread_ = std::thread(&feed_ingest_loop::announce_loop, this);
        commit_thread_ = std::thread(&feed_ingest_loop::commit_loop, this);
    }
    worker_ = std::thread(&feed_ingest_loop::worker_loop, this);
    tick_sub_ = nats_.subscribe(wildcard, [this](ores::nats::message msg) { on_tick(msg); });
    const auto& adapter_wildcard = ingested.adapters;
    ORES_LOG_SEV(lg(), info) << "Subscribing to the ticks of adapters on '" << adapter_wildcard
                             << "'";
    adapter_sub_ = nats_.subscribe(adapter_wildcard,
                                   [this](ores::nats::message msg) { on_adapter_tick(msg); });
    status_thread_ = std::thread(&feed_ingest_loop::status_loop, this);
}

std::shared_ptr<const tick_delivery>
feed_ingest_loop::consumers_snapshot::delivery_for(const std::string& source,
                                                   const named_datum& named) const {
    std::lock_guard lock(mu_);
    auto& by_uri = deliveries_[source];
    const auto found = by_uri.find(named.uri);
    if (found != by_uri.end())
        return found->second;
    auto delivery = make_delivery(by_source.at(source), named);
    if (built_ < named_cache_limit) {
        by_uri.emplace(named.uri, delivery);
        ++built_;
    }
    return delivery;
}

namespace {

/// The consumer a route makes of its party: the tick of the source that the route names is
/// stored for the party under the provider of the route.
consumer consumer_of(const domain::route& route, const std::string& source_name) {
    consumer c;
    c.id = route.id;
    c.tenant_id = route.tenant_id;
    c.party_id = route.party_id;
    c.source_name = source_name;
    c.provider_code = route.publisher_code;
    c.feed_id = route.feed_id;
    return c;
}

}

void feed_ingest_loop::refresh() {
    auto wanted = std::make_shared<consumers_snapshot>();

    // The catalogue belongs to the system tenant, and the routes to each party. A route makes
    // its party a consumer of the source it names. The tick store no longer reads the routes: a
    // tick is written once for its source. The routes say whom to deliver the source's ticks to,
    // and the meter and the stats count deliveries.
    const auto system_ctx = ores::database::service::tenant_context::with_system_tenant(ctx_);
    auto sources = repository::feed_repository{}.read_latest(system_ctx);
    auto instruments =
        repository::market_data_vendor_instrument_repository{}.read_latest(system_ctx);
    auto mappings = repository::market_data_mapping_repository{}.read_latest(system_ctx);
    // An inverted rate is turned to the item's pair under the conventions the reference data
    // holds: the pair states the places a rate carries, and the currency states its rounding
    // type and the places its amounts use. The reference data is read here, where the tenant is,
    // and not in the adapter, which holds none.
    rate_conventions conventions;
    for (auto& currency : ores::refdata::repository::currency_repository{}.read_latest(system_ctx))
        conventions.rounding_types.insert_or_assign(currency.iso_code, currency.rounding_type);
    for (auto& pair :
         ores::refdata::repository::currency_pair_convention_repository{}.read_latest(system_ctx))
        conventions.pair_places.insert_or_assign(pair.pair_code, pair.decimal_places);
    auto routes = repository::route_repository{}.read_latest_all_tenants(ctx_);
    keep_live_tenants(routes, repository::live_tenant_repository{}.read(ctx_));
    // Every feed of the catalogue is a source, routed or not: the system tenant watches every
    // feed, so a feed that no route names still publishes its ticks, and stores none.
    for (const auto& source : sources)
        wanted->by_source[source.name] = source_feed{.provider_code = source.publisher_code,
                                                     .service = source.service,
                                                     .feed_id = source.id,
                                                     .consumers = {}};
    std::size_t routed = 0;
    for (const auto& route : routes) {
        const auto source = std::ranges::find(sources, route.feed_id, &domain::feed::id);
        if (source == sources.end())
            continue;
        wanted->by_source[source->name].consumers.push_back(consumer_of(route, source->name));
        ++routed;
    }
    auto translator = std::make_shared<adapter_tick_translator>(
        std::move(sources), std::move(instruments), std::move(mappings), std::move(conventions));

    std::lock_guard lock(mu_);
    consumers_by_source_ = wanted;
    // A feed is judged from when the platform first expected it to produce, which is when its
    // first route named it, and not from the loop's start: a feed the catalogue adds later, or one
    // that gains its first reader later, would otherwise be reported silent the moment it appears.
    const auto now = std::chrono::system_clock::now();
    for (const auto& [name, feed] : consumers_by_source_->by_source)
        if (!feed.consumers.empty())
            watch_.first_seen.try_emplace(name, now);
    // A feed the catalogue no longer routes is forgotten, so one that returns is judged afresh
    // rather than from a sighting that no longer means anything.
    std::erase_if(watch_.first_seen, [&](const auto& seen) {
        return !consumers_by_source_->by_source.contains(seen.first);
    });
    std::erase_if(watch_.silent_reported, [&](const auto& name) {
        return !consumers_by_source_->by_source.contains(name);
    });
    translator_ = std::move(translator);
    watch_.drops_reported.clear();
    series_ids_.clear();
    unknown_warned_.clear();
    unnameable_warned_.clear();
    bad_value_warned_.clear();
    classifiers_.clear();

    // A stats entry per consumer, so a route that never ticks still shows in INGEST STATUS.
    std::map<consumer_key, std::shared_ptr<feed_stats>> kept;
    for (const auto& [source_name, source] : consumers_by_source_->by_source) {
        for (const auto& c : source.consumers) {
            const consumer_key key{
                c.source_name, c.tenant_id.to_string(), boost::uuids::to_string(c.party_id)};
            const auto it = stats_.find(key);
            kept[key] = it != stats_.end() ? it->second : std::make_shared<feed_stats>();
        }
    }
    stats_ = std::move(kept);

    ORES_LOG_SEV(lg(), info) << "Feed ingest loop: " << consumers_by_source_->by_source.size()
                             << " source(s), " << routed << " route(s), "
                             << translator_->source_count() << " catalogue source(s)";
}

std::shared_ptr<adapter_tick_translator> feed_ingest_loop::translator() const {
    std::lock_guard lock(mu_);
    return translator_;
}

std::optional<adapter_tick_drop>
feed_ingest_loop::accept_adapter_tick(std::string_view adapter_id,
                                      const ores::marketdata::messaging::adapter_tick& tick) {
    const auto current = translator();
    auto translated = current->translate(adapter_id, tick, std::chrono::system_clock::now());
    if (!translated) {
        const auto reason = translated.error();
        const auto key = std::string(adapter_id) + ":" + std::string(to_string(reason));
        bool first = false;
        {
            std::lock_guard lock(mu_);
            first = watch_.drops_reported.insert(key).second;
        }
        if (first)
            ORES_LOG_SEV(lg(), warn)
                << "Dropping ticks of adapter '" << adapter_id << "': " << to_string(reason)
                << " (first: " << tick.external_id << " " << tick.field << ")";
        return reason;
    }
    if (translated->kind == tick_class::fixing)
        fixings_->push({.index_uri = std::move(translated->tick.oresmd_uri),
                        .date = std::chrono::year_month_day{std::chrono::floor<std::chrono::days>(
                            translated->tick.observation_time)},
                        .value = std::move(translated->tick.value),
                        .source = std::move(translated->tick.source)});
    else
        queue_.push(std::move(translated->tick));
    {
        std::lock_guard lock(mu_);
        auto& arrivals = arrivals_[std::string(adapter_id)];
        arrivals.last_arrival = std::chrono::steady_clock::now();
        const auto minute = std::chrono::duration_cast<std::chrono::minutes>(
                                std::chrono::system_clock::now().time_since_epoch())
                                .count();
        if (arrivals.minute_bucket != minute) {
            arrivals.minute_bucket = minute;
            arrivals.minute_count = 0;
        }
        ++arrivals.minute_count;
    }
    return std::nullopt;
}

std::map<std::string, feed_ingest_loop::adapter_health> feed_ingest_loop::health() const {
    using namespace std::chrono;
    std::lock_guard lock(mu_);
    const auto now = steady_clock::now();
    const auto minute = duration_cast<minutes>(system_clock::now().time_since_epoch()).count();
    const auto wall = system_clock::now();
    std::map<std::string, adapter_health> out;
    for (const auto& [adapter, arrivals] : arrivals_) {
        adapter_health h;
        h.ticks_last_minute = arrivals.minute_bucket == minute ? arrivals.minute_count : 0;
        if (arrivals.last_arrival != steady_clock::time_point{})
            h.last_tick_age_ms = duration_cast<milliseconds>(now - arrivals.last_arrival).count();
        // An adapter id is the name of its source, so the sighting the status line judges from
        // is the one this reader judges from.
        const auto seen = watch_.first_seen.find(adapter);
        const auto watching_since = seen == watch_.first_seen.end() ? watch_.since : seen->second;
        h.watching_for_ms = duration_cast<milliseconds>(wall - watching_since).count();
        out.emplace(adapter, h);
    }
    return out;
}

std::map<std::string, std::map<std::string, std::uint32_t>>
feed_ingest_loop::tenant_consumers() const {
    std::lock_guard lock(mu_);
    std::map<std::string, std::map<std::string, std::uint32_t>> out;
    for (const auto& [source_name, source] : consumers_by_source_->by_source) {
        for (const auto& consumer : source.consumers) {
            auto& sources = out[consumer.tenant_id.to_string()];
            ++sources[source_name];
        }
    }
    return out;
}

feed_ingest_loop::ingest_counts feed_ingest_loop::counts() const {
    ingest_counts out;
    out.stale_dropped = stale_dropped_.load(std::memory_order_relaxed);
    out.late_unpublished = late_unpublished_.load(std::memory_order_relaxed);
    out.store_unavailable = store_unavailable_.load(std::memory_order_relaxed);
    out.shutdown_dropped = shutdown_dropped_.load(std::memory_order_relaxed);
    out.ticks_stored = ticks_stored_.load(std::memory_order_relaxed);
    out.batches = batches_.load(std::memory_order_relaxed);
    return out;
}

std::size_t feed_ingest_loop::queued() const {
    return queue_.size();
}

void feed_ingest_loop::on_adapter_tick(const ores::nats::message& msg) {
    // The subject carries the environment prefix in front of the ingress base.
    const auto base = std::string(domain::adapter_ingress_subject_base) + ".";
    const auto at = msg.subject.find(base);
    const auto parts =
        at == std::string::npos ?
            std::nullopt :
            domain::adapter_ingress_subject_parts(std::string_view(msg.subject).substr(at));
    if (!parts) {
        ORES_LOG_SEV(lg(), warn) << "Dropping a tick on '" << msg.subject
                                 << "': not an ingress subject of an adapter";
        return;
    }
    auto tick = ores::nats::default_wire_codec().decode<ores::marketdata::messaging::adapter_tick>(
        msg.data);
    if (!tick) {
        ORES_LOG_SEV(lg(), warn) << "Failed to decode adapter_tick on '" << msg.subject
                                 << "': " << tick.error().what();
        return;
    }
    accept_adapter_tick(parts->adapter_id, *tick);
}

void feed_ingest_loop::on_tick(const ores::nats::message& msg) {
    auto tick =
        ores::nats::default_wire_codec().decode<ores::marketdata::messaging::market_tick>(msg.data);
    if (!tick) {
        ORES_LOG_SEV(lg(), warn) << "Failed to decode market_tick on '" << msg.subject
                                 << "': " << tick.error().what();
        return;
    }

    queue_.push(std::move(*tick));
}

void feed_ingest_loop::worker_loop() {
    std::vector<ores::marketdata::messaging::market_tick> batch;
    auto last_stale_log = std::chrono::steady_clock::time_point::min();
    std::size_t limit = initial_batch_ticks;
    for (;;) {
        batch.clear();
        const auto taken = queue_.take_all(batch, limit, std::chrono::milliseconds(200));
        const bool stopping = stop_flag_.load(std::memory_order_relaxed);
        if (taken == 0) {
            if (stopping)
                break;
            continue;
        }
        if (stopping && std::chrono::steady_clock::now().time_since_epoch().count() >
                            drain_deadline_rep_.load(std::memory_order_relaxed)) {
            const auto lost = taken + queue_.size();
            shutdown_dropped_.fetch_add(lost, std::memory_order_relaxed);
            ORES_LOG_SEV(lg(), warn)
                << "The ingest stopped with " << lost << " queued tick(s) that it did not store";
            break;
        }

        // A tick that has aged out is dropped and not worked through, so the worker
        // that has fallen behind reaches the newest ticks at once.
        const auto ages = translator();
        const auto stale = erase_stale(batch, std::chrono::system_clock::now(), [&](const auto& t) {
            return ages->max_quote_age(t.source);
        });
        if (stale > 0) {
            stale_dropped_.fetch_add(stale, std::memory_order_relaxed);
            const auto now = std::chrono::steady_clock::now();
            if (now - last_stale_log > std::chrono::seconds(10)) {
                last_stale_log = now;
                ORES_LOG_SEV(lg(), warn)
                    << "Dropped " << stale
                    << " tick(s) older than the age limit of their source: the ingest is behind "
                       "the feeds";
            }
        }
        if (batch.empty())
            continue;

        const auto count = batch.size();
        try {
            const auto started = std::chrono::steady_clock::now();
            // With nothing in the stages, a small batch keeps its order and skips the handoffs.
            const bool quiet =
                count <= inline_batch_ticks && in_flight_.load(std::memory_order_acquire) == 0;
            if (pipelined_ && !quiet) {
                auto prepared = prepare(std::move(batch), nullptr);
                in_flight_.fetch_add(1, std::memory_order_relaxed);
                if (!handoff_.push(std::move(prepared))) {
                    in_flight_.fetch_sub(1, std::memory_order_release);
                    shutdown_dropped_.fetch_add(count, std::memory_order_relaxed);
                }
            } else
                process(std::move(batch), nullptr);
            // Size the next batch from the time of one turn, so that it takes about
            // target_batch_ms. A batch that goes through the stages waits in the push while the
            // stage ahead runs, so its turn is as long as the slower stage. A batch that the
            // worker works through itself takes the time of all three stages. A slow store gets
            // smaller batches and a tick waits less.
            limit = next_batch_ticks(count,
                                     std::chrono::duration_cast<std::chrono::milliseconds>(
                                         std::chrono::steady_clock::now() - started)
                                         .count(),
                                     target_batch_ms,
                                     min_batch_ticks,
                                     batch_limit);
        } catch (const std::exception& e) {
            ORES_LOG_SEV(lg(), error)
                << "Failed to prepare a batch of " << count << " tick(s): " << e.what();
        }
    }
}

std::optional<tick_drop>
feed_ingest_loop::handle_tick(const ores::marketdata::messaging::market_tick& tick) {
    return handle_batch({tick}).front();
}

std::vector<std::optional<tick_drop>>
feed_ingest_loop::handle_batch(const std::vector<ores::marketdata::messaging::market_tick>& ticks) {
    std::vector<std::optional<tick_drop>> outcomes(ticks.size());
    process(ticks, &outcomes);
    return outcomes;
}

void feed_ingest_loop::warn_dropped(const ores::marketdata::messaging::market_tick& tick,
                                    tick_drop reason) {
    std::lock_guard lock(mu_);
    switch (reason) {
        case tick_drop::unknown_source:
            if (unknown_warned_.insert(tick.source).second)
                ORES_LOG_SEV(lg(), warn) << "Dropping ticks for unknown source '" << tick.source
                                         << "': the catalogue names no feed for it";
            break;
        case tick_drop::unnameable_datum:
            if (unnameable_warned_.insert(tick.oresmd_uri).second)
                ORES_LOG_SEV(lg(), warn)
                    << "Dropping ticks for '" << tick.oresmd_uri << "': it names no ORE datum";
            break;
        case tick_drop::not_a_number:
            if (bad_value_warned_.insert(tick.source).second)
                ORES_LOG_SEV(lg(), warn) << "Dropping ticks from source '" << tick.source
                                         << "': value '" << tick.value << "' is not a number";
            break;
    }
}

std::unique_ptr<feed_ingest_loop::prepared_batch>
feed_ingest_loop::prepare(std::vector<ores::marketdata::messaging::market_tick> received,
                          std::vector<std::optional<tick_drop>>* outcomes) {
    auto batch = std::make_unique<prepared_batch>();
    batch->started = std::chrono::steady_clock::now();
    batch->ticks = std::move(received);
    const auto& ticks = batch->ticks;

    std::shared_ptr<const consumers_snapshot> consumers;
    {
        std::lock_guard lock(mu_);
        consumers = consumers_by_source_;
    }

    // Plan every tick against one snapshot of the sources.
    batch->plans.resize(ticks.size());
    for (std::size_t i = 0; i < ticks.size(); ++i) {
        const auto found = consumers->by_source.find(ticks[i].source);
        const source_feed* source = found != consumers->by_source.end() ? &found->second : nullptr;
        // The URI is read only for a known source, as plan_tick does, and once for each
        // distinct URI.
        std::shared_ptr<const named_datum> named;
        std::shared_ptr<const tick_delivery> delivery;
        if (source) {
            auto read = name_of(ticks[i].oresmd_uri);
            if (!read) {
                warn_dropped(ticks[i], read.error());
                if (outcomes)
                    (*outcomes)[i] = read.error();
                continue;
            }
            named = std::move(*read);
            delivery = consumers->delivery_for(ticks[i].source, *named);
        }
        auto plan = plan_tick(ticks[i], source, std::move(named), std::move(delivery));
        if (!plan) {
            warn_dropped(ticks[i], plan.error());
            if (outcomes)
                (*outcomes)[i] = plan.error();
            continue;
        }
        batch->plans[i] = std::move(*plan);
    }

    // Resolve the series of every consumer, which is the metadata the party's history read
    // starts from. The tenant context is made once for each tenant, and the series is read once
    // for each series, so a batch pays neither for each tick. The tick store does not use the
    // series: it writes one row for each stream.
    boost::uuids::random_generator uuid_gen;
    auto& tenant_ctxs = batch->tenant_ctxs;
    auto& items = batch->items;
    for (std::size_t i = 0; i < ticks.size(); ++i) {
        if (!batch->plans[i])
            continue;
        for (const auto& target : batch->plans[i]->delivery->targets) {
            const auto& b = target.owner;
            auto ctx_it = tenant_ctxs.find(target.tenant_text);
            if (ctx_it == tenant_ctxs.end())
                ctx_it = tenant_ctxs
                             .emplace(target.tenant_text,
                                      ctx_.with_tenant(b.tenant_id, "ores.marketdata.service"))
                             .first;
            item it;
            it.tick_index = i;
            it.plan = &*batch->plans[i];
            it.target = &target;
            try {
                it.series_id = series_id_for(ctx_it->second, b, *batch->plans[i]->named, uuid_gen);
            } catch (const std::exception& e) {
                ORES_LOG_SEV(lg(), error)
                    << "Failed to prepare the tick for " << ticks[i].oresmd_uri << " from source '"
                    << ticks[i].source << "': " << e.what();
                continue;
            }
            items.push_back(std::move(it));
        }
    }

    prepare_rows(*batch);
    return batch;
}

void feed_ingest_loop::process(std::vector<ores::marketdata::messaging::market_tick> ticks,
                               std::vector<std::optional<tick_drop>>* outcomes) {
    const auto batch = prepare(std::move(ticks), outcomes);
    complete(*batch);
}

void feed_ingest_loop::commit_loop() {
    while (auto batch = handoff_.pop()) {
        try {
            commit(**batch);
        } catch (const std::exception& e) {
            ORES_LOG_SEV(lg(), error) << "Failed to copy a batch of " << (*batch)->ticks.size()
                                      << " tick(s): " << e.what();
            // The ticks are still republished, as when the store does not answer.
            for (auto& it : (*batch)->items) {
                it.stored = false;
                if (!it.unavailable) {
                    it.unavailable = true;
                    store_unavailable_.fetch_add(1, std::memory_order_relaxed);
                }
            }
        }
        const auto count = (*batch)->ticks.size();
        if (!announce_handoff_.push(std::move(*batch))) {
            in_flight_.fetch_sub(1, std::memory_order_release);
            shutdown_dropped_.fetch_add(count, std::memory_order_relaxed);
        }
    }
}

void feed_ingest_loop::announce_loop() {
    while (auto batch = announce_handoff_.pop()) {
        try {
            announce(**batch);
        } catch (const std::exception& e) {
            ORES_LOG_SEV(lg(), error) << "Failed to announce a batch of " << (*batch)->ticks.size()
                                      << " tick(s): " << e.what();
        }
        in_flight_.fetch_sub(1, std::memory_order_release);
    }
}

void feed_ingest_loop::complete(prepared_batch& batch) {
    commit(batch);
    announce(batch);
}

void feed_ingest_loop::commit(prepared_batch& batch) {
    // A store that failed lately is left alone for a wait, and its ticks are republished
    // without a store.
    write_rows(batch);
    for (const auto& it : batch.items)
        if (it.unavailable)
            store_unavailable_.fetch_add(1, std::memory_order_relaxed);
}

void feed_ingest_loop::announce(prepared_batch& batch) {
    const auto& ticks = batch.ticks;
    const auto& items = batch.items;

    // After the commit, or without it when the store did not answer: stats, the CRM
    // bridge, and the publish.
    const auto now = std::chrono::system_clock::now();
    const auto ages = translator();

    // The counters of each consumer, found once for each target and not for each tick.
    std::unordered_map<const tick_target*, std::shared_ptr<feed_stats>> stats_of;
    {
        std::lock_guard lock(mu_);
        for (const auto& it : items) {
            if ((!it.stored && !it.unavailable) || stats_of.contains(it.target))
                continue;
            const auto& c = it.target->owner;
            auto& st =
                stats_[consumer_key{c.source_name, it.target->tenant_text, it.target->party_text}];
            if (!st)
                st = std::make_shared<feed_stats>();
            stats_of.emplace(it.target, st);
        }
    }

    const auto publish_on_feed = [this](const std::string& subject,
                                        const std::vector<std::byte>& payload) {
        try {
            nats_.publish(subject, payload);
            return true;
        } catch (const std::exception& e) {
            ORES_LOG_SEV(lg(), warn)
                << "Failed to publish a tick on '" << subject << "': " << e.what();
            return false;
        }
    };

    // A tick is published on its feed's subject once, whatever the number of its targets, and
    // every route of the tick reads what became of that one publish.
    enum class feed_publish : std::uint8_t { pending, sent, failed, late };
    std::vector<feed_publish> on_feed(ticks.size(), feed_publish::pending);
    // The deliveries of this batch, by consumer and item. The views point into the ticks of the
    // batch, which outlive this function.
    std::map<std::pair<const tick_target*, std::string_view>, std::int64_t> delivered;
    for (const auto& it : items) {
        if (!it.stored && !it.unavailable)
            continue;
        const auto& tick = ticks[it.tick_index];
        const auto& c = it.target->owner;

        auto& st = stats_of.at(it.target);
        const auto prev_count = st->tick_count.fetch_add(1, std::memory_order_relaxed);
        st->last_tick_rep.store(now.time_since_epoch().count(), std::memory_order_relaxed);
        st->last_lag_ms.store(
            std::chrono::duration_cast<std::chrono::milliseconds>(now - tick.observation_time)
                .count(),
            std::memory_order_relaxed);

        if (prev_count == 0)
            ORES_LOG_SEV(lg(), info)
                << "INGEST FIRST TICK: source='" << c.source_name << "' datum='" << tick.oresmd_uri
                << "' subject='" << it.plan->delivery->feed_subject << "' value=" << tick.value;

        auto& published = on_feed[it.tick_index];
        if (published == feed_publish::pending) {
            // The live path never carries a tick that has aged out while its batch was
            // written. The tick stays in the store as history.
            if (now - tick.observation_time > ages->max_quote_age(tick.source)) {
                late_unpublished_.fetch_add(1, std::memory_order_relaxed);
                published = feed_publish::late;
            } else {
                published = publish_on_feed(it.plan->delivery->feed_subject,
                                            ores::nats::default_wire_codec().encode(tick)) ?
                                feed_publish::sent :
                                feed_publish::failed;
            }
        }
        if (published == feed_publish::late)
            continue;

        // Currency driver pairs are FX-shaped, so only an FX spot rate is a
        // candidate driver update. The bridge offers it tenant-wide.
        if (crm_bridge_ && it.plan->named->datum.type() == datum::instrument_type::fx_spot)
            crm_bridge_->update(it.target->tenant_text,
                                *it.plan->named->datum.get<datum::field::unit_ccy>(),
                                *it.plan->named->datum.get<datum::field::ccy>(),
                                it.plan->value,
                                tick.observation_time);

        // The bill counts what each route was entitled to receive, which is the tick its feed
        // carried, so each route of a tick that went out counts one delivery.
        if (meter_ && published == feed_publish::sent)
            ++delivered[{it.target, tick.oresmd_uri}];
    }

    // A tick of a feed that no route names has no target, so it has no item above. It is not
    // stored and not metered, and goes out on its feed alone.
    for (std::size_t i = 0; i < ticks.size(); ++i) {
        const auto& plan = batch.plans[i];
        if (!plan || !plan->delivery->targets.empty())
            continue;
        const auto& tick = ticks[i];
        if (now - tick.observation_time > ages->max_quote_age(tick.source)) {
            late_unpublished_.fetch_add(1, std::memory_order_relaxed);
            continue;
        }
        publish_on_feed(plan->delivery->feed_subject,
                        ores::nats::default_wire_codec().encode(tick));
    }

    if (meter_ && !delivered.empty()) {
        const auto period = delivery_meter::hour_of(now);
        std::vector<delivery_entry> counts;
        counts.reserve(delivered.size());
        for (const auto& [at, count] : delivered) {
            const auto& c = at.first->owner;
            counts.push_back({delivery_key{c.tenant_id,
                                           c.party_id,
                                           c.provider_code,
                                           c.feed_id,
                                           std::string(at.second),
                                           period},
                              count});
        }
        meter_->add_many(counts);
    }

    batches_.fetch_add(1, std::memory_order_relaxed);
    last_batch_ticks_.store(ticks.size(), std::memory_order_relaxed);
    last_batch_ms_.store(std::chrono::duration_cast<std::chrono::milliseconds>(
                             std::chrono::steady_clock::now() - batch.started)
                             .count(),
                         std::memory_order_relaxed);
}

namespace {

/// The key of a row of the tick table: two ticks of one coordinate of one stream at one time
/// are one row. Every consumer of a source gives a tick the same stream, so the key collapses
/// the consumers' copies into the one row the source's tick gets.
struct row_key {
    boost::uuids::uuid stream;
    std::int16_t coord;
    std::int64_t ts;
    bool operator==(const row_key&) const = default;
};

struct row_key_hash {
    std::size_t operator()(const row_key& k) const {
        std::size_t h = boost::hash<boost::uuids::uuid>{}(k.stream);
        boost::hash_combine(h, k.coord);
        boost::hash_combine(h, k.ts);
        return h;
    }
};

}

void feed_ingest_loop::prepare_rows(prepared_batch& batch) {
    const auto& ticks = batch.ticks;
    auto& items = batch.items;
    if (items.empty())
        return;

    // The stream of a tick is the provider and the series URI of the datum, and it is shared by
    // every consumer of the source. The number of the datum within the stream is what the table
    // stores in place of the URI, and the loop assigns the numbers it does not know yet for the
    // whole batch in a few statements, whatever the number of consumers. The dictionary names
    // no tenant and no party, so the loop writes it as itself and not under a tenant.
    std::vector<boost::uuids::uuid> streams(items.size());
    std::vector<std::int16_t> coord_of(items.size(), 0);
    std::vector<bool> numbered(items.size(), false);
    std::vector<repository::tick_datum> unknown;
    const auto cached_number = [&](const boost::uuids::uuid& stream,
                                   const std::string& uri) -> std::optional<std::int16_t> {
        const auto found = coords_.find(uri);
        if (found == coords_.end())
            return std::nullopt;
        for (const auto& [id, number] : found->second)
            if (id == stream)
                return number;
        return std::nullopt;
    };
    {
        std::lock_guard lock(mu_);
        std::set<std::pair<boost::uuids::uuid, std::string>> queued;
        for (std::size_t i = 0; i < items.size(); ++i) {
            const auto& it = items[i];
            const auto& uri = ticks[it.tick_index].oresmd_uri;
            streams[i] =
                datum::stream_id(it.target->owner.provider_code, it.plan->named->series_uri);
            if (const auto number = cached_number(streams[i], uri)) {
                coord_of[i] = *number;
                numbered[i] = true;
            } else if (queued.insert({streams[i], uri}).second) {
                unknown.push_back({streams[i], uri});
            }
        }
    }
    if (!unknown.empty()) {
        try {
            const auto numbers = repository::tick_coords_repository{}.resolve_all(ctx_, unknown);
            std::lock_guard lock(mu_);
            for (std::size_t j = 0; j < numbers.size(); ++j)
                coords_[unknown[j].oresmd_uri].emplace_back(unknown[j].stream_id, numbers[j]);
        } catch (const std::exception& e) {
            batch.failure = e.what();
            return;
        }
    }

    // A tick of the same coordinate and time as an earlier one in the batch replaces it, so a
    // reader finds one row for each. The rows view the text of the targets, and of the stream
    // ids written here once for each stream.
    {
        std::lock_guard lock(mu_);
        for (std::size_t i = 0; i < items.size(); ++i)
            if (!numbered[i])
                coord_of[i] = *cached_number(streams[i], ticks[items[i].tick_index].oresmd_uri);
    }
    batch.rows.reserve(items.size());
    std::unordered_map<row_key, std::size_t, row_key_hash> row_at;
    row_at.reserve(items.size());
    for (std::size_t i = 0; i < items.size(); ++i) {
        const auto& it = items[i];
        const auto& tick = ticks[it.tick_index];
        auto& text = batch.stream_text[streams[i]];
        if (text.empty())
            text = boost::uuids::to_string(streams[i]);
        tick_row row;
        row.stream_id = text;
        row.feed_id = it.target->source_text;
        row.ts = tick.observation_time;
        row.coord = coord_of[i];
        row.value = it.plan->value;
        const auto at = row_at.try_emplace(
            row_key{streams[i], coord_of[i], row.ts.time_since_epoch().count()}, batch.rows.size());
        if (at.second)
            batch.rows.push_back(row);
        else
            batch.rows[at.first->second] = row;
    }
}

void feed_ingest_loop::write_rows(prepared_batch& batch) {
    auto& items = batch.items;
    if (items.empty())
        return;

    bool store_open = false;
    {
        std::lock_guard lock(mu_);
        store_open = tick_writer_ && store_backoff_.may_try(std::chrono::steady_clock::now());
    }
    if (!store_open) {
        for (auto& it : items)
            it.unavailable = true;
        return;
    }

    std::string failure = batch.failure;
    if (failure.empty()) {
        try {
            tick_writer_->write(batch.rows);
        } catch (const std::exception& e) {
            failure = e.what();
        }
    }

    std::lock_guard lock(mu_);
    if (failure.empty()) {
        for (auto& it : items)
            it.stored = true;
        ticks_stored_.fetch_add(batch.rows.size(), std::memory_order_relaxed);
        if (store_backoff_.note_success())
            ORES_LOG_SEV(lg(), info) << "The store answers again";
        return;
    }
    for (auto& it : items)
        it.unavailable = true;
    if (store_backoff_.note_failure(std::chrono::steady_clock::now()))
        ORES_LOG_SEV(lg(), error) << "The store does not answer, so ticks are republished and "
                                     "not stored: "
                                  << failure;
}

std::shared_ptr<const core::series_classifier>
feed_ingest_loop::classifier_for(const ores::database::context& tenant_ctx) {
    const auto tenant = tenant_ctx.tenant_id().to_string();
    {
        std::lock_guard lock(mu_);
        const auto it = classifiers_.find(tenant);
        if (it != classifiers_.end())
            return it->second;
    }
    auto classifier = std::make_shared<const core::series_classifier>(
        repository::series_classification_rule_repository{}.read_latest(tenant_ctx));
    std::lock_guard lock(mu_);
    return classifiers_.try_emplace(tenant, std::move(classifier)).first->second;
}

std::expected<std::shared_ptr<const named_datum>, tick_drop>
feed_ingest_loop::name_of(const std::string& uri) {
    {
        std::lock_guard lock(mu_);
        const auto found = named_.find(uri);
        if (found != named_.end())
            return found->second;
    }
    auto read = name_datum(uri);
    if (!read)
        return read;
    std::lock_guard lock(mu_);
    if (named_.size() < named_cache_limit)
        named_.emplace(uri, *read);
    return read;
}

boost::uuids::uuid feed_ingest_loop::series_id_for(const ores::database::context& tenant_ctx,
                                                   const consumer& owner,
                                                   const named_datum& named,
                                                   boost::uuids::random_generator& uuid_gen) {
    const auto& series_uri = named.series_uri;
    const auto find_cached = [&]() -> std::optional<boost::uuids::uuid> {
        const auto found = series_ids_.find(series_uri);
        if (found == series_ids_.end())
            return std::nullopt;
        for (const auto& entry : found->second)
            if (entry.tenant_id == owner.tenant_id.to_uuid() && entry.party_id == owner.party_id &&
                entry.provider_code == owner.provider_code)
                return entry.id;
        return std::nullopt;
    };
    {
        std::lock_guard lock(mu_);
        if (const auto cached = find_cached())
            return *cached;
    }
    const auto party = boost::uuids::to_string(owner.party_id);

    repository::market_series_repository series_repo;
    auto existing =
        series_repo.read_latest_by_key(tenant_ctx, series_uri, owner.provider_code, party);
    if (existing.empty()) {
        const auto cl =
            classifier_for(tenant_ctx)->classify(core::classification_key_of(named.datum));
        ORES_LOG_SEV(lg(), info) << "Creating market series " << series_uri;

        auto series =
            create_feed_series(tenant_ctx,
                               owner,
                               uuid_gen(),
                               series_uri,
                               cl,
                               ctx_.service_account(),
                               derivation_of(tenant_ctx, series_uri, owner.provider_code));
        existing.push_back(std::move(series));
    }

    const auto id = existing.front().id;
    std::lock_guard lock(mu_);
    series_ids_[series_uri].push_back(
        {owner.tenant_id.to_uuid(), owner.party_id, owner.provider_code, id});
    return id;
}

void feed_ingest_loop::status_loop() {
    using namespace std::chrono;
    constexpr auto slice = milliseconds(200);
    auto next = steady_clock::now() + status_interval_;
    while (!stop_flag_.load(std::memory_order_relaxed)) {
        std::this_thread::sleep_for(slice);
        if (steady_clock::now() >= next) {
            // The router, the sources and the mapping change under the loop; a timer
            // refresh keeps a missed event from freezing the path.
            try {
                refresh();
            } catch (const std::exception& e) {
                ORES_LOG_SEV(lg(), warn) << "Periodic refresh failed: " << e.what();
            }
            log_status();
            next = steady_clock::now() + status_interval_;
        }
    }
}

void feed_ingest_loop::log_status() {
    using namespace std::chrono;
    std::lock_guard lock(mu_);
    ORES_LOG_SEV(lg(), info)
        << "INGEST STATUS: queue=" << queue_.size() << " dropped=" << queue_.dropped()
        << " stale=" << stale_dropped_.load(std::memory_order_relaxed)
        << " late_unpublished=" << late_unpublished_.load(std::memory_order_relaxed)
        << " store_unavailable=" << store_unavailable_.load(std::memory_order_relaxed)
        << " ticks_stored=" << ticks_stored_.load(std::memory_order_relaxed)
        << " batches=" << batches_.load(std::memory_order_relaxed)
        << " last_batch_ticks=" << last_batch_ticks_.load(std::memory_order_relaxed)
        << " last_batch_ms=" << last_batch_ms_.load(std::memory_order_relaxed)
        << " fixings_stored=" << fixings_->stored() << " fixings_failed=" << fixings_->failed()
        << " fixings_rejected=" << fixings_->rejected()
        << " fixings_pending=" << fixings_->pending();
    if (stats_.empty()) {
        ORES_LOG_SEV(lg(), info) << "INGEST STATUS: no active subscriptions";
        return;
    }
    const auto now = system_clock::now();
    // The newest tick of each source, which is the one question a person asks of a feed, and
    // not one per party that reads it.
    std::map<std::string, std::optional<system_clock::time_point>> newest_of_source;
    for (const auto& [key, st] : stats_) {
        const auto count = st->tick_count.load(std::memory_order_relaxed);
        const auto last_tp = system_clock::time_point{
            system_clock::duration{st->last_tick_rep.load(std::memory_order_relaxed)}};
        const bool ever = last_tp != system_clock::time_point::min();
        auto& newest = newest_of_source[key.source_name];
        if (ever && (!newest || last_tp > *newest))
            newest = last_tp;
        ORES_LOG_SEV(lg(), info) << "INGEST STATUS: source='" << key.source_name << "' tenant='"
                                 << key.tenant_id << "' party='" << key.party_id
                                 << "' ticks=" << count
                                 << (ever ? std::format(
                                                " last_tick={}s ago lag={}ms",
                                                duration_cast<seconds>(now - last_tp).count(),
                                                st->last_lag_ms.load(std::memory_order_relaxed)) :
                                            std::string(" last_tick=never"));
    }
    for (const auto& [name, newest] : newest_of_source) {
        const auto source = consumers_by_source_->by_source.find(name);
        if (source == consumers_by_source_->by_source.end())
            continue;
        const auto seen = watch_.first_seen.find(name);
        const auto watching_since = seen == watch_.first_seen.end() ? watch_.since : seen->second;
        const auto silence = silence_of(source->second.service, newest, watching_since, now);
        if (!silence.judged)
            continue;
        if (silence.silent && watch_.silent_reported.insert(name).second)
            ORES_LOG_SEV(lg(), warn)
                << "INGEST STATUS: source='" << name << "' is not working: it has sent nothing for "
                << duration_cast<seconds>(silence.quiet_for).count() << "s, and its service '"
                << source->second.service << "' allows "
                << duration_cast<seconds>(silence.allowed).count() << "s";
        else if (!silence.silent && watch_.silent_reported.erase(name) > 0)
            ORES_LOG_SEV(lg(), info) << "INGEST STATUS: source='" << name << "' is sending again";
    }
}

}
