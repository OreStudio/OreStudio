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
#ifndef ORES_MARKETDATA_SERVICE_APP_FEED_INGEST_LOOP_HPP
#define ORES_MARKETDATA_SERVICE_APP_FEED_INGEST_LOOP_HPP

#include "ores.database/domain/context.hpp"
#include "ores.logging/logger.hpp"
#include "ores.marketdata.api/datum/market_datum.hpp"
#include "ores.marketdata.api/domain/market_series.hpp"
#include "ores.marketdata.api/messaging/operations_protocol.hpp"
#include "ores.marketdata.core/classification/series_classifier.hpp"
#include "ores.marketdata.service/app/adapter_tick_translator.hpp"
#include "ores.marketdata.service/app/batch_handoff.hpp"
#include "ores.marketdata.service/app/crm_ingest_bridge.hpp"
#include "ores.marketdata.service/app/delivery_meter.hpp"
#include "ores.marketdata.service/app/drop_oldest_queue.hpp"
#include "ores.marketdata.service/app/feed_series.hpp"
#include "ores.marketdata.service/app/fixing_ingest.hpp"
#include "ores.marketdata.service/app/store_backoff.hpp"
#include "ores.marketdata.service/app/tick_age.hpp"
#include "ores.marketdata.service/app/tick_plan.hpp"
#include "ores.marketdata.service/app/tick_writer.hpp"
#include "ores.marketdata.service/export.hpp"
#include "ores.nats/service/client.hpp"
#include "ores.nats/service/subscription.hpp"
#include <boost/uuid/random_generator.hpp>
#include <boost/uuid/uuid.hpp>
#include <atomic>
#include <chrono>
#include <cstdint>
#include <expected>
#include <map>
#include <memory>
#include <mutex>
#include <optional>
#include <set>
#include <string>
#include <thread>
#include <tuple>
#include <unordered_map>
#include <utility>
#include <vector>

namespace ores::marketdata::service::app {


/**
 * @brief The ingest loop: one subscription over every producer's ticks, and one
 * path for every tick, whatever its asset class.
 *
 * A producer publishes a market_tick on "synthetic.v1.ops.tick.<source>". The tick
 * names its datum by its oresmd quote URI and its producer by its source; it
 * carries no owner. refresh() caches the routes by source, and each route of
 * the tick's source is one consumer. The tick is stored once, as one row of the
 * tick table on the stream its provider and series URI name, and published once
 * on feed_tick_subject() for the source's feed. Each consumer watches that subject,
 * and the meter counts one delivery for each of them.
 * A tick of a feed that no route names is published on its feed subject and not
 * stored. A tick from a source the catalogue does not name is dropped, with one
 * warning per source, and so is a tick whose URI names no datum or whose value is
 * not a number. The routes say whom to deliver the ticks to; the store does not read
 * them.
 *
 * A series a tick lands in for the first time is created for the party that
 * reads it and classified the way the file import classifies it, from the datum.
 * The history read starts from that series and finds the shared stream. An FX
 * spot tick is also offered to the CRM bridge.
 *
 * The subscription only decodes a tick and queues it. A worker thread takes
 * every tick that has arrived and prepares them as one batch: it plans each tick, finds
 * the series of each consumer once, numbers the datums and builds the rows. A second
 * thread copies the batch to the tick table with one copy. A third thread then republishes. The
 * three stages work on three batches at once. One batch waits
 * at most between two stages, so five batches are in the loop at most, and a slow stage stops
 * the stage before it and the batches do not pile up. A small batch that arrives while no
 * batch is in the stages skips them: the worker prepares, copies and republishes it itself, so a
 * slow stream does not pay for two thread wakeups. Republish follows the copy of the batch that
 * stored the tick, on core NATS with no wait for an acknowledgement. A tick is perishable, because
 * an old tick that waits while a newer one arrives is worse than a tick that is lost. So the queue
 * is bounded and a full queue drops its oldest tick, and the worker drops a tick that has aged past
 * the age limit of its source when it takes the tick. A batch takes about one second, so a tick
 * does not wait long inside a slow batch, and a tick that has aged past the limit by the time its
 * batch commits is stored and not republished.
 *
 * A store that does not answer does not stop the live path. The loop leaves the
 * store alone for a growing wait, and it still republishes the ticks it could not
 * store. A shutdown stops the subscription first, then works through the queued
 * ticks for a short time and drops the rest.
 *
 * @see The tick ingest pipeline
 * (doc/knowledge/architecture/the_tick_ingest_pipeline_prioritisation_of_freshness.org)
 */
class ORES_MARKETDATA_SERVICE_EXPORT feed_ingest_loop {
private:
    [[nodiscard]] static auto& lg() {
        static auto instance =
            ores::logging::make_logger("ores.marketdata.service.app.feed_ingest_loop");
        return instance;
    }

public:
    /// A batch of this many ticks or fewer, taken while no batch is in the stages, is worked
    /// through by the worker itself. A handoff wakes a thread, which waits for a free CPU, so a
    /// slow stream is faster without the stages. This is a tuning value. It is above
    /// min_batch_ticks, and the work of a batch this size takes a few milliseconds, so a feed
    /// that sends more than about ten thousand ticks a second makes larger batches and uses the
    /// stages. No run has tried another value.
    static constexpr std::size_t inline_batch_ticks = 64;

    /// @param crm_bridge Optional; when set, every stored FX spot tick is offered
    /// to it as a candidate driver update.
    /// @param tick_writer The writer of the tick table, which is the store. The loop is its
    /// only caller. Without one, no tick is stored, and each is republished.
    /// @param pipelined Whether the copy of one batch runs while the next is prepared. When it
    /// is false, the worker prepares and copies each batch itself, one after the other. The burst
    /// tests use that to compare the two.
    feed_ingest_loop(ores::nats::service::client& nats,
                     const ores::database::context& ctx,
                     std::shared_ptr<crm_ingest_bridge> crm_bridge = nullptr,
                     std::shared_ptr<tick_writer> tick_writer = nullptr,
                     bool pipelined = true);
    ~feed_ingest_loop();

    /**
     * @brief Counts the ticks that the loop delivers to each party in @p meter.
     *
     * The call comes before start(). The loop adds the deliveries of a batch with one call, so
     * the cost at tick time is one addition in memory for each party and item of the batch.
     */
    void set_delivery_meter(std::shared_ptr<delivery_meter> meter) {
        meter_ = std::move(meter);
    }

    void start();

    /// Reads the routes and the catalogue again, and drops what was cached from them.
    /// The loop also calls this on a timer, so a missed change event delays a refresh by
    /// one interval and never loses it.
    void refresh();

    /**
     * @brief What the ingest knows of one adapter: the ticks of the current minute, the age of
     * the last one, and how long the platform has expected it to produce.
     *
     * The last is the start the ingest judges a source's silence from, so a reader that asks the
     * same question of the same feed gets the same answer.
     */
    struct adapter_health {
        std::uint64_t ticks_last_minute = 0;
        std::int64_t last_tick_age_ms = -1;
        /// How long the platform has expected the source to produce, from its first route.
        std::int64_t watching_for_ms = 0;
    };

    /// The tick health of every adapter the loop has received a tick from, by adapter id.
    [[nodiscard]] std::map<std::string, adapter_health> health() const;

    /**
     * @brief Which sources each tenant reads: the tenant's id in text, the source, and the
     * number of the tenant's parties that route to it.
     *
     * The notice a tenant receives is about the feeds its own parties read, so this is the
     * question a tenant-level read of a feed's health asks.
     */
    [[nodiscard]] std::map<std::string, std::map<std::string, std::uint32_t>>
    tenant_consumers() const;

    /**
     * @brief What the loop has done with the ticks it took, since start().
     *
     * A tick the loop takes ends as one of four: it is published on its feed, it is dropped as
     * older than the age limit of its source, it is stored and ages out before its publish, or
     * it is dropped because the loop is stopping. A tick the store did not answer for is
     * published, so it ends in the first of those.
     *
     * These are the ends a reader can sum. A tick the loop never took is not here: a queue that
     * overflows drops its oldest entry, a tick whose plan names no source, no datum or no number
     * is dropped with a warning, and a batch whose prepare throws is lost. A test that sends a
     * burst uses these to account for the ticks the loop dropped, instead of assuming that the
     * machine delivered the burst fast enough for none to age out.
     */
    struct ingest_counts {
        /// Ticks that were older than the age limit of their source when the loop took them.
        std::uint64_t stale_dropped = 0;
        /// Ticks that aged out before their publish, whether or not the store took them.
        std::uint64_t late_unpublished = 0;
        /// Items of ticks that the store did not answer for, one per consumer of a tick.
        std::uint64_t store_unavailable = 0;
        /// Ticks a shutdown left in the queue.
        std::uint64_t shutdown_dropped = 0;
        /// Ticks of this loop that the store holds.
        std::uint64_t ticks_stored = 0;
        /// Batches the loop worked through.
        std::uint64_t batches = 0;
    };

    [[nodiscard]] ingest_counts counts() const;

    /// The ticks that have arrived and wait for the worker.
    [[nodiscard]] std::size_t queued() const;

    /**
     * @brief The translator of the ticks of adapters, as the last refresh() built it.
     *
     * Its counts say how many ticks of each adapter were dropped, for each reason.
     */
    [[nodiscard]] std::shared_ptr<adapter_tick_translator> translator() const;

    /// The fixing ingest, observed for its counts: how many fixings were stored and how many
    /// wait.
    [[nodiscard]] const fixing_ingest& fixings() const {
        return *fixings_;
    }

    /**
     * @brief Checks and maps the tick of an adapter, and queues it for the store.
     *
     * This is what the ingress subscription does with each message, so a test drives it to
     * reach the pipeline without NATS.
     *
     * @return The reason the tick was dropped, or nothing when it was queued.
     */
    std::optional<adapter_tick_drop> accept_adapter_tick(std::string_view adapter_id,
                                                         const messaging::adapter_tick& tick);

    /**
     * @brief Stores @p tick for every cached consumer of its source, and drops it
     * when the cache holds none.
     *
     * This is the whole of what the loop does with a tick once it has arrived,
     * so it is the entry point a test drives to reach the store without a live
     * subscription. The consumer cache it consults is what refresh() built.
     *
     * @return The reason the tick was dropped, or nothing when it was stored.
     */
    std::optional<tick_drop> handle_tick(const messaging::market_tick& tick);

    /**
     * @brief Stores @p ticks as one batch, the way the worker does.
     *
     * @return One entry for each tick: the reason it was dropped, or nothing when
     * it was accepted.
     */
    std::vector<std::optional<tick_drop>>
    handle_batch(const std::vector<messaging::market_tick>& ticks);

private:
    struct item;

    void on_tick(const ores::nats::message& msg);
    void on_adapter_tick(const ores::nats::message& msg);
    void worker_loop();

    /// A batch between its two stages: its ticks, what the loop decided for each, and the rows
    /// that the copy writes.
    struct prepared_batch;

    /// Plans, stores and republishes @p ticks in the calling thread, one stage after the other.
    /// Fills @p outcomes when it is set.
    void process(std::vector<messaging::market_tick> ticks,
                 std::vector<std::optional<tick_drop>>* outcomes);

    /// The first stage: plans @p ticks, finds the series of every consumer and numbers the datums,
    /// and builds the rows. It writes nothing to the tick table.
    std::unique_ptr<prepared_batch> prepare(std::vector<messaging::market_tick> ticks,
                                            std::vector<std::optional<tick_drop>>* outcomes);

    /// The second stage: copies the rows of @p batch, and marks each item stored, or unavailable
    /// when the store does not answer or is left alone for a wait.
    void commit(prepared_batch& batch);

    /// The third stage: counts and republishes the ticks of @p batch, stored or not.
    void announce(prepared_batch& batch);

    /// Runs the second and the third stage in the calling thread, one after the other.
    void complete(prepared_batch& batch);

    /// Numbers the datums of @p batch within their streams and builds one row for each tick of
    /// each stream. A number that cannot be assigned sets the failure of the batch.
    void prepare_rows(prepared_batch& batch);

    /// Copies the rows of @p batch, and marks each item stored or unavailable.
    void write_rows(prepared_batch& batch);

    /// The thread of the second stage. It ends when its handoff is closed and empty.
    void commit_loop();

    /// The thread of the third stage. It ends when its handoff is closed and empty.
    void announce_loop();

    /// The id of the series that @p named belongs to for @p owner's party, created and
    /// classified on the first tick that lands in it. The history read resolves the series and
    /// finds the shared stream from it. Read once for each series and then cached until
    /// refresh().
    boost::uuids::uuid series_id_for(const ores::database::context& tenant_ctx,
                                     const consumer& owner,
                                     const named_datum& named,
                                     boost::uuids::random_generator& uuid_gen);

    /// What the URI of a tick names, read once for each distinct URI. A URI that names no
    /// datum is not kept, and a feed that sends endless distinct URIs cannot grow the cache
    /// past named_cache_limit.
    std::expected<std::shared_ptr<const named_datum>, tick_drop> name_of(const std::string& uri);

    void warn_dropped(const messaging::market_tick& tick, tick_drop reason);

    /// The classifier for @p tenant_ctx's tenant, read once per refresh(). It is
    /// shared, so a refresh() on another thread cannot destroy it while in use.
    std::shared_ptr<const core::series_classifier>
    classifier_for(const ores::database::context& tenant_ctx);

    // One consumer: a source feeds many parties, each of which gets its own
    // observations and republish stream from the shared tick.
    struct consumer_key {
        std::string source_name;
        std::string tenant_id;
        std::string party_id;

        bool operator<(const consumer_key& other) const {
            return std::tie(source_name, tenant_id, party_id) <
                   std::tie(other.source_name, other.tenant_id, other.party_id);
        }
    };

    struct feed_stats {
        std::atomic<std::uint64_t> tick_count{0};
        std::atomic<std::chrono::system_clock::time_point::rep> last_tick_rep{
            std::chrono::system_clock::time_point::min().time_since_epoch().count()};
        /// The age of the newest stored tick when its batch committed.
        std::atomic<std::int64_t> last_lag_ms{0};
    };

    void status_loop();
    /// Writes a status line per source, and reports a source that has gone quiet once.
    void log_status();

    ores::nats::service::client& nats_;
    ores::database::context ctx_;
    std::shared_ptr<crm_ingest_bridge> crm_bridge_;
    std::shared_ptr<tick_writer> tick_writer_;
    std::shared_ptr<delivery_meter> meter_;
    const bool pipelined_;
    mutable std::mutex mu_;
    std::optional<ores::nats::service::subscription> tick_sub_;
    std::optional<ores::nats::service::subscription> adapter_sub_;
    /// Built by refresh() from the catalogue. It is replaced as a whole, so a tick in flight
    /// finishes with the one it started with.
    std::shared_ptr<adapter_tick_translator> translator_ =
        std::make_shared<adapter_tick_translator>(
            std::vector<domain::feed>{},
            std::vector<domain::market_data_vendor_instrument>{},
            std::vector<domain::market_data_mapping>{},
            rate_conventions{});
    /**
     * @brief What the status line has already said, so a fault is reported when it starts
     * and a recovery when it ends, and neither once per status line.
     */
    struct watch final {
        /// When the loop started to listen, from which a source that never sent is judged.
        std::chrono::system_clock::time_point since = std::chrono::system_clock::now();
        /// When each source was first seen in the catalogue, so a feed routed after the loop
        /// started is judged from its own first sighting and not from the loop's.
        std::unordered_map<std::string, std::chrono::system_clock::time_point> first_seen;
        /// Adapter and reason pairs already reported as dropped, per refresh().
        std::set<std::string> drops_reported;
        /// The sources already reported as silent.
        std::set<std::string> silent_reported;
    };
    watch watch_;
    using sources_map = std::map<std::string, source_feed>;

    /// The routes by source, and the delivery built from them for each source and
    /// datum. The delivery is a function of the consumers and the datum, so it lives and dies
    /// with the snapshot, and a refresh() leaves none that is stale.
    struct consumers_snapshot {
        sources_map by_source;

        /// The delivery of a tick of @p named from @p source, which must be a known source.
        [[nodiscard]] std::shared_ptr<const tick_delivery>
        delivery_for(const std::string& source, const named_datum& named) const;

    private:
        mutable std::mutex mu_;
        mutable std::size_t built_ = 0;
        mutable std::unordered_map<
            std::string,
            std::unordered_map<std::string, std::shared_ptr<const tick_delivery>>>
            deliveries_;
    };

    /// Consumers by source, rebuilt by refresh(). A batch reads one snapshot.
    std::shared_ptr<const consumers_snapshot> consumers_by_source_ =
        std::make_shared<consumers_snapshot>();

    /// The sources whose fixings a party routes and the system party does not, each warned of
    /// once: their fixings are not stored.
    std::set<std::string> ownerless_fixing_sources_;

    /// One series of a tenant and a party.
    struct series_entry {
        boost::uuids::uuid tenant_id;
        boost::uuids::uuid party_id;
        std::string provider_code;
        boost::uuids::uuid id;
    };
    /// Series ids by series URI, then by tenant, party and provider, cleared by refresh().
    std::unordered_map<std::string, std::vector<series_entry>> series_ids_;
    std::map<consumer_key, std::shared_ptr<feed_stats>> stats_;
    /// What arrived from each adapter, for the health read.
    struct adapter_arrivals {
        std::chrono::steady_clock::time_point last_arrival{};
        std::int64_t minute_bucket = -1;
        std::uint64_t minute_count = 0;
    };
    std::map<std::string, adapter_arrivals> arrivals_;
    /// Classifiers by tenant id, cleared by refresh().
    std::map<std::string, std::shared_ptr<const core::series_classifier>> classifiers_;
    /// Sources and URIs already reported as dropped, so each is reported once
    /// per refresh().
    std::set<std::string> unknown_warned_;
    std::set<std::string> unnameable_warned_;
    std::set<std::string> bad_value_warned_;
    /// The datums that the URIs of ticks name. A URI names the same datum for as long as the
    /// loop runs, so refresh() keeps them.
    std::unordered_map<std::string, std::shared_ptr<const named_datum>> named_;
    /// The coordinate numbers by datum URI, then by stream. A number never changes while its
    /// stream exists, so refresh() keeps them.
    std::unordered_map<std::string, std::vector<std::pair<boost::uuids::uuid, std::int16_t>>>
        coords_;

    static constexpr std::size_t queue_capacity = 65536;
    static constexpr std::size_t named_cache_limit = 200000;
    /// The most ticks one batch holds. A batch takes about target_batch_ms: the worker sizes
    /// the next batch from the speed of the last one, between min_batch_ticks and this limit.
    static constexpr std::size_t batch_limit = 20000;
    static constexpr std::size_t initial_batch_ticks = 500;
    static constexpr std::size_t min_batch_ticks = 50;
    static constexpr std::int64_t target_batch_ms = 1000;
    /// How long a shutdown works through the queued ticks.
    static constexpr std::chrono::milliseconds shutdown_drain{2000};
    static constexpr std::chrono::minutes status_interval_{1};

    /// The ticks that arrived and wait for the worker.
    drop_oldest_queue<messaging::market_tick> queue_{queue_capacity};
    store_backoff store_backoff_;
    std::atomic<std::uint64_t> stale_dropped_{0};
    /// Ticks that aged out before they were published. A routed one stays in the store as
    /// history; one of a feed that no route names is gone, because it is never stored.
    std::atomic<std::uint64_t> late_unpublished_{0};
    std::atomic<std::uint64_t> store_unavailable_{0};
    std::atomic<std::uint64_t> shutdown_dropped_{0};
    std::atomic<std::uint64_t> ticks_stored_{0};
    std::atomic<std::chrono::steady_clock::rep> drain_deadline_rep_{
        std::chrono::steady_clock::time_point::max().time_since_epoch().count()};
    std::atomic<std::uint64_t> batches_{0};
    std::atomic<std::uint64_t> last_batch_ticks_{0};
    std::atomic<std::int64_t> last_batch_ms_{0};
    std::atomic<bool> stop_flag_{false};
    /// The prepared batches that wait for the copy. One waits at most, so the first stage is at
    /// most one batch ahead of the second.
    ///
    /// The two handoffs are sized in the constructor and not here. A default member initializer
    /// is compiled wherever this header is, and the handoff's constructor needs the destructor of
    /// its queue, which a translation unit that does not see prepared_batch cannot compile.
    batch_handoff<std::unique_ptr<prepared_batch>> handoff_;
    /// The copied batches that wait for their republish, one at most.
    batch_handoff<std::unique_ptr<prepared_batch>> announce_handoff_;
    /// The batches that the worker handed to the stages and the third stage has not finished.
    /// Only the worker adds to it, so a zero that the worker reads stays zero until it adds.
    std::atomic<std::size_t> in_flight_{0};
    std::thread worker_;
    std::thread commit_thread_;
    std::thread announce_thread_;
    std::thread status_thread_;
    /// The fixings' own path. Its thread reads the consumers through mu_ and
    /// consumers_by_source_, so it is declared last: it is made after them and stopped first.
    /// Moving it above them would let the thread read members not yet made.
    std::unique_ptr<fixing_ingest> fixings_;
};

}

#endif
