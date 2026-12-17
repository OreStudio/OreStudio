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
#ifndef ORES_MARKETDATA_SERVICE_APP_ADAPTER_SUPERVISOR_HPP
#define ORES_MARKETDATA_SERVICE_APP_ADAPTER_SUPERVISOR_HPP

#if defined(_MSC_VER)
#    pragma once
#endif

#include "ores.database/domain/context.hpp"
#include "ores.logging/logger.hpp"
#include "ores.marketdata.service/app/adapter_registry.hpp"
#include "ores.marketdata.service/app/demand_calculator.hpp"
#include "ores.marketdata.service/app/feed_notices.hpp"
#include "ores.marketdata.service/export.hpp"
#include "ores.nats/domain/message.hpp"
#include "ores.nats/service/client.hpp"
#include "ores.nats/service/subscription.hpp"
#include <atomic>
#include <chrono>
#include <functional>
#include <map>
#include <memory>
#include <mutex>
#include <optional>
#include <set>
#include <string>
#include <thread>
#include <vector>

namespace ores::marketdata::service::app {

/**
 * @brief Tracks the adapters and sends each its demand set.
 *
 * The supervisor answers the announce of an adapter, checks its universe against the
 * catalogue, and records its heartbeats in an @c adapter_registry. A monitor thread makes an
 * adapter stale when its heartbeat stops. The supervisor sends the full demand set of an adapter
 * when the adapter becomes ready, when it returns from stale, and when a route, a subscription,
 * a source, a vendor instrument or a mapping changes. The set always replaces the last one.
 *
 * An adapter id is the name of a source in the catalogue. The demand set of an adapter is the
 * set of the source of that name, and an announce of an id that no source carries leaves the
 * adapter with an empty set.
 *
 * The state machine is in the registry and the demand set is computed by @c compute_demand(),
 * both tested without NATS. This class holds the subscriptions, the catalogue snapshot and the
 * timing.
 */
class ORES_MARKETDATA_SERVICE_EXPORT adapter_supervisor {
private:
    [[nodiscard]] static auto& lg() {
        static auto instance =
            ores::logging::make_logger("ores.marketdata.service.app.adapter_supervisor");
        return instance;
    }

public:
    adapter_supervisor(
        ores::nats::service::client& nats,
        const ores::database::context& ctx,
        std::chrono::milliseconds heartbeat_timeout = adapter_registry::default_heartbeat_timeout);
    ~adapter_supervisor();

    adapter_supervisor(const adapter_supervisor&) = delete;
    adapter_supervisor& operator=(const adapter_supervisor&) = delete;

    /// Reads the catalogue, subscribes to the announce and heartbeat subjects and starts the
    /// monitor thread.
    void start();

    /// Reads the catalogue again and sends every adapter its demand set again.
    void refresh();

    /**
     * @brief Asks the supervisor's own thread to refresh, and returns at once.
     *
     * A refresh records the usage the new demand opens, which on a fresh tenant writes
     * thousands of intervals and takes minutes. The change events that ask for one arrive on
     * the database listener's thread, and a refresh run there held every later event behind
     * it: a route written a second after another reached the ingest loop seven minutes late,
     * after the derived quotes had gone to the first party alone. Requests made while a
     * refresh runs become one refresh after it.
     */
    void request_refresh() noexcept {
        refresh_requested_.store(true, std::memory_order_release);
    }

    /// Called with the catalogue after each read of it, so a listener can record what changed.
    /// The call comes before start().
    void set_catalogue_listener(
        std::function<void(const demand_catalogue&, std::chrono::system_clock::time_point)>
            listener) {
        listener_ = std::move(listener);
    }

    /**
     * @brief What the ingest knows of each source: how recently it sent, how much, and how long
     * the platform has expected it to produce.
     *
     * The supervisor knows the demand and the catalogue; only the ingest knows what arrived.
     * The health check reads its answer through this, so a feed that is demanded and silent is
     * told rather than merely left quiet -- and the start it is judged from is the ingest's, so
     * the two never disagree about a feed that was routed after either of them started.
     */
    struct source_health final {
        /// How long ago the source last sent, or a negative number when it never has.
        std::int64_t last_tick_age_ms = -1;
        /// How many ticks it sent in the last minute.
        std::uint64_t ticks_last_minute = 0;
        /// How long the platform has expected the source to produce.
        std::int64_t watching_for_ms = 0;
    };

    void set_health_source(std::function<std::map<std::string, source_health>()> source) {
        health_.source = std::move(source);
    }

    /**
     * @brief Which sources each tenant reads, as the ingest sees it.
     *
     * The tenant notice is about the feeds a tenant's own parties route to, so the check
     * needs the tenant's reading of the catalogue and not only the platform's.
     */
    void set_tenant_source(
        std::function<std::map<std::string, std::map<std::string, std::uint32_t>>()> source) {
        health_.tenants = std::move(source);
    }

    /// The state of every adapter, in the order of their ids.
    [[nodiscard]] std::vector<messaging::adapter_status> status() const;

    /// Why each series an adapter will not send is refused, by provider code and oresmd URI.
    [[nodiscard]] std::map<std::pair<std::string, std::string>, std::string> refused_series() const;

    /// Answers an announce. This is what the subscription does with each message.
    messaging::adapter_announce_response
    on_announce(const messaging::adapter_announce_request& request,
                std::chrono::system_clock::time_point now);

    /// Records a heartbeat and asks for the demand set again when the adapter has recovered.
    void on_heartbeat(const std::string& adapter_id,
                      std::uint64_t counter,
                      std::chrono::system_clock::time_point now);

    /// Computes the demand set of @p adapter_id and sends it, and records the reply.
    /// @return Whether the adapter answered. A failure is logged and the caller sends again.
    bool send_demand(const std::string& adapter_id);

    /// How long the catalogue is re-read even when no change event arrives. A missed event
    /// delays a demand set by at most this interval and never loses it.
    static constexpr std::chrono::minutes refresh_interval{1};

private:
    struct snapshot;

    /// Announces the feeds whose cause has changed since the last check.
    void check_feeds(std::chrono::system_clock::time_point now);

    /// Owes @p adapter_id a demand set from @p from on.
    void owe_demand(const std::string& adapter_id,
                    std::chrono::steady_clock::time_point from = std::chrono::steady_clock::now());

    void announce_message(const ores::nats::message& msg);
    void heartbeat_message(const ores::nats::message& msg);
    void monitor_loop();
    std::shared_ptr<const snapshot> current() const;

    /**
     * @brief The last date the system party holds of each durable id of @p demanded: where
     * the adapter's history of that id can start.
     *
     * A fixing is stored under the system party alone, so the demand of any other party holds
     * nothing to start after. An id no system demand names is left out, and the adapter reads
     * its window from the start.
     */
    [[nodiscard]] std::vector<messaging::held_id>
    read_held_through(const snapshot& snap,
                      const std::string& adapter_id,
                      const std::set<served_id>& demanded) const;

    /// The routes that name the source of @p adapter_id, across every tenant.
    std::uint32_t routes_for(const std::string& adapter_id) const;

    ores::nats::service::client& nats_;
    ores::database::context ctx_;
    adapter_registry registry_;
    mutable std::mutex mu_;
    std::shared_ptr<const snapshot> snapshot_;
    /// The adapters that are owed a demand set, with the time from which to send it.
    std::map<std::string, std::chrono::steady_clock::time_point> needs_demand_;
    /// The adapters whose heartbeat arrived before they announced themselves, reported once.
    std::set<std::string> unknown_reported_;
    /// The adapters reported as up with routes that name them and no demand, reported once.
    std::set<std::string> no_demand_warned_;
    /// Which party each adapter served which id at its last accepted demand.
    std::map<std::string, std::set<served_id>> served_;
    std::function<void(const demand_catalogue&, std::chrono::system_clock::time_point)> listener_;

    /**
     * @brief The feed-health check: what the ingest knows, what has been announced, and
     * when the watch started.
     */
    struct feed_health_watch final {
        /// What the ingest knows of each source, keyed by adapter id.
        std::function<std::map<std::string, source_health>()> source;
        /// Which sources each tenant reads, keyed by tenant and then by source.
        std::function<std::map<std::string, std::map<std::string, std::uint32_t>>()> tenants;
        /// The notices of a feed that stopped delivering, and of one that delivers again.
        feed_notices notices;
        /// When the watch started, from which a feed that never sent is judged.
        std::chrono::system_clock::time_point since = std::chrono::system_clock::now();
        /// The cause each adapter's feed last had, which the status states and the board reads.
        /// It is read by the status call and written by the check, so a mutex keeps the two
        /// apart; the map is small and the write is once a check.
        mutable std::mutex causes_mu;
        std::map<std::string, feed_cause> causes;

        explicit feed_health_watch(const ores::database::context& ctx)
            : notices(ctx) {}
    };
    feed_health_watch health_;
    std::atomic<bool> stop_{false};
    std::atomic<bool> refresh_requested_{false};
    /// The two subjects the supervisor listens on.
    struct subscriptions final {
        std::optional<ores::nats::service::subscription> announce;
        std::optional<ores::nats::service::subscription> heartbeat;
    };
    subscriptions subs_;
    std::thread monitor_;
};

}

#endif
