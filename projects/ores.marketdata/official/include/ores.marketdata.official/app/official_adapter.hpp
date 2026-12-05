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
#ifndef ORES_MARKETDATA_OFFICIAL_APP_OFFICIAL_ADAPTER_HPP
#define ORES_MARKETDATA_OFFICIAL_APP_OFFICIAL_ADAPTER_HPP

#include "ores.logging/logger.hpp"
#include "ores.marketdata.official/domain/source_feed.hpp"
#include "ores.marketdata.official/export.hpp"
#include "ores.nats/service/client.hpp"
#include "ores.nats/service/subscription.hpp"
#include <atomic>
#include <chrono>
#include <cstddef>
#include <memory>
#include <mutex>
#include <optional>
#include <span>
#include <string>
#include <string_view>
#include <thread>
#include <vector>

namespace ores::nats::service {
class nats_client;
}

namespace ores::marketdata::official::app {

/**
 * @brief The timing of the adapter.
 */
struct adapter_timing final {
    /// The time between two heartbeats. The service expires an adapter after 15 seconds.
    std::chrono::milliseconds heartbeat_interval{5000};
    /// The time between two announces once one succeeded.
    std::chrono::milliseconds reannounce_interval{60000};
    /// The time between two announces, or two reads of the universe, while none succeeded.
    std::chrono::milliseconds retry_interval{5000};
    /// How long the adapter waits for the reply to an announce.
    std::chrono::milliseconds reply_timeout{2000};
    /// The time between two refreshes of a source once its demand is served.
    std::chrono::milliseconds poll_interval{std::chrono::hours(1)};
    /**
     * @brief The longest a source waits after a read of its publisher failed.
     *
     * A read that fails is tried again, and each failure doubles the wait from
     * @c retry_interval up to this ceiling: a publisher that is down, that refuses the caller or
     * that answers an error is not asked again every few seconds, which reads as abuse and is
     * what turns a short fault into a block.
     */
    std::chrono::milliseconds failure_backoff_ceiling{std::chrono::minutes(15)};
};

/**
 * @brief Serves each hosted source over the adapter contract, through the fetcher of its
 * adapter.
 *
 * The process hosts one specialised adapter for each publisher's access route, and each
 * source names the adapter that reads it. One thread reads each source's universe,
 * announces it, sends its heartbeat and refreshes it: at once after a new demand, and then
 * at the poll interval. A demand set is answered on the bus's own thread from the universe
 * alone, and the loop takes it, so a refresh that waits on a publisher never delays a reply.
 */
class ORES_MARKETDATA_OFFICIAL_EXPORT official_adapter final {
private:
    [[nodiscard]] static auto& lg() {
        static auto instance =
            ores::logging::make_logger("ores.marketdata.official.app.official_adapter");
        return instance;
    }

public:
    /**
     * @brief Hosts @p sources, each read by the one of @p fetchers whose adapter code it
     * names.
     *
     * Each fetcher must live longer than the adapter, which keeps a reference to it.
     *
     * @param session The signed-in client the adapter asks the store with, or
     * null when the deployment placed no credential for it. @p session must
     * outlive the adapter.
     *
     * @throws std::invalid_argument when a source names an adapter no fetcher serves, or
     * when two fetchers serve the same adapter code.
     */
    official_adapter(ores::nats::service::client& nats,
                     std::vector<domain::hosted_source> sources,
                     const std::vector<domain::fetcher*>& fetchers,
                     int backfill_days,
                     adapter_timing timing,
                     ores::nats::service::nats_client* session);
    ~official_adapter();

    official_adapter(const official_adapter&) = delete;
    official_adapter& operator=(const official_adapter&) = delete;

    /// Subscribes to the demand subject of each source.
    std::vector<ores::nats::service::subscription> subscribe();

    void start();
    void stop();

private:
    struct served final {
        explicit served(std::unique_ptr<domain::source_feed> f)
            : feed(std::move(f)) {}
        std::unique_ptr<domain::source_feed> feed;
        std::mutex mu;
        std::optional<messaging::adapter_demand_request> pending;
        std::atomic<bool> ready{false};
        bool announced = false;
        std::uint64_t beats = 0;
        std::chrono::steady_clock::time_point next_universe{};
        std::chrono::steady_clock::time_point next_announce{};
        std::chrono::steady_clock::time_point next_heartbeat{};
        std::chrono::steady_clock::time_point next_refresh{};
        /// How many reads of the publisher failed one after another, which sets the backoff.
        std::size_t failed_reads = 0;
        /// Whether the store accepted this source's cache install, which it does once.
        bool cache_installed = false;
        /// The horizon last written to the log, so a change is stated once rather than on
        /// every poll: a horizon that never moves would otherwise fill the log with the same
        /// line.
        std::optional<domain::cache_horizon> stated_horizon;
        /// Whether a horizon has been written to the log at all, which a source whose store
        /// states none needs: it has no value to compare against.
        bool horizon_stated = false;
    };

    void on_demand(served& s, const ores::nats::message& msg);
    bool announce(served& s);
    /// Sends @p body to @p subject, with the session when the deployment placed one and with the
    /// bare connection otherwise.
    [[nodiscard]] ores::nats::message ask(std::string_view subject,
                                          std::span<const std::byte> body);
    /// Asks the store to install the cache @p dataset, and says whether it accepted. A refusal
    /// names what the store says it lacks, and the source does not fetch past it.
    ///
    /// The seam this crosses is stated once, on the install task, so the two halves cannot drift
    /// apart as they did: who calls it, with which identity, what a refusal leaves behind, and
    /// what the adapter reads next.
    /// See [[id:980B665E-8E1F-4F7F-B7D3-D943594DFC41][Load the snapshot into the tenant before
    /// the first fetch]], section *The install contract, in one place*.
    bool install_cache(const std::string& dataset);
    /// The horizon of @p dataset, or nothing when the store holds no such dataset, refuses the
    /// read, or does not answer. Nothing leaves the source on its backfill window.
    std::optional<domain::cache_horizon> read_horizon(const std::string& dataset);
    /// Serves one source, and reads its publisher only when @p may_refresh; says whether it
    /// read it.
    bool serve(served& s, std::chrono::steady_clock::time_point now, bool may_refresh);
    void loop();

    ores::nats::service::client& nats_;
    /// The signed-in client the store is asked with, or null when the deployment placed none.
    ores::nats::service::nats_client* session_;
    adapter_timing timing_;
    std::vector<std::unique_ptr<served>> served_;
    std::atomic<bool> stop_{false};
    std::thread thread_;
};

}

#endif
