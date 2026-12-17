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
#ifndef ORES_TELEMETRY_CORE_LOG_LOG_EXPORTER_HPP
#define ORES_TELEMETRY_CORE_LOG_LOG_EXPORTER_HPP

#include "ores.platform/concurrency/stoppable_thread.hpp"
#include "ores.telemetry.core/domain/log_record.hpp"
#include "ores.telemetry.core/export.hpp"
#include <atomic>
#include <chrono>
#include <condition_variable>
#include <cstddef>
#include <deque>
#include <functional>
#include <mutex>
#include <span>
#include <string>
#include <vector>

namespace ores::telemetry::log {

/**
 * @brief How much a log_exporter holds, how it batches, and how long it waits.
 *
 * The defaults suit a service that logs a hundred records a second: a batch
 * leaves every half second or every two hundred records, whichever comes
 * first, and the queue holds enough for a twenty second outage of the store.
 */
struct log_export_options final {
    /**
     * @brief Most records held for the store before new ones are dropped.
     */
    std::size_t queue_capacity = 10'000;
    /**
     * @brief Records a batch carries before it leaves without waiting.
     */
    std::size_t batch_size = 200;
    /**
     * @brief Longest a partial batch waits before it leaves.
     */
    std::chrono::milliseconds flush_interval{500};
};

/**
 * @brief Publishes this process's log records in batches, on its own thread.
 *
 * The exporter exists so that logging never waits on the network. A record
 * arrives, is queued, and returns at once; a thread of the exporter's own
 * encodes the queue in batches and hands each batch to the publish function.
 *
 * The queue is bounded and the store is not: when the queue is full the newest
 * record is dropped and counted. A store that has stopped answering therefore
 * costs a counter and a bounded amount of memory, never a blocked service.
 *
 * A publish that throws is reported on standard error and swallowed, because a
 * service must not fail for the sake of its own audit trail.
 */
class ORES_TELEMETRY_CORE_EXPORT log_exporter final {
public:
    /**
     * @brief Hands one encoded batch to the transport.
     *
     * The bytes are a =publish_log_entries_request= encoded with the process's
     * wire codec. The function must not throw for a transport that is merely
     * unreachable; if it does, the exporter reports and drops the batch.
     */
    using publish_fn = std::function<void(std::span<const std::byte>)>;

    /**
     * @brief Starts the thread that publishes @p service_name's records.
     */
    log_exporter(publish_fn publish, std::string service_name, log_export_options opts = {});

    /**
     * @brief Stops the thread, publishing what the queue still holds.
     */
    ~log_exporter();

    log_exporter(const log_exporter&) = delete;
    log_exporter& operator=(const log_exporter&) = delete;

    /**
     * @brief Queues a record for the store.
     *
     * Never blocks on the transport. Drops the record and counts it when the
     * queue is full, and ignores it once the exporter has stopped.
     */
    void append(domain::log_record rec);

    /**
     * @brief Publishes everything queued, then stops the thread.
     *
     * Call it before the transport it publishes on goes away. It is safe to
     * call more than once, and the destructor calls it.
     */
    void stop_and_flush();

    /**
     * @brief Records dropped because the queue was full.
     */
    [[nodiscard]] std::size_t records_dropped() const noexcept;

private:
    void run();
    void publish_batch(std::vector<domain::log_record>& batch);
    [[nodiscard]] std::vector<domain::log_record> take_batch_locked();

    publish_fn publish_;
    std::string service_name_;
    log_export_options opts_;

    mutable std::mutex mu_;
    std::condition_variable cv_;
    std::deque<domain::log_record> queue_;
    bool stopping_ = false;
    std::atomic<std::size_t> dropped_{0};
    ores::platform::concurrency::jthread thread_;
};

}

#endif
