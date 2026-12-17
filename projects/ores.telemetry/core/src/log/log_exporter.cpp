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
#include "ores.telemetry.core/log/log_exporter.hpp"
#include "ores.nats/domain/wire_codec.hpp"
#include "ores.telemetry.core/messaging/logs_protocol.hpp"
#include <algorithm>
#include <iostream>
#include <utility>

namespace ores::telemetry::log {

namespace {

/**
 * @brief The word the store files a severity under.
 *
 * The store names four levels and holds every other word in "other", so a
 * fatal is filed as an error: it is one, and a chart that hides fatals in
 * "other" would understate the worst records it has.
 */
std::string level_word(const domain::severity_level severity) {
    switch (severity) {
        case domain::severity_level::trace:
            return "trace";
        case domain::severity_level::debug:
            return "debug";
        case domain::severity_level::info:
            return "info";
        case domain::severity_level::warn:
            return "warn";
        case domain::severity_level::error:
            return "error";
        case domain::severity_level::fatal:
            return "error";
    }
    return "info";
}

std::int64_t to_milliseconds(const std::chrono::system_clock::time_point when) {
    return std::chrono::duration_cast<std::chrono::milliseconds>(when.time_since_epoch()).count();
}

}

log_exporter::log_exporter(publish_fn publish, std::string service_name, log_export_options opts)
    : publish_(std::move(publish))
    , service_name_(std::move(service_name))
    , opts_(opts) {
    // A zero of any of these would either spin the thread or never wake it.
    opts_.queue_capacity = std::max<std::size_t>(opts_.queue_capacity, 1);
    opts_.batch_size = std::max<std::size_t>(opts_.batch_size, 1);
    if (opts_.flush_interval < std::chrono::milliseconds(1))
        opts_.flush_interval = std::chrono::milliseconds(1);

    if (publish_)
        thread_ = ores::platform::concurrency::jthread(
            [this](ores::platform::concurrency::stop_token) { run(); });
}

log_exporter::~log_exporter() {
    stop_and_flush();
}

void log_exporter::append(domain::log_record rec) {
    bool waking = false;
    {
        std::lock_guard const lk(mu_);
        if (stopping_)
            return;

        if (queue_.size() >= opts_.queue_capacity) {
            dropped_.fetch_add(1, std::memory_order_relaxed);
            return;
        }

        queue_.push_back(std::move(rec));
        waking = queue_.size() >= opts_.batch_size;
    }

    if (waking)
        cv_.notify_one();
}

void log_exporter::stop_and_flush() {
    {
        std::lock_guard const lk(mu_);
        stopping_ = true;
    }
    cv_.notify_all();

    if (thread_.joinable())
        thread_.join();
}

std::size_t log_exporter::records_dropped() const noexcept {
    return dropped_.load(std::memory_order_relaxed);
}

void log_exporter::run() {
    std::unique_lock lk(mu_);
    for (;;) {
        cv_.wait_for(lk, opts_.flush_interval, [this] {
            return stopping_ || queue_.size() >= opts_.batch_size;
        });

        auto batch = take_batch_locked();
        const bool stopping = stopping_;
        const bool pending = !queue_.empty();

        lk.unlock();
        if (!batch.empty())
            publish_batch(batch);

        if (stopping && !pending)
            return;

        lk.lock();
    }
}

std::vector<domain::log_record> log_exporter::take_batch_locked() {
    const auto count = std::min(queue_.size(), opts_.batch_size);
    std::vector<domain::log_record> batch;
    batch.reserve(count);

    for (std::size_t i = 0; i < count; ++i) {
        batch.push_back(std::move(queue_.front()));
        queue_.pop_front();
    }

    return batch;
}

void log_exporter::publish_batch(std::vector<domain::log_record>& batch) {
    messaging::publish_log_entries_request req;
    req.source_name = service_name_;
    req.entries.reserve(batch.size());

    for (const auto& rec : batch) {
        req.entries.push_back({.level = level_word(rec.severity),
                               .timestamp_ms = to_milliseconds(rec.timestamp),
                               .component = rec.logger_name,
                               .message = rec.body});
    }

    try {
        const auto payload(ores::nats::default_wire_codec().encode(req));
        publish_(payload);
    } catch (const std::exception& e) {
        // Standard error, not the log: a record about a failed export must not
        // take the path that failed.
        std::cerr << "[log exporter] Dropped " << batch.size() << " record(s) for " << service_name_
                  << ": " << e.what() << '\n';
    }
}

}
