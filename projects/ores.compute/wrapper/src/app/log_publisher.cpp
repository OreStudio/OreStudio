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
#include "ores.compute.wrapper/app/log_publisher.hpp"
#include "ores.logging/logger.hpp"
#include "ores.nats/domain/wire_codec.hpp"
#include "ores.ore.core/log/engine_log.hpp"
#include "ores.telemetry.core/messaging/logs_protocol.hpp"
#include <fstream>
#include <iterator>
#include <string>
#include <vector>

namespace ores::compute::wrapper::app {

namespace {

using namespace ores::logging;

inline auto& log_publisher_lg() {
    static auto instance = ores::logging::make_logger("ores.compute.wrapper.app.log_publisher");
    return instance;
}

constexpr std::size_t batch_size = 200;

/*
 * The name every line the wrapper publishes carries as its source, whether it
 * came from the engine's own log or from the wrapper's. The store's service
 * filter reads this field, so one service is one name: the ORE log is the
 * wrapper's output, and the engine's file is named in the component instead.
 */
constexpr const char* service_source_name = "ores.compute.wrapper";

void publish_batch(ores::nats::service::client& nats,
                   ores::telemetry::messaging::publish_log_entries_request& req) {
    if (req.entries.empty())
        return;

    nats.publish(ores::telemetry::messaging::publish_log_entries_request::nats_subject,
                 ores::nats::default_wire_codec().encode(req));
    req.entries.clear();
}

} // namespace

void publish_ore_logs(ores::nats::service::client& nats,
                      const std::string& result_id,
                      const std::filesystem::path& job_dir) {
    const auto log_path = job_dir / "Output" / "log.txt";
    std::ifstream f(log_path);
    if (!f.is_open()) {
        ORES_LOG_SEV(log_publisher_lg(), debug) << "ORE log not found: " << log_path;
        return;
    }

    ores::telemetry::messaging::publish_log_entries_request req;
    req.source_name = service_source_name;
    req.tag = result_id;

    std::string text;
    text.assign(std::istreambuf_iterator<char>(f), std::istreambuf_iterator<char>());

    std::size_t parsed = 0;
    std::size_t skipped = 0;
    for (const auto& event : ores::ore::log::parse_engine_log_text(text, "log.txt")) {
        auto level = ores::ore::log::store_level_of(event);
        if (level.empty()) {
            ++skipped;
            continue;
        }
        ores::telemetry::messaging::publish_log_entry_item item;
        item.level = std::move(level);
        item.timestamp_ms = std::chrono::duration_cast<std::chrono::milliseconds>(
                                event.occurred_at->time_since_epoch())
                                .count();
        item.component = event.location;
        item.message = event.message;
        req.entries.push_back(std::move(item));
        ++parsed;

        if (req.entries.size() >= batch_size)
            publish_batch(nats, req);
    }
    publish_batch(nats, req);

    ORES_LOG_SEV(log_publisher_lg(), debug) << "Published " << parsed << " ORE log entries ("
                                            << skipped << " skipped) for result " << result_id;
}

void publish_engine_logs(ores::nats::service::client& nats,
                         const std::string& result_id,
                         const std::filesystem::path& job_dir) {
    const auto log_path = job_dir / "engine.log";
    std::ifstream f(log_path);
    if (!f.is_open()) {
        ORES_LOG_SEV(log_publisher_lg(), debug) << "Engine log not found: " << log_path;
        return;
    }

    ores::telemetry::messaging::publish_log_entries_request req;
    req.source_name = service_source_name;
    req.tag = result_id;

    // Base timestamp at job completion time; each line gets +1ms so that
    // relative ordering is preserved in the viewer.
    const auto base_ms = std::chrono::duration_cast<std::chrono::milliseconds>(
                             std::chrono::system_clock::now().time_since_epoch())
                             .count();

    std::size_t count = 0;
    std::string line;
    while (std::getline(f, line)) {
        if (line.empty())
            continue;
        ores::telemetry::messaging::publish_log_entry_item item;
        item.level = "info";
        item.timestamp_ms = base_ms + static_cast<std::int64_t>(count);
        item.component = "ores.compute.wrapper";
        item.message = line;
        req.entries.push_back(std::move(item));
        ++count;

        if (req.entries.size() >= batch_size)
            publish_batch(nats, req);
    }
    publish_batch(nats, req);

    ORES_LOG_SEV(log_publisher_lg(), debug)
        << "Published " << count << " engine log lines for result " << result_id;
}

} // namespace ores::compute::wrapper::app
