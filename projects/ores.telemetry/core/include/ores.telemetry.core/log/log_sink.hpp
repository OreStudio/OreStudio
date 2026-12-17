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
#ifndef ORES_TELEMETRY_CORE_LOG_LOG_SINK_HPP
#define ORES_TELEMETRY_CORE_LOG_LOG_SINK_HPP

#include "ores.nats/service/client.hpp"
#include "ores.telemetry.core/export.hpp"
#include "ores.telemetry.core/log/log_exporter.hpp"
#include "ores.telemetry.core/log/telemetry_sink_backend.hpp"
#include <boost/shared_ptr.hpp>
#include <memory>
#include <optional>
#include <string_view>

namespace ores::telemetry::log {

class log_sink;

/**
 * @brief Whether a service should send its records to the telemetry store.
 *
 * Two answers refuse: a configuration that did not ask for telemetry logs, and
 * the telemetry service itself. The second exists because ingestion writes
 * through the database pool, whose threads log outside the guard that marks
 * telemetry's own records, so a batch there would beget a batch forever.
 *
 * @param service_name The name the store would file the records under.
 */
[[nodiscard]] ORES_TELEMETRY_CORE_EXPORT bool exports_logs(std::string_view service_name);

/**
 * @brief Sends this process's log records to the telemetry store, if asked to.
 *
 * The sink is installed on the client it was given, so its life nests inside
 * that client's: the caller stops it before the client drains. Records that
 * telemetry code marks as its own never reach it, and the telemetry service
 * itself is refused, because its own ingestion would feed back through
 * database threads that no thread-scoped guard reaches.
 *
 * Returns nothing when the running configuration did not ask for telemetry
 * logs, or when @p service_name is the telemetry service. Nothing is allocated
 * and no thread starts in that case, so a process that did not ask pays
 * nothing.
 *
 * @param nats The connected client the records travel on.
 * @param service_name The name the store files the records under.
 */
[[nodiscard]] ORES_TELEMETRY_CORE_EXPORT std::optional<log_sink>
install_log_sink(ores::nats::service::client& nats, std::string_view service_name);

/**
 * @brief A process's telemetry log sink, and the exporter that drains it.
 */
class ORES_TELEMETRY_CORE_EXPORT log_sink final {
public:
    log_sink(log_sink&&) noexcept;
    log_sink& operator=(log_sink&&) noexcept;
    ~log_sink();

    log_sink(const log_sink&) = delete;
    log_sink& operator=(const log_sink&) = delete;

    /**
     * @brief Detaches the sink, publishes what it holds, and stops the exporter.
     *
     * Call it before the client the sink publishes on drains, or the last
     * batch has nowhere to go. Safe to call more than once; the destructor
     * calls it.
     */
    void stop_and_flush();

private:
    friend std::optional<log_sink> install_log_sink(ores::nats::service::client& nats,
                                                    std::string_view service_name);

    log_sink(std::unique_ptr<log_exporter> exporter, boost::shared_ptr<telemetry_sink> sink);

    std::unique_ptr<log_exporter> exporter_;
    boost::shared_ptr<telemetry_sink> sink_;
};

}

#endif
