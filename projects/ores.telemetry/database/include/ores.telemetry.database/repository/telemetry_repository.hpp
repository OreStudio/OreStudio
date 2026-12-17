/* -*- mode: c++; tab-width: 4; indent-tabs-mode: nil; c-basic-offset: 4 -*-
 *
 * Copyright (C) 2025 Marco Craveiro <marco.craveiro@gmail.com>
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
#ifndef ORES_TELEMETRY_REPOSITORY_TELEMETRY_REPOSITORY_HPP
#define ORES_TELEMETRY_REPOSITORY_TELEMETRY_REPOSITORY_HPP

#include "ores.database/domain/context_fwd.hpp"
#include "ores.logging/logger.hpp"
#include "ores.telemetry.core/domain/telemetry_batch.hpp"
#include "ores.telemetry.core/domain/telemetry_stats.hpp"
#include "ores.telemetry.core/messaging/logs_protocol.hpp"
#include "ores.telemetry.core/messaging/nats_samples_protocol.hpp"
#include "ores.telemetry.core/messaging/service_samples_protocol.hpp"
#include "ores.telemetry.database/export.hpp"
#include <boost/uuid/uuid.hpp>
#include <chrono>
#include <optional>
#include <string>
#include <vector>

namespace ores::telemetry::database::repository {

/**
 * @brief How recent a heartbeat must be for its instance to count as running.
 */
inline constexpr std::chrono::minutes service_running_window{2};

/**
 * @brief The entries a query selects, counted per time bucket and level.
 *
 * The axis is regular: bucket i starts at start plus i times bucket_seconds,
 * and every column holds bucket_count entries. Every bucket is a measurement,
 * including one that holds no entry, so a zero is a zero and never a gap.
 */
struct telemetry_log_histogram {
    std::chrono::system_clock::time_point start;
    int bucket_seconds = 0;
    int bucket_count = 0;
    std::vector<int> error_count;
    std::vector<int> warn_count;
    std::vector<int> info_count;
    std::vector<int> debug_count;
    std::vector<int> other_count;
};

/**
 * @brief Repository for telemetry log persistence and querying.
 *
 * Handles CRUD operations for telemetry log records stored in a TimescaleDB
 * hypertable. Supports time-range queries and statistics aggregation.
 */
class ORES_TELEMETRY_DATABASE_EXPORT telemetry_repository {
private:
    inline static std::string_view logger_name = "ores.telemetry.repository.telemetry_repository";

    [[nodiscard]] static auto& lg() {
        using namespace ores::logging;
        static auto instance = make_logger(logger_name);
        return instance;
    }

public:
    using context = ores::database::context;

    /**
     * @brief Returns the insert statement the repository writes.
     */
    std::string sql();

    /**
     * @brief Creates a single log entry.
     */
    void create(const context& ctx, const messaging::telemetry_log_entry& entry);

    /**
     * @brief Creates multiple log entries in a batch.
     *
     * More efficient than individual inserts for bulk operations.
     *
     * @return Number of entries successfully inserted.
     */
    std::size_t create_batch(const context& ctx, const domain::telemetry_batch& batch);

    /**
     * @brief Queries log entries with filters.
     */
    std::vector<messaging::telemetry_log_entry> query(const context& ctx,
                                                      const messaging::telemetry_query& q);

    /**
     * @brief Counts log entries matching a query.
     *
     * Useful for pagination.
     */
    std::uint64_t count(const context& ctx, const messaging::telemetry_query& q);

    /**
     * @brief Counts the entries a query selects, per time bucket and level.
     *
     * The count happens in the database and answers one column per level,
     * never the rows: a 24 hour range at an hour bucket is a few dozen numbers,
     * and the table is never pulled into the service. The range widens to whole
     * buckets from the Unix epoch, so two reads of the same bucket width share
     * an axis, and a range that needs more than 5000 buckets is refused. The
     * query's limit and offset are ignored: the reply states every bucket.
     */
    telemetry_log_histogram
    histogram(const context& ctx, const messaging::telemetry_query& q, int bucket_seconds);

    /**
     * @brief Reads logs for a specific session.
     *
     * @param ctx The database context
     * @param session_id The session UUID
     * @param limit Maximum number of logs to return
     * @return Logs ordered by timestamp descending (newest first)
     */
    std::vector<messaging::telemetry_log_entry> read_by_session(
        const context& ctx, const boost::uuids::uuid& session_id, std::uint32_t limit = 1000);

    /**
     * @brief Reads logs for a specific account.
     *
     * @param ctx The database context
     * @param account_id The account UUID
     * @param start Start of time range
     * @param end End of time range
     * @param limit Maximum number of logs to return
     */
    std::vector<messaging::telemetry_log_entry>
    read_by_account(const context& ctx,
                    const boost::uuids::uuid& account_id,
                    const std::chrono::system_clock::time_point& start,
                    const std::chrono::system_clock::time_point& end,
                    std::uint32_t limit = 1000);

    /**
     * @brief Reads hourly statistics.
     */
    std::vector<domain::telemetry_stats> read_hourly_stats(const context& ctx,
                                                           const domain::telemetry_stats_query& q);

    /**
     * @brief Reads daily statistics.
     */
    std::vector<domain::telemetry_stats> read_daily_stats(const context& ctx,
                                                          const domain::telemetry_stats_query& q);

    /**
     * @brief Gets a summary of telemetry activity.
     *
     * @param ctx The database context
     * @param hours Number of hours to include (default: 24)
     */
    domain::telemetry_summary get_summary(const context& ctx, std::uint32_t hours = 24);

    /**
     * @brief Counts error logs in the last N hours for a source.
     *
     * Useful for monitoring and alerting.
     *
     * @param ctx The database context
     */
    std::uint64_t
    count_errors(const context& ctx, const std::string& source_name, std::uint32_t hours = 1);

    /**
     * @brief Deletes logs older than the specified retention period.
     *
     * Note: With TimescaleDB, this is typically handled by retention
     * policies. This method is for manual cleanup or non-TimescaleDB
     * deployments.
     *
     * @param ctx The database context
     * @param older_than Delete logs older than this timestamp
     * @return Number of logs deleted
     */
    std::uint64_t delete_old_logs(const context& ctx,
                                  const std::chrono::system_clock::time_point& older_than);

    /**
     * @brief Inserts a single NATS server-level metrics sample.
     */
    void insert_server_sample(const context& ctx, const messaging::nats_server_sample& sample);

    /**
     * @brief Inserts a batch of NATS per-stream metrics samples.
     */
    void insert_stream_samples(const context& ctx,
                               const std::vector<messaging::nats_stream_sample>& samples);

    /**
     * @brief Queries NATS server samples within a time range.
     */
    std::vector<messaging::nats_server_sample>
    query_server_samples(const context& ctx, const messaging::nats_server_samples_query& q);

    /**
     * @brief Queries NATS stream samples within a time range.
     */
    std::vector<messaging::nats_stream_sample>
    query_stream_samples(const context& ctx, const messaging::nats_stream_samples_query& q);

    /**
     * @brief Inserts a single service heartbeat sample.
     *
     * Called by the telemetry service each time it receives a heartbeat
     * publish from a domain service.
     */
    void insert_service_sample(const context& ctx, const messaging::service_sample& sample);

    /**
     * @brief Returns the latest heartbeat per (service_name, instance_id).
     *
     * Used by the service dashboard to determine which services are
     * currently running and when they were last seen.
     */
    std::vector<messaging::service_sample> list_service_samples(const context& ctx);

    /**
     * @brief Returns the services roster: every expected instance and its
     * state as of @p now.
     *
     * One slot per expected instance, ordered by service name and then slot.
     * A slot whose instance reported within service_running_window of @p now
     * is running, one that reported earlier is lost, and one no instance
     * fills is missing.
     */
    std::vector<messaging::service_roster_slot>
    list_service_roster(const context& ctx, std::chrono::system_clock::time_point now);

    /**
     * @brief Reads one catalogue entry with the rows the registry states for it.
     */
    std::optional<messaging::service_details> service_details(const context& ctx,
                                                              const std::string& service_name);

    /**
     * @brief Every catalogue entry, ordered by the name a person reads.
     */
    std::vector<messaging::service_summary> service_catalogue(const context& ctx);
};

}

#endif
