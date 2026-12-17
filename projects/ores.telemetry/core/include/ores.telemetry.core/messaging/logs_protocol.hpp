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
/**
 * AUTO-GENERATED FILE - DO NOT EDIT MANUALLY
 * Template: cpp_protocol.hpp.mustache
 * To modify, update the template and regenerate.
 */
#ifndef ORES_TELEMETRY_CORE_MESSAGING_LOGS_PROTOCOL_HPP
#define ORES_TELEMETRY_CORE_MESSAGING_LOGS_PROTOCOL_HPP

#include "ores.telemetry.core/domain/telemetry_source.hpp"
#include "ores.telemetry.core/export.hpp"
#include "ores.utility/codec/wire_fields.hpp"
#include "ores.utility/codec/wire_traits_fwd.hpp"
#include <boost/uuid/uuid.hpp>
#include <chrono>
#include <cstddef>
#include <cstdint>
#include <optional>
#include <span>
#include <string>
#include <string_view>
#include <tuple>
#include <vector>

namespace ores::telemetry::messaging {

/**
 * @brief A persisted telemetry log entry.
 */
struct telemetry_log_entry {
    /**
     * @brief Unique identifier for this log entry.
     */
    boost::uuids::uuid id;
    /**
     * @brief When the log was emitted by the source.
     */
    std::chrono::system_clock::time_point timestamp;
    /**
     * @brief Source type, client or server.
     */
    ores::telemetry::domain::telemetry_source source =
        ores::telemetry::domain::telemetry_source::client;
    /**
     * @brief Name of the source application, for example @c ores.shell.
     */
    std::string source_name;
    /**
     * @brief Session identifier for client logs.
     */
    std::optional<boost::uuids::uuid> session_id;
    /**
     * @brief Account identifier for authenticated logs.
     */
    std::optional<boost::uuids::uuid> account_id;
    /**
     * @brief Log severity level.
     */
    std::string level = "info";
    /**
     * @brief Logger or component that emitted this log.
     */
    std::string component;
    /**
     * @brief The log message.
     */
    std::string message;
    /**
     * @brief Optional tag for filtering.
     */
    std::string tag;
    /**
     * @brief Server receipt timestamp.
     */
    std::chrono::system_clock::time_point recorded_at;

    friend bool operator==(const telemetry_log_entry&, const telemetry_log_entry&) = default;
};

/**
 * @brief Query parameters for retrieving telemetry logs.
 *
 * All filter fields are optional, and multiple filters combine with AND
 * logic.
 */
struct telemetry_query {
    /**
     * @brief Start of the time range, inclusive.
     */
    std::chrono::system_clock::time_point start_time;
    /**
     * @brief End of the time range, exclusive.
     */
    std::chrono::system_clock::time_point end_time;
    /**
     * @brief Filter by source type, client or server.
     */
    std::optional<ores::telemetry::domain::telemetry_source> source;
    /**
     * @brief Filter by one or more source application names. Empty means no filter.
     */
    std::vector<std::string> source_names;
    /**
     * @brief Filter by session identifier.
     */
    std::optional<boost::uuids::uuid> session_id;
    /**
     * @brief Filter by account identifier.
     */
    std::optional<boost::uuids::uuid> account_id;
    /**
     * @brief Filter by log level.
     */
    std::optional<std::string> level;
    /**
     * @brief Filter by minimum log level.
     */
    std::optional<std::string> min_level;
    /**
     * @brief Filter by component name.
     */
    std::optional<std::string> component;
    /**
     * @brief Filter by tag.
     */
    std::optional<std::string> tag;
    /**
     * @brief Search text in the message body.
     */
    std::optional<std::string> message_contains;
    /**
     * @brief Maximum number of results to return.
     */
    std::uint32_t limit = 1000;
    /**
     * @brief Number of results to skip, for pagination.
     */
    std::uint32_t offset = 0;

    friend bool operator==(const telemetry_query&, const telemetry_query&) = default;
};

/**
 * @brief Asks for the log entries a filter selects.
 */
struct get_telemetry_logs_request {
    using response_type = struct get_telemetry_logs_response;
    static constexpr std::string_view nats_subject = "telemetry.v1.logs.list";
    /**
     * @brief Whether the caller must have established a session first.
     *
     * An operation that produces the session cannot present one, so a client
     * reads this rather than assuming every call carries a token.
     */
    static constexpr bool requires_session = true;
    /**
     * @brief The time range and filters the read applies.
     */
    telemetry_query query;

    friend bool operator==(const get_telemetry_logs_request&,
                           const get_telemetry_logs_request&) = default;
};

/**
 * @brief The log entries the filter selected.
 */
struct get_telemetry_logs_response {
    /**
     * @brief Whether the entries were read.
     */
    bool success = false;
    /**
     * @brief Why they were not, when they were not.
     */
    std::string message;
    /**
     * @brief The entries the read returned.
     */
    std::vector<telemetry_log_entry> entries;
    /**
     * @brief How many entries the filter matches in total.
     */
    std::uint64_t total_count = 0;

    friend bool operator==(const get_telemetry_logs_response&,
                           const get_telemetry_logs_response&) = default;
};

/**
 * @brief Asks for the entries a filter selects, counted per time bucket and level.
 *
 * The read serves the whole installation and needs the permission that
 * logs.list needs. The query's limit and offset are ignored: the reply states
 * every bucket of the range. The range widens to whole buckets counted from the
 * Unix epoch, so two reads of the same bucket width share an axis. A range that
 * needs more than 5000 buckets is refused, so the caller widens the bucket and
 * never pulls raw rows.
 */
struct get_telemetry_logs_histogram_request {
    using response_type = struct get_telemetry_logs_histogram_response;
    static constexpr std::string_view nats_subject = "telemetry.v1.logs.histogram";
    /**
     * @brief Whether the caller must have established a session first.
     *
     * An operation that produces the session cannot present one, so a client
     * reads this rather than assuming every call carries a token.
     */
    static constexpr bool requires_session = true;
    /**
     * @brief The time range and filters the read applies.
     */
    telemetry_query query;
    /**
     * @brief Width of a bucket in seconds.
     */
    int bucket_seconds = 60;

    friend bool operator==(const get_telemetry_logs_histogram_request&,
                           const get_telemetry_logs_histogram_request&) = default;
};

/**
 * @brief The entries of the range, counted per bucket and level.
 *
 * Bucket i starts at start_time plus i times bucket_seconds, so the axis is
 * implicit and every column has bucket_count entries. Every bucket is a
 * measurement, including one that holds no entry, so no column marks a gap.
 * The levels are the four the store names, and other_count holds every other
 * word, such as trace. The columns of a bucket add up to its entries, which is
 * the height a chart scales.
 */
struct get_telemetry_logs_histogram_response {
    /**
     * @brief Whether the histogram was read.
     */
    bool success = false;
    /**
     * @brief Why it was not, when it was not.
     */
    std::string message;
    /**
     * @brief ISO-8601 start of the first bucket.
     */
    std::chrono::system_clock::time_point start_time;
    /**
     * @brief Width of a bucket in seconds.
     */
    int bucket_seconds = 0;
    /**
     * @brief Number of buckets, and the length of every column.
     */
    int bucket_count = 0;
    /**
     * @brief Entries at level error, per bucket.
     */
    std::vector<int> error_count;
    /**
     * @brief Entries at level warn, per bucket.
     */
    std::vector<int> warn_count;
    /**
     * @brief Entries at level info, per bucket.
     */
    std::vector<int> info_count;
    /**
     * @brief Entries at level debug, per bucket.
     */
    std::vector<int> debug_count;
    /**
     * @brief Entries at every other level, such as trace, per bucket.
     */
    std::vector<int> other_count;

    friend bool operator==(const get_telemetry_logs_histogram_response&,
                           const get_telemetry_logs_histogram_response&) = default;
};

/**
 * @brief A single log entry for the fire-and-forget publish protocol.
 */
struct publish_log_entry_item {
    /**
     * @brief Log severity level.
     */
    std::string level;
    /**
     * @brief When the log was emitted, in milliseconds since the epoch.
     */
    std::int64_t timestamp_ms = 0;
    /**
     * @brief Logger or component that emitted this log.
     */
    std::string component;
    /**
     * @brief The log message.
     */
    std::string message;

    friend bool operator==(const publish_log_entry_item&, const publish_log_entry_item&) = default;
};

/**
 * @brief Publishes a batch of log entries, fire-and-forget.
 *
 * A wrapper node publishes it to ingest engine logs into the telemetry
 * store. It carries no response, so the publisher does not wait for one.
 */
struct publish_log_entries_request {
    static constexpr std::string_view nats_subject = "telemetry.v1.ops.publish_log_entries";
    /**
     * @brief Whether the caller must have established a session first.
     *
     * An operation that produces the session cannot present one, so a client
     * reads this rather than assuming every call carries a token.
     */
    static constexpr bool requires_session = false;
    /**
     * @brief Name of the source application that emitted the entries.
     */
    std::string source_name;
    /**
     * @brief Tag applied to every entry in the batch.
     */
    std::string tag;
    /**
     * @brief The entries the batch carries.
     */
    std::vector<publish_log_entry_item> entries;

    friend bool operator==(const publish_log_entries_request&,
                           const publish_log_entries_request&) = default;
};

/**
 * @brief The members of telemetry_log_entry, named as the wire names them and in the order
 * the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<telemetry_log_entry>) {
    return ::ores::utility::codec::field_list{
        ::ores::utility::codec::field{"id", &telemetry_log_entry::id},
        ::ores::utility::codec::field{"timestamp", &telemetry_log_entry::timestamp},
        ::ores::utility::codec::field{"source", &telemetry_log_entry::source},
        ::ores::utility::codec::field{"source_name", &telemetry_log_entry::source_name},
        ::ores::utility::codec::field{"session_id", &telemetry_log_entry::session_id},
        ::ores::utility::codec::field{"account_id", &telemetry_log_entry::account_id},
        ::ores::utility::codec::field{"level", &telemetry_log_entry::level},
        ::ores::utility::codec::field{"component", &telemetry_log_entry::component},
        ::ores::utility::codec::field{"message", &telemetry_log_entry::message},
        ::ores::utility::codec::field{"tag", &telemetry_log_entry::tag},
        ::ores::utility::codec::field{"recorded_at", &telemetry_log_entry::recorded_at},
    };
}

/**
 * @brief The members of telemetry_query, named as the wire names them and in the order
 * the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<telemetry_query>) {
    return ::ores::utility::codec::field_list{
        ::ores::utility::codec::field{"start_time", &telemetry_query::start_time},
        ::ores::utility::codec::field{"end_time", &telemetry_query::end_time},
        ::ores::utility::codec::field{"source", &telemetry_query::source},
        ::ores::utility::codec::field{"source_names", &telemetry_query::source_names},
        ::ores::utility::codec::field{"session_id", &telemetry_query::session_id},
        ::ores::utility::codec::field{"account_id", &telemetry_query::account_id},
        ::ores::utility::codec::field{"level", &telemetry_query::level},
        ::ores::utility::codec::field{"min_level", &telemetry_query::min_level},
        ::ores::utility::codec::field{"component", &telemetry_query::component},
        ::ores::utility::codec::field{"tag", &telemetry_query::tag},
        ::ores::utility::codec::field{"message_contains", &telemetry_query::message_contains},
        ::ores::utility::codec::field{"limit", &telemetry_query::limit},
        ::ores::utility::codec::field{"offset", &telemetry_query::offset},
    };
}

/**
 * @brief The members of get_telemetry_logs_request, named as the wire names them and in the order
 * the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<get_telemetry_logs_request>) {
    return ::ores::utility::codec::field_list{
        ::ores::utility::codec::field{"query", &get_telemetry_logs_request::query},
    };
}

/**
 * @brief The members of get_telemetry_logs_response, named as the wire names them and in the order
 * the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<get_telemetry_logs_response>) {
    return ::ores::utility::codec::field_list{
        ::ores::utility::codec::field{"success", &get_telemetry_logs_response::success},
        ::ores::utility::codec::field{"message", &get_telemetry_logs_response::message},
        ::ores::utility::codec::field{"entries", &get_telemetry_logs_response::entries},
        ::ores::utility::codec::field{"total_count", &get_telemetry_logs_response::total_count},
    };
}

/**
 * @brief The members of get_telemetry_logs_histogram_request, named as the wire names them and in
 * the order the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<get_telemetry_logs_histogram_request>) {
    return ::ores::utility::codec::field_list{
        ::ores::utility::codec::field{"query", &get_telemetry_logs_histogram_request::query},
        ::ores::utility::codec::field{"bucket_seconds",
                                      &get_telemetry_logs_histogram_request::bucket_seconds},
    };
}

/**
 * @brief The members of get_telemetry_logs_histogram_response, named as the wire names them and in
 * the order the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto
wire_fields(std::type_identity<get_telemetry_logs_histogram_response>) {
    return ::ores::utility::codec::field_list{
        ::ores::utility::codec::field{"success", &get_telemetry_logs_histogram_response::success},
        ::ores::utility::codec::field{"message", &get_telemetry_logs_histogram_response::message},
        ::ores::utility::codec::field{"start_time",
                                      &get_telemetry_logs_histogram_response::start_time},
        ::ores::utility::codec::field{"bucket_seconds",
                                      &get_telemetry_logs_histogram_response::bucket_seconds},
        ::ores::utility::codec::field{"bucket_count",
                                      &get_telemetry_logs_histogram_response::bucket_count},
        ::ores::utility::codec::field{"error_count",
                                      &get_telemetry_logs_histogram_response::error_count},
        ::ores::utility::codec::field{"warn_count",
                                      &get_telemetry_logs_histogram_response::warn_count},
        ::ores::utility::codec::field{"info_count",
                                      &get_telemetry_logs_histogram_response::info_count},
        ::ores::utility::codec::field{"debug_count",
                                      &get_telemetry_logs_histogram_response::debug_count},
        ::ores::utility::codec::field{"other_count",
                                      &get_telemetry_logs_histogram_response::other_count},
    };
}

/**
 * @brief The members of publish_log_entry_item, named as the wire names them and in the order
 * the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<publish_log_entry_item>) {
    return ::ores::utility::codec::field_list{
        ::ores::utility::codec::field{"level", &publish_log_entry_item::level},
        ::ores::utility::codec::field{"timestamp_ms", &publish_log_entry_item::timestamp_ms},
        ::ores::utility::codec::field{"component", &publish_log_entry_item::component},
        ::ores::utility::codec::field{"message", &publish_log_entry_item::message},
    };
}

/**
 * @brief The members of publish_log_entries_request, named as the wire names them and in the order
 * the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<publish_log_entries_request>) {
    return ::ores::utility::codec::field_list{
        ::ores::utility::codec::field{"source_name", &publish_log_entries_request::source_name},
        ::ores::utility::codec::field{"tag", &publish_log_entries_request::tag},
        ::ores::utility::codec::field{"entries", &publish_log_entries_request::entries},
    };
}

}
namespace ores::utility::codec {

template <>
struct ORES_TELEMETRY_CORE_EXPORT wire_traits<ores::telemetry::messaging::telemetry_log_entry> {
    static constexpr bool is_generated = true;

    static std::string write_json(const ores::telemetry::messaging::telemetry_log_entry& v);
    static ores::telemetry::messaging::telemetry_log_entry read_json(std::string_view text);
    static std::string write_msgpack(const ores::telemetry::messaging::telemetry_log_entry& v);
    static ores::telemetry::messaging::telemetry_log_entry
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_TELEMETRY_CORE_EXPORT wire_traits<ores::telemetry::messaging::telemetry_query> {
    static constexpr bool is_generated = true;

    static std::string write_json(const ores::telemetry::messaging::telemetry_query& v);
    static ores::telemetry::messaging::telemetry_query read_json(std::string_view text);
    static std::string write_msgpack(const ores::telemetry::messaging::telemetry_query& v);
    static ores::telemetry::messaging::telemetry_query
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_TELEMETRY_CORE_EXPORT
    wire_traits<ores::telemetry::messaging::get_telemetry_logs_request> {
    static constexpr bool is_generated = true;

    static std::string write_json(const ores::telemetry::messaging::get_telemetry_logs_request& v);
    static ores::telemetry::messaging::get_telemetry_logs_request read_json(std::string_view text);
    static std::string
    write_msgpack(const ores::telemetry::messaging::get_telemetry_logs_request& v);
    static ores::telemetry::messaging::get_telemetry_logs_request
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_TELEMETRY_CORE_EXPORT
    wire_traits<ores::telemetry::messaging::get_telemetry_logs_response> {
    static constexpr bool is_generated = true;

    static std::string write_json(const ores::telemetry::messaging::get_telemetry_logs_response& v);
    static ores::telemetry::messaging::get_telemetry_logs_response read_json(std::string_view text);
    static std::string
    write_msgpack(const ores::telemetry::messaging::get_telemetry_logs_response& v);
    static ores::telemetry::messaging::get_telemetry_logs_response
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_TELEMETRY_CORE_EXPORT
    wire_traits<ores::telemetry::messaging::get_telemetry_logs_histogram_request> {
    static constexpr bool is_generated = true;

    static std::string
    write_json(const ores::telemetry::messaging::get_telemetry_logs_histogram_request& v);
    static ores::telemetry::messaging::get_telemetry_logs_histogram_request
    read_json(std::string_view text);
    static std::string
    write_msgpack(const ores::telemetry::messaging::get_telemetry_logs_histogram_request& v);
    static ores::telemetry::messaging::get_telemetry_logs_histogram_request
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_TELEMETRY_CORE_EXPORT
    wire_traits<ores::telemetry::messaging::get_telemetry_logs_histogram_response> {
    static constexpr bool is_generated = true;

    static std::string
    write_json(const ores::telemetry::messaging::get_telemetry_logs_histogram_response& v);
    static ores::telemetry::messaging::get_telemetry_logs_histogram_response
    read_json(std::string_view text);
    static std::string
    write_msgpack(const ores::telemetry::messaging::get_telemetry_logs_histogram_response& v);
    static ores::telemetry::messaging::get_telemetry_logs_histogram_response
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_TELEMETRY_CORE_EXPORT wire_traits<ores::telemetry::messaging::publish_log_entry_item> {
    static constexpr bool is_generated = true;

    static std::string write_json(const ores::telemetry::messaging::publish_log_entry_item& v);
    static ores::telemetry::messaging::publish_log_entry_item read_json(std::string_view text);
    static std::string write_msgpack(const ores::telemetry::messaging::publish_log_entry_item& v);
    static ores::telemetry::messaging::publish_log_entry_item
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_TELEMETRY_CORE_EXPORT
    wire_traits<ores::telemetry::messaging::publish_log_entries_request> {
    static constexpr bool is_generated = true;

    static std::string write_json(const ores::telemetry::messaging::publish_log_entries_request& v);
    static ores::telemetry::messaging::publish_log_entries_request read_json(std::string_view text);
    static std::string
    write_msgpack(const ores::telemetry::messaging::publish_log_entries_request& v);
    static ores::telemetry::messaging::publish_log_entries_request
    read_msgpack(std::span<const std::byte> data);
};
}


#endif
