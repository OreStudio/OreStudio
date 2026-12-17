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
#ifndef ORES_REFDATA_API_MESSAGING_CALENDAR_MATERIALISATION_PROTOCOL_HPP
#define ORES_REFDATA_API_MESSAGING_CALENDAR_MATERIALISATION_PROTOCOL_HPP

#include "ores.refdata.api/export.hpp"
#include "ores.utility/codec/wire_fields.hpp"
#include "ores.utility/codec/wire_traits_fwd.hpp"
#include <chrono>
#include <cstddef>
#include <cstdint>
#include <optional>
#include <span>
#include <string>
#include <string_view>
#include <tuple>
#include <vector>

namespace ores::refdata::messaging {

/**
 * @brief On-demand "regenerate up to <year>" command for calendar_dates.
 *
 * Extends (never rewrites below the existing watermark) a single
 * calendar's materialised calendar_dates, or every calendar's, up to
 * end_year. No cron job triggers this -- it is user- or save-action-
 * triggered only.
 */
struct regenerate_calendar_dates_request {
    using response_type = struct regenerate_calendar_dates_response;
    static constexpr std::string_view nats_subject = "refdata.v1.ops.regenerate_calendar_dates";
    /**
     * @brief Whether the caller must have established a session first.
     *
     * An operation that produces the session cannot present one, so a client
     * reads this rather than assuming every call carries a token.
     */
    static constexpr bool requires_session = true;
    std::optional<std::string> calendar_code;
    std::optional<int> end_year;
    bool in_use_only = false;

    friend bool operator==(const regenerate_calendar_dates_request&,
                           const regenerate_calendar_dates_request&) = default;
};

struct regenerate_calendar_dates_response {
    bool success = false;
    std::string message;
    std::uint64_t rows_written = 0;

    friend bool operator==(const regenerate_calendar_dates_response&,
                           const regenerate_calendar_dates_response&) = default;
};

/**
 * @brief Removes a tenant's copies of the days the installation owns.
 *
 * The days of a calendar the installation owns are held once, in the system
 * tenant, and every tenant reads them there. A tenant that was provisioned
 * before that rule keeps its own rows for the same calendar, and the party read
 * prefers them, so they mask the installation's later days. This command removes
 * the caller's rows for each such calendar and leaves the installation's copy
 * alone. A calendar the caller owns is not touched: its days are its own.
 *
 * It is idempotent: a second run finds nothing to remove. The delete policy of
 * the table confines it to the caller's tenant, so a tenant purges only its own
 * copies.
 */
struct purge_calendar_date_copies_request {
    using response_type = struct purge_calendar_date_copies_response;
    static constexpr std::string_view nats_subject = "refdata.v1.ops.purge_calendar_date_copies";
    /**
     * @brief Whether the caller must have established a session first.
     *
     * An operation that produces the session cannot present one, so a client
     * reads this rather than assuming every call carries a token.
     */
    static constexpr bool requires_session = true;
    std::optional<std::string> calendar_code;

    friend bool operator==(const purge_calendar_date_copies_request&,
                           const purge_calendar_date_copies_request&) = default;
};

struct purge_calendar_date_copies_response {
    bool success = false;
    std::string message;
    std::uint64_t rows_removed = 0;
    std::uint64_t calendars_purged = 0;

    friend bool operator==(const purge_calendar_date_copies_response&,
                           const purge_calendar_date_copies_response&) = default;
};

/**
 * @brief The days of one calendar that a write changed: those from
 * first_date to last_date that it wrote or removed.
 */
struct calendar_days_change {
    std::string calendar_code;
    std::chrono::year_month_day first_date;
    std::chrono::year_month_day last_date;

    friend bool operator==(const calendar_days_change&, const calendar_days_change&) = default;
};

/**
 * @brief Tells the services that read calendars that materialised days
 * changed.
 *
 * Refdata sends one notice for each command that writes or removes days, and
 * names in it each calendar the command changed, once, with the span of days
 * it changed. A notice names at most 1,000 calendars; a
 * command that changes more sends several.
 *
 * A change to a day of the system tenant changes what every tenant reads
 * that holds no days of its own for that calendar.
 *
 * It is a plain NATS notice with no persistence, and it is lost if no
 * service listens.
 */
struct calendar_days_changed_event {
    static constexpr std::string_view nats_subject = "refdata.v1.events.calendar_dates.updated";
    /**
     * @brief Whether the caller must have established a session first.
     *
     * An operation that produces the session cannot present one, so a client
     * reads this rather than assuming every call carries a token.
     */
    static constexpr bool requires_session = false;
    std::string tenant_id;
    std::chrono::system_clock::time_point changed_at;
    std::vector<calendar_days_change> changes;

    friend bool operator==(const calendar_days_changed_event&,
                           const calendar_days_changed_event&) = default;
};

/**
 * @brief The members of regenerate_calendar_dates_request, named as the wire names them and in the
 * order the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<regenerate_calendar_dates_request>) {
    return ::ores::utility::codec::field_list{
        ::ores::utility::codec::field{"calendar_code",
                                      &regenerate_calendar_dates_request::calendar_code},
        ::ores::utility::codec::field{"end_year", &regenerate_calendar_dates_request::end_year},
        ::ores::utility::codec::field{"in_use_only",
                                      &regenerate_calendar_dates_request::in_use_only},
    };
}

/**
 * @brief The members of regenerate_calendar_dates_response, named as the wire names them and in the
 * order the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<regenerate_calendar_dates_response>) {
    return ::ores::utility::codec::field_list{
        ::ores::utility::codec::field{"success", &regenerate_calendar_dates_response::success},
        ::ores::utility::codec::field{"message", &regenerate_calendar_dates_response::message},
        ::ores::utility::codec::field{"rows_written",
                                      &regenerate_calendar_dates_response::rows_written},
    };
}

/**
 * @brief The members of purge_calendar_date_copies_request, named as the wire names them and in the
 * order the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<purge_calendar_date_copies_request>) {
    return ::ores::utility::codec::field_list{
        ::ores::utility::codec::field{"calendar_code",
                                      &purge_calendar_date_copies_request::calendar_code},
    };
}

/**
 * @brief The members of purge_calendar_date_copies_response, named as the wire names them and in
 * the order the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<purge_calendar_date_copies_response>) {
    return ::ores::utility::codec::field_list{
        ::ores::utility::codec::field{"success", &purge_calendar_date_copies_response::success},
        ::ores::utility::codec::field{"message", &purge_calendar_date_copies_response::message},
        ::ores::utility::codec::field{"rows_removed",
                                      &purge_calendar_date_copies_response::rows_removed},
        ::ores::utility::codec::field{"calendars_purged",
                                      &purge_calendar_date_copies_response::calendars_purged},
    };
}

/**
 * @brief The members of calendar_days_change, named as the wire names them and in the order
 * the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<calendar_days_change>) {
    return ::ores::utility::codec::field_list{
        ::ores::utility::codec::field{"calendar_code", &calendar_days_change::calendar_code},
        ::ores::utility::codec::field{"first_date", &calendar_days_change::first_date},
        ::ores::utility::codec::field{"last_date", &calendar_days_change::last_date},
    };
}

/**
 * @brief The members of calendar_days_changed_event, named as the wire names them and in the order
 * the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<calendar_days_changed_event>) {
    return ::ores::utility::codec::field_list{
        ::ores::utility::codec::field{"tenant_id", &calendar_days_changed_event::tenant_id},
        ::ores::utility::codec::field{"changed_at", &calendar_days_changed_event::changed_at},
        ::ores::utility::codec::field{"changes", &calendar_days_changed_event::changes},
    };
}

}
namespace ores::utility::codec {

template <>
struct ORES_REFDATA_API_EXPORT
    wire_traits<ores::refdata::messaging::regenerate_calendar_dates_request> {
    static constexpr bool is_generated = true;

    static std::string
    write_json(const ores::refdata::messaging::regenerate_calendar_dates_request& v);
    static ores::refdata::messaging::regenerate_calendar_dates_request
    read_json(std::string_view text);
    static std::string
    write_msgpack(const ores::refdata::messaging::regenerate_calendar_dates_request& v);
    static ores::refdata::messaging::regenerate_calendar_dates_request
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_REFDATA_API_EXPORT
    wire_traits<ores::refdata::messaging::regenerate_calendar_dates_response> {
    static constexpr bool is_generated = true;

    static std::string
    write_json(const ores::refdata::messaging::regenerate_calendar_dates_response& v);
    static ores::refdata::messaging::regenerate_calendar_dates_response
    read_json(std::string_view text);
    static std::string
    write_msgpack(const ores::refdata::messaging::regenerate_calendar_dates_response& v);
    static ores::refdata::messaging::regenerate_calendar_dates_response
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_REFDATA_API_EXPORT
    wire_traits<ores::refdata::messaging::purge_calendar_date_copies_request> {
    static constexpr bool is_generated = true;

    static std::string
    write_json(const ores::refdata::messaging::purge_calendar_date_copies_request& v);
    static ores::refdata::messaging::purge_calendar_date_copies_request
    read_json(std::string_view text);
    static std::string
    write_msgpack(const ores::refdata::messaging::purge_calendar_date_copies_request& v);
    static ores::refdata::messaging::purge_calendar_date_copies_request
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_REFDATA_API_EXPORT
    wire_traits<ores::refdata::messaging::purge_calendar_date_copies_response> {
    static constexpr bool is_generated = true;

    static std::string
    write_json(const ores::refdata::messaging::purge_calendar_date_copies_response& v);
    static ores::refdata::messaging::purge_calendar_date_copies_response
    read_json(std::string_view text);
    static std::string
    write_msgpack(const ores::refdata::messaging::purge_calendar_date_copies_response& v);
    static ores::refdata::messaging::purge_calendar_date_copies_response
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_REFDATA_API_EXPORT wire_traits<ores::refdata::messaging::calendar_days_change> {
    static constexpr bool is_generated = true;

    static std::string write_json(const ores::refdata::messaging::calendar_days_change& v);
    static ores::refdata::messaging::calendar_days_change read_json(std::string_view text);
    static std::string write_msgpack(const ores::refdata::messaging::calendar_days_change& v);
    static ores::refdata::messaging::calendar_days_change
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_REFDATA_API_EXPORT wire_traits<ores::refdata::messaging::calendar_days_changed_event> {
    static constexpr bool is_generated = true;

    static std::string write_json(const ores::refdata::messaging::calendar_days_changed_event& v);
    static ores::refdata::messaging::calendar_days_changed_event read_json(std::string_view text);
    static std::string
    write_msgpack(const ores::refdata::messaging::calendar_days_changed_event& v);
    static ores::refdata::messaging::calendar_days_changed_event
    read_msgpack(std::span<const std::byte> data);
};
}


#endif
