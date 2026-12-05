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
#ifndef ORES_PLATFORM_TIME_DATETIME_HPP
#define ORES_PLATFORM_TIME_DATETIME_HPP

#include "ores.platform/export.hpp"
#include "ores.platform/time/time_of_day.hpp"
#include <chrono>
#include <string>

namespace ores::platform::time {

/**
 * @brief Default format string for local-time display: "YYYY-MM-DD HH:MM:SS".
 *
 * Local-time display only. Timestamps that go on the wire or into the
 * database use ores::platform::time::datetime::to_iso8601_utc.
 */
inline constexpr const char* k_timestamp_format = "%Y-%m-%d %H:%M:%S";

/**
 * @brief Utilities for date and time operations.
 *
 * Policy: all timestamps are stored and transmitted in UTC. Local time is used
 * only for display. The wire shape is stated once, in
 * =doc/knowledge/architecture/time_architecture.org=; this class is its
 * server-side implementation and does not restate the grammar.
 */
class ORES_PLATFORM_EXPORT datetime final {
public:
    /**
     * @brief Serialises a time point in the project's wire shape.
     *
     * Writes the shape owned by
     * =doc/knowledge/architecture/time_architecture.org=, always with six
     * digits of microseconds, so the microsecond the database column keeps
     * survives the round trip. Use this for every wire and database write.
     *
     * @param tp Time point to format (treated as UTC per C++20 definition).
     * @return The wire timestamp.
     */
    static std::string to_iso8601_utc(const std::chrono::system_clock::time_point& tp);

    /**
     * @brief Parses the project's wire shape to a time point.
     *
     * It requires the ISO 8601 'T' separator, so a space is refused, and it
     * also reads the '+00' and '+00:00' designators PostgreSQL states. Throws
     * std::invalid_argument if either is absent or the offset is non-zero —
     * callers must not pass ambiguous local-time strings.
     *
     * @param str String to parse. Must include a UTC designator.
     * @return Parsed time point.
     * @throws std::invalid_argument if the string cannot be parsed or has no
     *         UTC designator.
     */
    static std::chrono::system_clock::time_point from_iso8601_utc(const std::string& str);

    /**
     * @brief Formats a time point as a UTC database timestamp string.
     *
     * Output format: "YYYY-MM-DDTHH:MM:SS.ffffff", the wire writer's output
     * without its designator. Use this for a text parameter of a hand-written
     * statement; PostgreSQL reads the T.
     *
     * Precondition: the session's TimeZone is UTC, because PostgreSQL reads a
     * value with no designator in that zone. Every transaction sets it
     * (ores.database's pq/transaction.cpp), and the listener sets it on its
     * own connection; a connection that sets neither reads this value in the
     * server's default zone.
     *
     * @param tp Time point to format (treated as UTC per C++20 definition).
     * @return UTC timestamp string without timezone designator.
     */
    static std::string to_db_string(const std::chrono::system_clock::time_point& tp);

    /**
     * @brief Parses the form to_db_string writes: either separator, no
     * designator required.
     *
     * This is the inverse of to_db_string and the reader for an instant held in
     * a text column, which is the shape a timestamp takes once it has been
     * stored: PostgreSQL returns "YYYY-MM-DD HH:MM:SS" for a TIMESTAMPTZ column
     * in a UTC session, with no designator, so from_iso8601_utc refuses it.
     * A designator is tolerated when the caller happens to hold one.
     *
     * @param str String to parse.
     * @return Parsed time point.
     * @throws std::invalid_argument if the string cannot be parsed.
     */
    static std::chrono::system_clock::time_point from_db_string(const std::string& str);

    /**
     * @brief Parses a timestamp written in a given strftime format, as UTC.
     *
     * For text whose format is not ISO 8601, such as a log line that names the
     * month ("2026-Oct-11 16:52:50"). The text carries no timezone, and the
     * source is stated to write UTC, so the result is the UTC instant. Parsing
     * uses the C locale, so a month name is always the English one whatever the
     * system locale is.
     *
     * @param str String to parse.
     * @param format strptime format string the text was written in.
     * @return Parsed time point.
     * @throws std::invalid_argument if the string does not match the format.
     */
    static std::chrono::system_clock::time_point from_utc_format(const std::string& str,
                                                                 const std::string& format);

    /**
     * @brief Formats a time point as a human-readable local-time string.
     *
     * Intended for display only (UI, CLI output). Do NOT use for wire
     * protocol or database writes — use to_iso8601_utc() instead.
     *
     * @param tp Time point to format.
     * @param format strftime format string (default: k_timestamp_format).
     * @return Local-time string without timezone designator.
     */
    static std::string to_local_display_string(const std::chrono::system_clock::time_point& tp,
                                               const std::string& format = k_timestamp_format);

    /**
     * @brief Formats a calendar date as an ISO 8601 date string.
     *
     * Output format: "YYYY-MM-DD".
     *
     * @param date Date to format.
     * @return ISO 8601 date string.
     */
    static std::string to_iso8601_date(const std::chrono::year_month_day& date);

    /**
     * @brief Parses an ISO 8601 date string to a calendar date.
     *
     * Accepts the extended form ("YYYY-MM-DD") and the basic form
     * ("YYYYMMDD").
     *
     * @param str String to parse.
     * @return Parsed date.
     * @throws std::invalid_argument if the string cannot be parsed, or does
     *         not form a valid calendar date (e.g. "2024-02-30").
     */
    static std::chrono::year_month_day from_iso8601_date(const std::string& str);

    /**
     * @brief Formats a time of day as an ISO 8601 time string.
     *
     * Output format: "HH:MM:SS", the text PostgreSQL reads into a time column.
     *
     * @param time Time of day to format.
     * @return ISO 8601 time string.
     */
    static std::string to_iso8601_time(const time_of_day& time);

    /**
     * @brief Parses an ISO 8601 time string to a time of day.
     *
     * Accepts the extended forms "HH:MM:SS" and "HH:MM". A fraction of a
     * second is refused, because a time of day holds whole seconds.
     *
     * @param str String to parse.
     * @return Parsed time of day.
     * @throws std::invalid_argument if the string is not one of the accepted
     *         forms, or does not name a time of day (e.g. "24:00").
     */
    static time_of_day from_iso8601_time(const std::string& str);
};

}

#endif
