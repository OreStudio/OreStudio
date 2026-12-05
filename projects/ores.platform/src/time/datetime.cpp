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
#include "ores.platform/time/datetime.hpp"
#include "ores.platform/time/time_utils.hpp"
#include <ctime>
#include <format>
#include <iomanip>
#include <locale>
#include <sstream>
#include <stdexcept>

namespace ores::platform::time {

std::string datetime::to_iso8601_utc(const std::chrono::system_clock::time_point& tp) {

    // The fraction is formatted here rather than left to strftime, which has no
    // sub-second field. The clock carries more than the microsecond the column
    // keeps, so the instant is taken down to the microsecond it falls in --
    // the rounding the binary codec applies -- so a value that reaches a row
    // through this text is the value it reaches through the row.
    const auto since_epoch = std::chrono::floor<std::chrono::microseconds>(tp.time_since_epoch());
    const auto whole = std::chrono::floor<std::chrono::seconds>(since_epoch);
    const auto fraction = since_epoch - whole;

    const auto time =
        std::chrono::system_clock::to_time_t(std::chrono::system_clock::time_point{whole});
    std::tm tm_buf;

    if (time_utils::gmtime_safe(&time, &tm_buf) == nullptr)
        throw std::runtime_error("to_iso8601_utc: failed to convert time_t to UTC tm");

    std::ostringstream oss;
    oss << std::put_time(&tm_buf, "%Y-%m-%dT%H:%M:%S");
    oss << '.' << std::setw(6) << std::setfill('0') << fraction.count();
    oss << 'Z';
    return oss.str();
}

namespace {

/**
 * Parses text written in a strptime format as a UTC instant.
 *
 * The one place a timestamp is read into a std::tm, so no caller handles one.
 * The C locale is imbued so that a month name is always the English one.
 * @p shown is what an error quotes, which is the caller's own text and not the
 * trimmed copy this parses.
 */
std::chrono::system_clock::time_point parse_utc_format(const std::string& text,
                                                       const std::string& format,
                                                       const char* const who,
                                                       const std::string& shown) {
    std::tm tm = {};
    std::istringstream ss(text);
    ss.imbue(std::locale::classic());
    ss >> std::get_time(&tm, format.c_str());

    if (ss.fail())
        throw std::invalid_argument(std::string(who) + ": failed to parse: " + shown);

    return time_utils::to_time_point_utc(tm);
}

/**
 * Parses a UTC timestamp.
 *
 * The two callers differ on the designator and on the separator. The wire form
 * always states both, and the wire reader requires both. The text written for a
 * database parameter states neither, because PostgreSQL reads such a parameter in
 * the transaction's own zone and an offset would be a second statement of a fact
 * the session already holds; a value PostgreSQL returns is rendered with a space,
 * so the column reader accepts one. A caller that must not accept an ambiguous
 * local time requires the designator; a caller reading a column cannot.
 */
/**
 * @brief The text a timestamp reader takes.
 *
 * The wire states the 'T' and a UTC designator. A PostgreSQL column states a
 * space, may state no designator, and may put a space before its offset.
 */
enum class timestamp_text { wire, column };

/**
 * @brief Whether the text is YYYY-MM-DD, one separator, then HH:MM:SS.
 *
 * std::get_time accepts a single-digit field and stops at the first character
 * it cannot match, so the shape is checked before it reads the text.
 */
bool has_fixed_width_shape(const std::string& text) {
    if (text.size() != 19)
        return false;
    for (std::size_t i = 0; i < text.size(); ++i) {
        const char c = text[i];
        switch (i) {
        case 4:
        case 7:
            if (c != '-')
                return false;
            break;
        case 10:
            if (c != ' ')
                return false;
            break;
        case 13:
        case 16:
            if (c != ':')
                return false;
            break;
        default:
            if (c < '0' || c > '9')
                return false;
        }
    }
    return true;
}

std::chrono::system_clock::time_point parse_utc_timestamp(const std::string& str,
                                                          const timestamp_text form,
                                                          const char* const who) {
    if (str.empty())
        throw std::invalid_argument(std::string(who) + ": empty string");

    std::string clean = str;
    if (clean.back() == 'Z') {
        clean = clean.substr(0, clean.size() - 1);
    } else if (clean.size() >= 6 && clean.substr(clean.size() - 6) == "+00:00") {
        clean = clean.substr(0, clean.size() - 6);
    } else if (clean.size() >= 3 && clean.substr(clean.size() - 3) == "+00") {
        clean = clean.substr(0, clean.size() - 3);
    } else if (form == timestamp_text::wire) {
        throw std::invalid_argument(std::string(who) +
                                    ": missing UTC designator (Z, +00:00, or +00) in: " + str);
    }

    if (form == timestamp_text::column)
        while (!clean.empty() && clean.back() == ' ')
            clean.pop_back();

    // The wire states ISO 8601's 'T'. PostgreSQL renders a timestamp with a
    // space, so the column reader still accepts one and the wire reader does not:
    // std::get_time reads the relaxed form, so the wire's T is folded here.
    if (clean.size() > 10 && clean[10] == 'T')
        clean[10] = ' ';
    else if (form == timestamp_text::wire)
        throw std::invalid_argument(std::string(who) +
                                    ": missing ISO 8601 'T' separator in: " + str);

    // A decimal fraction carries one to six digits of microseconds. PostgreSQL
    // states it only when it is non-zero, so the dot is optional.
    auto whole = clean;
    std::chrono::microseconds fraction{0};
    if (const auto dot = clean.rfind('.'); dot != std::string::npos) {
        const auto digits = clean.substr(dot + 1);
        if (digits.empty() || digits.size() > 6 ||
            digits.find_first_not_of("0123456789") != std::string::npos)
            throw std::invalid_argument(std::string(who) +
                                        ": malformed fractional seconds in: " + str);
        whole = clean.substr(0, dot);
        fraction =
            std::chrono::microseconds{std::stoll(digits + std::string(6 - digits.size(), '0'))};
    }

    if (!has_fixed_width_shape(whole))
        throw std::invalid_argument(std::string(who) + ": not YYYY-MM-DD" +
                                    (form == timestamp_text::wire ? "T" : " ") +
                                    "HH:MM:SS[.ffffff] in: " + str);

    return parse_utc_format(whole, "%Y-%m-%d %H:%M:%S", who, str) + fraction;
}

}

std::chrono::system_clock::time_point datetime::from_iso8601_utc(const std::string& str) {
    return parse_utc_timestamp(str, timestamp_text::wire, "from_iso8601_utc");
}

std::chrono::system_clock::time_point datetime::from_db_string(const std::string& str) {
    return parse_utc_timestamp(str, timestamp_text::column, "from_db_string");
}

std::chrono::system_clock::time_point datetime::from_utc_format(const std::string& str,
                                                                const std::string& format) {
    return parse_utc_format(str, format, "from_utc_format", str);
}

std::string datetime::to_db_string(const std::chrono::system_clock::time_point& tp) {
    const auto s = to_iso8601_utc(tp);
    return s.substr(0, s.size() - 1);
}

std::string datetime::to_local_display_string(const std::chrono::system_clock::time_point& tp,
                                              const std::string& format) {
    const auto time = std::chrono::system_clock::to_time_t(tp);
    std::tm tm_buf;

    if (time_utils::localtime_safe(&time, &tm_buf) == nullptr)
        return "Invalid time";

    std::ostringstream oss;
    oss << std::put_time(&tm_buf, format.c_str());
    return oss.str();
}

std::string datetime::to_iso8601_date(const std::chrono::year_month_day& date) {
    return std::format("{:%Y-%m-%d}", date);
}

std::chrono::year_month_day datetime::from_iso8601_date(const std::string& str) {
    // ISO 8601 states a calendar date in the extended form ("YYYY-MM-DD")
    // and in the basic form ("YYYYMMDD"); ORE documents use both.
    std::string extended = str;
    if (str.size() == 8 && str.find('-') == std::string::npos)
        extended = str.substr(0, 4) + "-" + str.substr(4, 2) + "-" + str.substr(6, 2);

    int yy{}, mm{}, dd{};
    char s1{}, s2{};
    std::istringstream ss(extended);
    ss >> yy >> s1 >> mm >> s2 >> dd;

    if (ss.fail() || s1 != '-' || s2 != '-')
        throw std::invalid_argument("from_iso8601_date: failed to parse: " + str);

    const auto date = std::chrono::year{yy} / std::chrono::month{static_cast<unsigned>(mm)} /
                      std::chrono::day{static_cast<unsigned>(dd)};
    if (!date.ok())
        throw std::invalid_argument("from_iso8601_date: not a valid calendar date: " + str);

    return date;
}

std::string datetime::to_iso8601_time(const time_of_day& time) {
    return std::format("{:%H:%M:%S}", time.hms());
}

time_of_day datetime::from_iso8601_time(const std::string& str) {
    const auto two_digits = [&](std::size_t at) {
        const char a = str[at];
        const char b = str[at + 1];
        if (a < '0' || a > '9' || b < '0' || b > '9')
            throw std::invalid_argument("from_iso8601_time: failed to parse: " + str);
        return (a - '0') * 10 + (b - '0');
    };
    const bool with_seconds = str.size() == 8;
    if ((str.size() != 5 && !with_seconds) || str[2] != ':' || (with_seconds && str[5] != ':'))
        throw std::invalid_argument("from_iso8601_time: failed to parse: " + str);

    const int hh = two_digits(0);
    const int mm = two_digits(3);
    const int ss = with_seconds ? two_digits(6) : 0;
    if (hh > 23 || mm > 59 || ss > 59)
        throw std::invalid_argument("from_iso8601_time: not a time of day: " + str);

    return time_of_day(std::chrono::hours{hh}, std::chrono::minutes{mm}, std::chrono::seconds{ss});
}

}
