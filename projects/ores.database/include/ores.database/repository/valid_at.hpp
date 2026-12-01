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
#ifndef ORES_DATABASE_REPOSITORY_VALID_AT_HPP
#define ORES_DATABASE_REPOSITORY_VALID_AT_HPP

#include "ores.database/repository/helpers.hpp"
#include "ores.platform/time/datetime.hpp"
#include <optional>
#include <stdexcept>
#include <string>
#include <string_view>

namespace ores::database::repository {

/**
 * @brief Whether @p text holds @p count digits from @p at.
 */
inline bool are_digits(std::string_view text, std::size_t at, std::size_t count) {
    for (std::size_t i = at; i < at + count; ++i)
        if (text[i] < '0' || text[i] > '9')
            return false;
    return true;
}

/**
 * @brief Whether @p text is a date written the way a list request states it.
 *
 * Ten characters: four digits, a dash, two digits, a dash, two digits. Whether
 * the day exists is the calendar's question, which is_calendar_date() asks.
 */
inline bool is_date_form(std::string_view text) {
    return text.size() == 10 && are_digits(text, 0, 4) && text[4] == '-' &&
           are_digits(text, 5, 2) && text[7] == '-' && are_digits(text, 8, 2);
}

/**
 * @brief Whether @p text is a UTC instant written the way a list request states it.
 *
 * A date, 'T' or a space, a time, an optional fraction of one to six digits, and
 * Z, +00 or +00:00. Whether the date and the time exist is the parser's question,
 * which parse_as_of() puts next.
 */
inline bool is_utc_instant_form(std::string_view text) {
    if (text.size() < 20 || !is_date_form(text.substr(0, 10)))
        return false;
    if (text[10] != 'T' && text[10] != ' ')
        return false;
    if (!(are_digits(text, 11, 2) && text[13] == ':' && are_digits(text, 14, 2) &&
          text[16] == ':' && are_digits(text, 17, 2)))
        return false;
    std::size_t at = 19;
    if (text[at] == '.') {
        ++at;
        std::size_t fraction = 0;
        while (at < text.size() && text[at] >= '0' && text[at] <= '9') {
            ++at;
            ++fraction;
        }
        if (fraction == 0 || fraction > 6)
            return false;
    }
    const auto suffix = text.substr(at);
    return suffix == "Z" || suffix == "+00" || suffix == "+00:00";
}

/**
 * @brief The instant a list request states, if it is one the database reads.
 *
 * The form is a UTC timestamp: a date, 'T' or a space, a time with an optional
 * fraction of up to six digits, and Z, +00 or +00:00. The text is returned as
 * the caller wrote it, so a fraction of a second is kept; the parse only proves
 * the date and time exist.
 */
inline std::optional<std::string> parse_as_of(const std::string& text) {
    if (!is_utc_instant_form(text))
        return std::nullopt;
    try {
        static_cast<void>(ores::platform::time::datetime::from_iso8601_utc(text));
    } catch (const std::invalid_argument&) {
        return std::nullopt;
    }
    return text;
}


}

#endif
