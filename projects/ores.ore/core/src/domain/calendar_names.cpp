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
 * FOR A PARTICULAR PURPOSE. See the GNU General Public License for more details.
 *
 * You should have received a copy of the GNU General Public License along with
 * this program; if not, write to the Free Software Foundation, Inc., 51 Franklin
 * Street, Fifth Floor, Boston, MA 02110-1301, USA.
 */
#include "ores.ore.core/domain/calendar_names.hpp"
#include "ore_calendar_names.hpp"
#include <algorithm>
#include <utility>
#include <vector>

namespace ores::ore::domain {

namespace {

static_assert(std::ranges::is_sorted(platform_calendar_names,
                                     {},
                                     &ore_calendar_name_entry::ore_name),
              "platform_calendar_names is searched by name, so the generator writes it in name "
              "order.");

std::string_view trimmed(std::string_view text) {
    constexpr std::string_view white_space = " \t\r\n";
    const auto first = text.find_first_not_of(white_space);
    if (first == std::string_view::npos)
        return {};
    return text.substr(first, text.find_last_not_of(white_space) - first + 1);
}

std::vector<std::string_view> members_of(std::string_view expression) {
    std::vector<std::string_view> members;
    while (true) {
        const auto comma = expression.find(',');
        members.push_back(trimmed(expression.substr(0, comma)));
        if (comma == std::string_view::npos)
            return members;
        expression.remove_prefix(comma + 1);
    }
}

// ORE's parser reads JoinHolidays(...) and JoinBusinessDays(...) as a comma
// join of their members (OREData, calendarparser.cpp, parseCalendar).
std::string_view unwrapped(std::string_view text) {
    text = trimmed(text);
    for (const std::string_view join : {"JoinHolidays", "JoinBusinessDays"}) {
        if (!text.starts_with(join))
            continue;
        const auto rest = trimmed(text.substr(join.size()));
        if (rest.starts_with('(') && rest.ends_with(')'))
            return rest.substr(1, rest.size() - 2);
    }
    return text;
}

template <typename Translate>
std::expected<std::string, std::string> translated(std::string_view expression,
                                                   Translate translate) {
    std::string result;
    for (const auto member : members_of(expression)) {
        auto found = translate(member);
        if (!found)
            return std::unexpected(std::move(found.error()));
        if (!result.empty())
            result += ',';
        result += *found;
    }
    return result;
}

}

std::optional<std::string_view> ore_calendar_name(std::string_view code) {
    const auto found = std::ranges::find(ore_calendar_names, code, &ore_calendar_name_entry::code);
    if (found == ore_calendar_names.end())
        return std::nullopt;
    return found->ore_name;
}

std::optional<std::string_view> platform_calendar_code(std::string_view name) {
    const auto found = std::ranges::lower_bound(
        platform_calendar_names, name, {}, &ore_calendar_name_entry::ore_name);
    if (found == platform_calendar_names.end() || found->ore_name != name)
        return std::nullopt;
    return found->code;
}

std::expected<std::string, std::string> to_ore_calendar(std::string_view expression) {
    return translated(expression,
                      [](std::string_view code) -> std::expected<std::string_view, std::string> {
                          if (const auto name = ore_calendar_name(code))
                              return *name;
                          return std::unexpected("ORE reads no name for the platform calendar '" +
                                                 std::string(code) + "'");
                      });
}

std::expected<std::string, std::string> to_platform_calendar(std::string_view ore_calendar) {
    return translated(unwrapped(ore_calendar),
                      [](std::string_view name) -> std::expected<std::string_view, std::string> {
                          if (const auto code = platform_calendar_code(name))
                              return *code;
                          return std::unexpected("the ORE calendar '" + std::string(name) +
                                                 "' stands for no calendar the platform defines");
                      });
}

}
