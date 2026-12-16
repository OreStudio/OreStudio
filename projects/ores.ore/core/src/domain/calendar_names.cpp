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
#include <algorithm>
#include <utility>
#include <vector>

namespace ores::ore::domain {

namespace {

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

constexpr std::string_view null_calendar = "NullCalendar";

}

calendar_names::calendar_names(std::span<const refdata::domain::calendar> calendars,
                               std::span<const refdata::domain::calendar_name> names) {
    ore_name_of_.emplace(null_calendar, null_calendar);
    code_of_.emplace(null_calendar, null_calendar);
    for (const auto& c : calendars)
        if (c.ore_name && !c.ore_name->empty())
            ore_name_of_.insert_or_assign(c.code, *c.ore_name);
    for (const auto& n : names) {
        const auto& expression = n.calendar_expression;
        if (expression.empty() || expression.find(',') != std::string::npos)
            continue;
        code_of_.insert_or_assign(n.code, expression);
    }
}

auto calendar_names::ore_name(std::string_view code) const -> std::optional<std::string_view> {
    const auto found = ore_name_of_.find(code);
    if (found == ore_name_of_.end())
        return std::nullopt;
    return found->second;
}

auto calendar_names::platform_code(std::string_view name) const -> std::optional<std::string_view> {
    const auto found = code_of_.find(name);
    if (found == code_of_.end())
        return std::nullopt;
    return found->second;
}

auto calendar_names::to_ore(std::string_view expression) const
    -> std::expected<std::string, std::string> {
    return translated(
        expression, [this](std::string_view code) -> std::expected<std::string_view, std::string> {
            if (const auto name = ore_name(code))
                return *name;
            return std::unexpected("ORE reads no name for the platform calendar '" +
                                   std::string(code) + "'");
        });
}

auto calendar_names::to_platform(std::string_view ore_calendar) const
    -> std::expected<std::string, std::string> {
    return translated(
        unwrapped(ore_calendar),
        [this](std::string_view name) -> std::expected<std::string_view, std::string> {
            if (const auto code = platform_code(name))
                return *code;
            return std::unexpected("the ORE calendar '" + std::string(name) +
                                   "' stands for no calendar the platform defines");
        });
}

}
