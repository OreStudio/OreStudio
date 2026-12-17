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
#include "ores.ore.core/domain/calendar_fields.hpp"
#include "ores.ore.core/domain/calendar_names.hpp"
#include <utility>

namespace ores::ore::domain {

namespace {

std::string refusal(std::string_view element, const std::string& reason) {
    return "The calendar in " + std::string(element) +
           " does not cross the ORE boundary: " + reason + ".";
}

}

std::string
platform_calendar(const calendar_names& names, const std::string& ore, std::string_view element) {
    if (ore.empty())
        return {};
    auto code = names.to_platform(ore);
    if (!code)
        throw calendar_refused(refusal(element, code.error()));
    return std::move(*code);
}

std::optional<std::string> platform_calendar(const calendar_names& names,
                                             const std::optional<std::string>& ore,
                                             std::string_view element) {
    if (!ore || ore->empty())
        return std::nullopt;
    return platform_calendar(names, *ore, element);
}

std::string
ore_calendar(const calendar_names& names, const std::string& expression, std::string_view element) {
    if (expression.empty())
        return {};
    auto name = names.to_ore(expression);
    if (!name)
        throw calendar_refused(refusal(element, name.error()));
    return std::move(*name);
}

std::optional<std::string> ore_calendar(const calendar_names& names,
                                        const std::optional<std::string>& expression,
                                        std::string_view element) {
    if (!expression)
        return std::nullopt;
    return ore_calendar(names, *expression, element);
}

std::vector<std::string> calendar_members(std::string_view expression) {
    std::vector<std::string> members;
    if (expression.empty())
        return members;
    while (true) {
        const auto comma = expression.find(',');
        auto member = expression.substr(0, comma);
        const auto first = member.find_first_not_of(" \t");
        member = first == std::string_view::npos ?
                     std::string_view{} :
                     member.substr(first, member.find_last_not_of(" \t") - first + 1);
        members.emplace_back(member);
        if (comma == std::string_view::npos)
            return members;
        expression.remove_prefix(comma + 1);
    }
}

std::string calendar_expression(std::span<const std::string> members) {
    std::string result;
    for (const auto& member : members) {
        if (!result.empty())
            result += ',';
        result += member;
    }
    return result;
}

}
