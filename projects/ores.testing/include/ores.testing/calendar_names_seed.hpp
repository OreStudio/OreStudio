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
#ifndef ORES_TESTING_CALENDAR_NAMES_SEED_HPP
#define ORES_TESTING_CALENDAR_NAMES_SEED_HPP

#include "ores.ore.core/domain/calendar_names.hpp"
#include "ores.platform/filesystem/file.hpp"
#include "ores.refdata.api/domain/calendar.hpp"
#include "ores.refdata.api/domain/calendar_name.hpp"
#include "ores.testing/project_root.hpp"
#include "ores.testing/sql_values_rows.hpp"
#include <cstddef>
#include <optional>
#include <regex>
#include <stdexcept>
#include <string>
#include <vector>

namespace ores::testing {

/**
 * @brief The calendar name map the committed seeds give, as a provisioned store holds it.
 *
 * Read from the calendar seed and the calendar names seed, so a test that
 * round-trips an ORE document translates through the rows the database is
 * seeded with rather than through a copy of them.
 */
inline const ores::ore::domain::calendar_names& seeded_calendar_names() {
    static const auto names = [] {
        const auto rows_of = [](const char* relative, std::size_t min_columns) {
            const auto path = project_root::resolve(relative);
            const auto sql = std::regex_replace(ores::platform::filesystem::file::read_content(path),
                                                std::regex(R"(\n[ \t]+values\n)"),
                                                "\nvalues\n");
            auto rows = sql_values_rows(sql, path.string());
            if (rows.empty())
                throw std::invalid_argument("no rows in " + path.string());
            for (const auto& columns : rows)
                if (columns.size() < min_columns)
                    throw std::invalid_argument("row with " + std::to_string(columns.size()) +
                                                " columns in " + path.string() +
                                                ", expected at least " +
                                                std::to_string(min_columns));
            return rows;
        };
        const auto nullable = [](const std::string& column) {
            return column == "null" ? std::nullopt : std::optional<std::string>(column);
        };

        constexpr std::size_t calendar_code_column = 2;
        constexpr std::size_t calendar_ore_name_column = 7;
        std::vector<ores::refdata::domain::calendar> calendars;
        for (const auto& columns :
             rows_of("projects/ores.sql/populate/refdata/refdata_calendars_seed_populate.sql",
                     calendar_ore_name_column + 1)) {
            ores::refdata::domain::calendar c;
            c.code = columns[calendar_code_column];
            c.ore_name = nullable(columns[calendar_ore_name_column]);
            calendars.push_back(std::move(c));
        }

        constexpr std::size_t name_code_column = 1;
        constexpr std::size_t name_expression_column = 3;
        std::vector<ores::refdata::domain::calendar_name> accepted;
        for (const auto& columns :
             rows_of("projects/ores.sql/populate/refdata/refdata_calendar_names_populate.sql",
                     name_expression_column + 1)) {
            ores::refdata::domain::calendar_name n;
            n.code = columns[name_code_column];
            n.calendar_expression = nullable(columns[name_expression_column]).value_or("");
            accepted.push_back(std::move(n));
        }
        return ores::ore::domain::calendar_names(calendars, accepted);
    }();
    return names;
}

}

#endif
