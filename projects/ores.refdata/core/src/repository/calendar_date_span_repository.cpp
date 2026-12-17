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
#include "ores.refdata.core/repository/calendar_date_span_repository.hpp"
#include "ores.database/domain/context.hpp"
#include "ores.database/query_builder/execute.hpp"
#include <charconv>
#include <stdexcept>

namespace ores::refdata::repository {

namespace {

std::chrono::year_month_day parse_date(const std::string& text) {
    int y = 0;
    unsigned m = 0;
    unsigned d = 0;
    const auto* const end = text.data() + text.size();
    auto r = std::from_chars(text.data(), end, y);
    if (r.ec == std::errc{} && r.ptr != end && *r.ptr == '-')
        r = std::from_chars(r.ptr + 1, end, m);
    if (r.ec == std::errc{} && r.ptr != end && *r.ptr == '-')
        r = std::from_chars(r.ptr + 1, end, d);
    const std::chrono::year_month_day date{std::chrono::year{y} / std::chrono::month{m} /
                                           std::chrono::day{d}};
    if (r.ec != std::errc{} || r.ptr != end || !date.ok())
        throw std::runtime_error("calendar_date_span_repository: not a date: " + text);
    return date;
}

std::size_t parse_count(const std::string& text) {
    std::size_t n = 0;
    const auto* const end = text.data() + text.size();
    const auto r = std::from_chars(text.data(), end, n);
    if (r.ec != std::errc{} || r.ptr != end)
        throw std::runtime_error("calendar_date_span_repository: not a count: " + text);
    return n;
}

}

bool calendar_date_span::is_whole() const {
    const auto span = (std::chrono::sys_days{last} - std::chrono::sys_days{first}).count() + 1;
    return span > 0 && static_cast<std::size_t>(span) == days;
}

std::vector<calendar_date_span> calendar_date_span_repository::read_own(const context& ctx) {
    static const std::string sql = R"(
        SELECT calendar_code, min(date)::text, max(date)::text, count(*)::text
        FROM ores_refdata_calendar_dates_tbl
        WHERE tenant_id = $1::uuid
          AND valid_to = ores_utility_infinity_timestamp_fn()
        GROUP BY calendar_code
    )";
    const auto rows = ores::database::query_builder::execute_parameterized_multi_column_query(
        ctx, sql, {ctx.tenant_id().to_string()}, lg(), "reading the span of each calendar's days");

    std::vector<calendar_date_span> out;
    out.reserve(rows.size());
    for (const auto& row : rows) {
        if (row.size() < 4 || !row[0] || !row[1] || !row[2] || !row[3])
            continue;
        out.push_back({.calendar_code = *row[0],
                       .first = parse_date(*row[1]),
                       .last = parse_date(*row[2]),
                       .days = parse_count(*row[3])});
    }
    return out;
}

}
