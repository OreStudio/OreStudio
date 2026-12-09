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
#include "ores.trading.core/repository/generated_schedule_horizon_queries.hpp"
#include "ores.database/query_builder/execute.hpp"
#include "ores.database/repository/helpers.hpp"
#include "ores.trading.core/repository/generated_schedule_entity.hpp"
#include "ores.trading.core/repository/generated_schedule_mapper.hpp"
#include <format>

namespace ores::trading::repository {

namespace query_builder = ores::database::query_builder;
using namespace ores::database::query_builder::literals;
using namespace ores::database::repository;

namespace {

auto& horizon_queries_lg() {
    static auto instance =
        ores::logging::make_logger("ores.trading.repository.generated_schedule_horizon_queries");
    return instance;
}

/// Whether the comma-joined calendar_codes of a row share a code with @p codes.
query_builder::condition read_from_any_calendar(const std::vector<std::string>& codes) {
    std::string joined;
    for (const auto& code : codes)
        joined += (joined.empty() ? "" : ",") + code;
    return {"string_to_array(calendar_codes, ',') && string_to_array(?, ',')",
            {query_builder::filter_value(joined)}};
}

}

std::vector<domain::generated_schedule>
read_current_generated_schedules_in_horizon(const ores::database::context& ctx,
                                            std::chrono::year_month_day first,
                                            std::chrono::year_month_day last,
                                            const std::vector<std::string>& calendar_codes) {
    static constexpr auto max = db_timestamp::max();
    const auto tid = ctx.tenant_id().to_string();
    const auto query = query_builder::read<std::vector<generated_schedule_entity>> |
                       query_builder::where("tenant_id"_c == tid && "valid_to"_c == max &&
                                            "horizon_last"_c >= std::format("{}", first) &&
                                            "horizon_first"_c <= std::format("{}", last) &&
                                            read_from_any_calendar(calendar_codes));

    return query_builder::execute_read_query<generated_schedule_entity, domain::generated_schedule>(
        ctx,
        query,
        [](const auto& entities) { return generated_schedule_mapper::map(entities); },
        horizon_queries_lg(),
        "Reading current generated schedules in a horizon.");
}

}
