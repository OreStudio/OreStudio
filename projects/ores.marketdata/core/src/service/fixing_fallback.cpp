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
#include "ores.marketdata.core/service/fixing_fallback.hpp"
#include <algorithm>
#include <iterator>
#include <map>

namespace ores::marketdata::service {

std::vector<fixing_fallback_fill> fill_fixing_gaps(std::vector<ores::ore::market::fixing>& fixings,
                                                   std::chrono::year_month_day valuation_date,
                                                   int lag_days) {
    using std::chrono::days;
    using std::chrono::sys_days;

    std::map<std::string, std::map<sys_days, const ores::ore::market::fixing*>> by_index;
    for (const auto& f : fixings)
        by_index[f.index_name].emplace(sys_days{f.date}, &f);

    const sys_days end{valuation_date};
    const sys_days start = end - days{366};
    std::vector<ores::ore::market::fixing> added;
    std::vector<fixing_fallback_fill> fills;
    for (const auto& [index, dated] : by_index) {
        fixing_fallback_fill fill{.index_name = index};
        for (auto day = std::max(start, dated.begin()->first + days{1}); day < end;
             day += days{1}) {
            const std::chrono::weekday weekday{day};
            if (weekday == std::chrono::Saturday || weekday == std::chrono::Sunday ||
                dated.contains(day))
                continue;
            const auto before = std::prev(dated.lower_bound(day));
            if (day - before->first > days{lag_days})
                continue;
            auto copy = *before->second;
            copy.date = std::chrono::year_month_day{day};
            added.push_back(std::move(copy));
            if (fill.count == 0)
                fill.first = std::chrono::year_month_day{day};
            fill.last = std::chrono::year_month_day{day};
            ++fill.count;
        }
        if (fill.count > 0)
            fills.push_back(std::move(fill));
    }
    std::ranges::move(added, std::back_inserter(fixings));
    return fills;
}

}
