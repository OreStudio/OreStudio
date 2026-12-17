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
#include "ores.trading.core/service/calendar_staleness_service.hpp"
#include "ores.database/repository/unit_of_work.hpp"
#include "ores.logging/logger.hpp"
#include "ores.trading.core/repository/generated_schedule_horizon_queries.hpp"
#include "ores.trading.core/repository/generated_schedule_repository.hpp"
#include "ores.utility/domain/protocol.hpp"
#include <boost/uuid/uuid_io.hpp>
#include <algorithm>
#include <exception>
#include <string>
#include <string_view>
#include <unordered_map>
#include <utility>

namespace ores::trading::service {

namespace {

using ores::refdata::messaging::calendar_days_change;
using ores::utility::domain::precondition;
using ores::utility::domain::precondition_kind;

constexpr std::string_view calendar_stale_reason_code = "system.update";
constexpr std::string_view calendar_stale_commentary =
    "A calendar the dates were read from changed";

auto& calendar_staleness_lg() {
    static auto instance =
        ores::logging::make_logger("ores.trading.service.calendar_staleness_service");
    return instance;
}

/// Whether the days from @p first to @p last of @p change share a day with them.
bool overlaps(const calendar_days_change& change,
              std::chrono::year_month_day first,
              std::chrono::year_month_day last) {
    return change.first_date <= last && first <= change.last_date;
}

/// The schedules of @p schedules at @p positions, marked stale as @p ctx.
std::vector<domain::generated_schedule>
marked(std::span<const domain::generated_schedule> schedules,
       std::span<const std::size_t> positions,
       const ores::database::context& ctx) {
    std::vector<domain::generated_schedule> rows;
    rows.reserve(positions.size());
    for (const auto position : positions) {
        auto& row = rows.emplace_back(schedules[position]);
        row.is_stale = true;
        row.modified_by = ctx.actor();
        row.change_reason_code = calendar_stale_reason_code;
        row.change_commentary = calendar_stale_commentary;
    }
    return rows;
}

/// Writes @p rows in one transaction over the versions they were read at.
void write_marks(const ores::database::context& ctx,
                 const std::vector<domain::generated_schedule>& rows) {
    std::vector<precondition> claims;
    claims.reserve(rows.size());
    for (const auto& row : rows)
        claims.push_back(
            {precondition_kind::must_match_version, static_cast<std::uint32_t>(row.version)});
    ores::database::repository::unit_of_work uow(ctx);
    repository::generated_schedule_repository().write(uow.ctx(), rows, claims);
    uow.commit();
}

}

std::vector<std::size_t> stale_by_calendar(std::span<const domain::generated_schedule> schedules,
                                           std::span<const calendar_days_change> changes,
                                           std::chrono::system_clock::time_point changed_at) {
    std::unordered_map<std::string_view, std::vector<const calendar_days_change*>> by_code;
    for (const auto& change : changes)
        by_code[change.calendar_code].push_back(&change);

    const auto latest = changed_at + calendar_clock_allowance;
    std::vector<std::size_t> stale;
    for (std::size_t position = 0; position < schedules.size(); ++position) {
        const auto& schedule = schedules[position];
        if (schedule.is_stale || schedule.computed_at > latest)
            continue;
        std::string_view codes = schedule.calendar_codes;
        while (!codes.empty()) {
            const auto comma = codes.find(',');
            const auto code = codes.substr(0, comma);
            codes = comma == std::string_view::npos ? std::string_view{} : codes.substr(comma + 1);
            const auto found = by_code.find(code);
            if (found == by_code.end())
                continue;
            const auto hit = std::ranges::any_of(found->second, [&](const auto* change) {
                return overlaps(*change, schedule.horizon_first, schedule.horizon_last);
            });
            if (hit) {
                stale.push_back(position);
                break;
            }
        }
    }
    return stale;
}

calendar_staleness_service::calendar_staleness_service(const context& ctx)
    : ctx_(ctx) {}

std::size_t calendar_staleness_service::mark(
    const ores::refdata::messaging::calendar_days_changed_event& notice) {
    using namespace ores::logging;
    if (notice.changes.empty())
        return 0;

    auto first = notice.changes.front().first_date;
    auto last = notice.changes.front().last_date;
    std::vector<std::string> codes;
    codes.reserve(notice.changes.size());
    for (const auto& change : notice.changes) {
        first = std::min(first, change.first_date);
        last = std::max(last, change.last_date);
        codes.push_back(change.calendar_code);
    }
    const auto schedules =
        repository::read_current_generated_schedules_in_horizon(ctx_, first, last, codes);
    const auto stale = stale_by_calendar(schedules, notice.changes, notice.changed_at);

    std::size_t written = 0;
    std::size_t unmarked = 0;
    for (std::size_t begin = 0; begin < stale.size(); begin += max_stale_marks) {
        const auto part = std::span<const std::size_t>{stale}.subspan(
            begin, std::min(max_stale_marks, stale.size() - begin));
        try {
            write_marks(ctx_, marked(schedules, part, ctx_));
            written += part.size();
            continue;
        } catch (const std::exception& e) {
            ORES_LOG_SEV(calendar_staleness_lg(), warn)
                << "Marking " << part.size()
                << " generated schedule(s) stale failed, as a newer write does; reading them "
                   "again: "
                << e.what();
        }

        std::vector<std::string> trades, roles, numbers, kinds;
        for (const auto position : part) {
            trades.push_back(boost::uuids::to_string(schedules[position].trade_id));
            roles.push_back(schedules[position].owner_role);
            numbers.push_back(std::to_string(schedules[position].owner_number));
            kinds.push_back(schedules[position].generated_kind);
        }
        try {
            const auto again = repository::generated_schedule_repository().read_latest(
                ctx_, trades, roles, numbers, kinds);
            const auto still = stale_by_calendar(again, notice.changes, notice.changed_at);
            if (!still.empty())
                write_marks(ctx_, marked(again, still, ctx_));
            written += still.size();
        } catch (const std::exception& e) {
            unmarked += part.size();
            ORES_LOG_SEV(calendar_staleness_lg(), error)
                << "Marking " << part.size()
                << " generated schedule(s) stale failed a second time; they stay current: "
                << e.what();
        }
    }

    ORES_LOG_SEV(calendar_staleness_lg(), info)
        << "Read " << schedules.size() << " generated schedule(s) that read a changed calendar "
        << "in its changed days, of " << notice.changes.size() << " changed calendar(s); marked "
        << written << " stale, " << unmarked << " left unmarked after a failure.";
    return written;
}

}
