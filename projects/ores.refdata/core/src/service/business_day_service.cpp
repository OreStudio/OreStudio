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
 *
 */
#include "ores.refdata.core/service/business_day_service.hpp"
#include "ores.analytics.quant/domain/business_day_mask.hpp"
#include "ores.database/domain/context.hpp"
#include "ores.refdata.core/service/calendar_day_service.hpp"
#include <algorithm>
#include <chrono>
#include <cstddef>
#include <cstdint>
#include <expected>
#include <map>
#include <optional>
#include <stdexcept>
#include <string>
#include <string_view>
#include <utility>
#include <vector>

namespace ores::refdata::service {

namespace {

using ores::analytics::quant::domain::date_horizon;
using namespace std::chrono;

constexpr std::size_t word_bits = 64;

/// The horizon @c null_calendar_code answers over when no other calendar
/// narrows it: the years QuantLib's dates span.
constexpr date_horizon widest_horizon{sys_days{year{1900} / January / 1},
                                      sys_days{year{2199} / December / 31}};

/// The days of one calendar, one flag per day from the first, and the codes
/// of the calendars the flags were read from.
struct calendar_days final {
    date_horizon horizon;
    std::vector<bool> open;
    std::vector<std::string> codes;

    [[nodiscard]] bool is_open(sys_days date) const {
        return open[static_cast<std::size_t>((date - horizon.first).count())];
    }
};

using read_result = std::expected<calendar_days, std::string>;

read_result read_calendar(const business_day_service::day_source& days, const std::string& code) {
    const auto rows = days(code);
    if (rows.empty())
        return std::unexpected{"calendar '" + code + "' has no materialised days for this party"};

    calendar_days result;
    result.horizon = {sys_days{rows.front().date}, sys_days{rows.back().date}};
    if (rows.size() != result.horizon.day_count())
        return std::unexpected{"the days of calendar '" + code +
                               "' do not cover every day from its first to its last"};

    result.open.reserve(rows.size());
    auto expected = result.horizon.first;
    for (const auto& row : rows) {
        if (sys_days{row.date} != expected)
            return std::unexpected{"the days of calendar '" + code +
                                   "' do not cover every day from its first to its last"};
        result.open.push_back(row.is_business_day);
        ++expected;
    }
    result.codes.push_back(code);
    return result;
}

std::string_view trimmed(std::string_view text) {
    constexpr std::string_view white_space = " \t\r\n";
    const auto first = text.find_first_not_of(white_space);
    if (first == std::string_view::npos)
        return {};
    return text.substr(first, text.find_last_not_of(white_space) - first + 1);
}

/// The member codes of an expression, in its order.
std::vector<std::string> members_of(std::string_view expression) {
    std::vector<std::string> members;
    while (true) {
        const auto comma = expression.find(',');
        members.emplace_back(trimmed(expression.substr(0, comma)));
        if (comma == std::string_view::npos)
            return members;
        expression.remove_prefix(comma + 1);
    }
}

/// The calendars of one request, each code read once.
class calendar_reader final {
public:
    explicit calendar_reader(const business_day_service::day_source& days)
        : days_(days) {}

    const read_result& member(const std::string& code) {
        if (const auto found = codes_.find(code); found != codes_.end())
            return found->second;
        return codes_.emplace(code, read_calendar(days_, code)).first->second;
    }

private:
    const business_day_service::day_source& days_;
    std::map<std::string, read_result, std::less<>> codes_;
};

} // namespace

business_day_service::business_day_service(const context& ctx)
    : days_([days = calendar_day_service{ctx}](const std::string& code) {
        return days.days(code);
    }) {}

business_day_service::business_day_service(day_source days)
    : days_(std::move(days)) {}

std::vector<messaging::business_day_calendar>
business_day_service::business_days(std::span<const std::string> expressions) const {
    if (expressions.size() > max_business_day_expressions)
        throw std::invalid_argument("A request for business days holds " +
                                    std::to_string(expressions.size()) +
                                    " expressions; the most it may hold is " +
                                    std::to_string(max_business_day_expressions));

    calendar_reader calendars(days_);

    std::vector<messaging::business_day_calendar> answers;
    answers.reserve(expressions.size());
    for (const auto& expression : expressions) {
        auto& answer = answers.emplace_back();
        answer.expression = expression;

        auto horizon = widest_horizon;
        std::vector<const calendar_days*> members;
        for (const auto& code : members_of(expression)) {
            if (code.empty()) {
                answer.reason = "the expression names no calendar";
                break;
            }
            if (code == null_calendar_code)
                continue;

            const auto& read = calendars.member(code);
            if (!read) {
                answer.reason = read.error();
                break;
            }
            members.push_back(&*read);
            horizon.first = std::max(horizon.first, read->horizon.first);
            horizon.last = std::min(horizon.last, read->horizon.last);
        }
        if (!answer.reason.empty())
            continue;
        if (horizon.last < horizon.first) {
            answer.reason = "the calendars of the expression share no day";
            continue;
        }

        const auto day_count = horizon.day_count();
        answer.words.assign((day_count + word_bits - 1) / word_bits, 0);
        for (std::size_t bit = 0; bit < day_count; ++bit) {
            const auto date = horizon.first + days{static_cast<std::int64_t>(bit)};
            const auto open = std::ranges::all_of(
                members, [date](const calendar_days* member) { return member->is_open(date); });
            if (open)
                answer.words[bit / word_bits] |= std::uint64_t{1} << (bit % word_bits);
        }
        answer.horizon_first = year_month_day{horizon.first};
        answer.horizon_last = year_month_day{horizon.last};
        for (const auto* member : members)
            answer.calendar_codes.insert(
                answer.calendar_codes.end(), member->codes.begin(), member->codes.end());
        std::ranges::sort(answer.calendar_codes);
        const auto repeated = std::ranges::unique(answer.calendar_codes);
        answer.calendar_codes.erase(repeated.begin(), repeated.end());
        answer.resolved = true;
    }
    return answers;
}

} // namespace ores::refdata::service
