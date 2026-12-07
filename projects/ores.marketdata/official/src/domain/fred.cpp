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
#include "ores.marketdata.official/domain/fred.hpp"
#include "ores.logging/logger.hpp"
#include "ores.marketdata.official/domain/published_text.hpp"
#include "ores.platform/time/datetime.hpp"
#include <array>
#include <format>
#include <utility>

namespace ores::marketdata::official::domain {

// The helpers carry the supplier's name because a unity build merges this file with the other
// fetchers, whose file-local helpers would otherwise collide.
namespace {

constexpr std::string_view fred_cmt_key = "CMT";

/// The header column of the observation's date, as the Fed names it.
constexpr std::string_view fred_date_column = "observation_date";

auto& fred_lg() {
    static auto instance = ores::logging::make_logger("ores.marketdata.official.domain.fred");
    return instance;
}

constexpr std::array<std::string_view, 11> fred_cmt_ids{{
    "DGS1MO",
    "DGS3MO",
    "DGS6MO",
    "DGS1",
    "DGS2",
    "DGS3",
    "DGS5",
    "DGS7",
    "DGS10",
    "DGS20",
    "DGS30",
}};

/// A cell that states no value, which the Fed writes as an empty cell or as a dot.
bool fred_holds_no_value(std::string_view cell) {
    return cell.empty() || cell == ".";
}

}

std::span<const std::string_view> fred_cmt_series() {
    return fred_cmt_ids;
}

std::expected<std::vector<published_fixing>, std::string>
parse_fred_cmt(std::string_view text, std::span<const std::string_view> series) {
    const auto lines = lines_of(text);
    if (lines.empty())
        return std::vector<published_fixing>{};
    std::vector<std::string_view> header;
    for (const auto cell : cells_of(lines.front(), ','))
        header.push_back(cell);
    const auto date_at = column_of(header, fred_date_column);
    if (!date_at)
        return std::unexpected(std::format(
            "the answer is not a series of the Fed's constant maturity rates: it names no {} "
            "column",
            fred_date_column));
    std::vector<std::size_t> value_at;
    value_at.reserve(series.size());
    for (const auto one : series) {
        const auto at = column_of(header, one);
        if (!at)
            return std::unexpected(
                std::format("the answer names no '{}' column", std::string(one)));
        value_at.push_back(*at);
    }

    std::vector<published_fixing> out;
    for (std::size_t i = 1; i < lines.size(); ++i) {
        const auto cells = cells_of(lines[i], ',');
        if (cells.size() != header.size())
            return std::unexpected(std::format(
                "row {} has {} cells where its header has {}", i, cells.size(), header.size()));
        auto date = date_of(cells[*date_at]);
        if (!date)
            return std::unexpected(date.error());
        for (std::size_t s = 0; s < series.size(); ++s) {
            const auto cell = cells[value_at[s]];
            // A day the series does not state, such as a market holiday, holds no fixing.
            if (fred_holds_no_value(cell))
                continue;
            auto value = decimal_of_percent(cell);
            if (!value)
                return std::unexpected(value.error());
            out.push_back({*date, std::string(series[s]), std::move(*value)});
        }
    }
    return out;
}

fred_cmt_fetcher::fred_cmt_fetcher(http::client::net::transport& transport, std::string base_url)
    : transport_(transport)
    , base_url_(std::move(base_url)) {
    while (!base_url_.empty() && base_url_.back() == '/')
        base_url_.pop_back();
}

std::expected<std::vector<std::string>, std::string>
fred_cmt_fetcher::universe(std::string_view key) {
    if (key != fred_cmt_key)
        return std::unexpected(std::format(
            "'{}' is not a series of the Fed's constant maturity rates: the only one is {}",
            key,
            fred_cmt_key));
    const auto series = fred_cmt_series();
    return std::vector<std::string>(series.begin(), series.end());
}

std::expected<std::vector<published_fixing>, std::string> fred_cmt_fetcher::fixings(
    std::string_view key, std::chrono::year_month_day from, std::chrono::year_month_day to) {
    if (auto known = universe(key); !known)
        return std::unexpected(known.error());
    if (to < from)
        return std::vector<published_fixing>{};
    // The Fed answers a list of series in one document when each states its own first and
    // last day. A request that states one pair for the list is answered with the whole
    // history of every series, so the pair is repeated, once a series.
    const auto first = ores::platform::time::datetime::to_iso8601_date(from);
    const auto last = ores::platform::time::datetime::to_iso8601_date(to);
    std::string ids;
    std::string starts;
    std::string ends;
    for (const auto series : fred_cmt_series()) {
        const std::string_view comma = ids.empty() ? "" : ",";
        ids.append(comma).append(series);
        starts.append(comma).append(first);
        ends.append(comma).append(last);
    }
    auto body = read_body_or_absent(
        transport_,
        std::format("{}/graph/fredgraph.csv?id={}&cosd={}&coed={}", base_url_, ids, starts, ends));
    if (!body)
        return std::unexpected(body.error());
    // Every series the universe states is one the Fed publishes, so an absence is the curve
    // having moved or stopped, and not a window the Fed holds nothing for.
    if (!body->has_value())
        return std::unexpected("the Fed holds no curve of the series its own list states");
    auto read = parse(key, **body);
    if (!read)
        return std::unexpected(read.error());
    // A series that holds no day of the window is answered with its whole history, so the
    // answer is cut to the window.
    std::erase_if(*read, [&](const published_fixing& f) { return f.date < from || f.date > to; });
    ORES_LOG_SEV(fred_lg(), ores::logging::debug)
        << "The curve held " << read->size() << " fixing(s) from " << first << " to " << last;
    return read;
}

std::expected<std::vector<published_fixing>, std::string>
fred_cmt_fetcher::parse(std::string_view key, std::string_view body) {
    if (auto known = universe(key); !known)
        return std::unexpected(known.error());
    auto read = parse_fred_cmt(body, fred_cmt_series());
    if (!read)
        return std::unexpected("the curve cannot be read: " + read.error());
    return read;
}

}
