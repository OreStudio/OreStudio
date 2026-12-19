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
#include <boost/json/parse.hpp>
#include <boost/json/value.hpp>
#include <array>
#include <format>
#include <iterator>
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

std::expected<std::vector<published_fixing>, std::string>
parse_fred_observations(std::string_view json, std::string_view series) {
    boost::system::error_code ec;
    const auto doc = boost::json::parse(json, ec);
    if (ec)
        return std::unexpected("the series is not JSON: " + ec.message());
    const auto* root = doc.if_object();
    const auto* observations = root == nullptr ? nullptr : root->if_contains("observations");
    if (observations == nullptr || !observations->is_array())
        return std::unexpected("the answer holds no observations array");
    std::vector<published_fixing> out;
    for (const auto& item : observations->as_array()) {
        const auto* entry = item.if_object();
        const auto* date = entry == nullptr ? nullptr : entry->if_contains("date");
        const auto* value = entry == nullptr ? nullptr : entry->if_contains("value");
        if (date == nullptr || !date->is_string() || value == nullptr || !value->is_string())
            return std::unexpected("an observation of the series has no text date and value");
        if (fred_holds_no_value(value->as_string()))
            continue;
        auto parsed = date_of(date->as_string());
        if (!parsed)
            return std::unexpected(parsed.error());
        auto decimal = decimal_of_percent(value->as_string());
        if (!decimal)
            return std::unexpected(decimal.error());
        out.push_back({*parsed, std::string(series), std::move(*decimal)});
    }
    return out;
}

fred_cmt_fetcher::fred_cmt_fetcher(http::client::net::transport& transport,
                                   std::string base_url,
                                   std::expected<std::string, std::string> api_key)
    : transport_(transport)
    , base_url_(std::move(base_url))
    , api_key_(std::move(api_key)) {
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
    if (!api_key_)
        return std::unexpected("the FRED API needs a key: " + api_key_.error());
    const auto first = ores::platform::time::datetime::to_iso8601_date(from);
    const auto last = ores::platform::time::datetime::to_iso8601_date(to);
    std::vector<published_fixing> read;
    // A curve short of a term is not the curve, so a series that cannot be read fails the window.
    for (const auto series : fred_cmt_series()) {
        auto body = read_body(transport_,
                              std::format("{}/fred/series/observations?series_id={}"
                                          "&observation_start={}&observation_end={}"
                                          "&file_type=json&api_key={}",
                                          base_url_,
                                          series,
                                          first,
                                          last,
                                          *api_key_));
        if (!body)
            return std::unexpected(body.error());
        auto one = parse_fred_observations(*body, series);
        if (!one)
            return std::unexpected(std::format(
                "the series {} cannot be read: {}", std::string(series), one.error()));
        read.insert(read.end(),
                    std::make_move_iterator(one->begin()),
                    std::make_move_iterator(one->end()));
    }
    std::erase_if(read, [&](const published_fixing& f) { return f.date < from || f.date > to; });
    ORES_LOG_SEV(fred_lg(), ores::logging::debug)
        << "The curve held " << read.size() << " fixing(s) from " << first << " to " << last;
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
