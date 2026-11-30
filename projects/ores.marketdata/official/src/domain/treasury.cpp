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
#include "ores.marketdata.official/domain/treasury.hpp"
#include "ores.marketdata.official/domain/published_text.hpp"
#include <array>
#include <charconv>
#include <format>
#include <optional>
#include <utility>

namespace ores::marketdata::official::domain {

// The helpers carry the publisher's name because a unity build merges this file with the other
// fetchers, whose file-local helpers would otherwise collide.
namespace {

constexpr std::string_view par_yield_key = "PAR_YIELD";

/// A column of the Treasury's file and the tenor code it publishes.
struct term_column final {
    std::string_view header;
    std::string_view tenor;
};

constexpr std::array<term_column, 13> term_columns{{
    {"1 Mo", "1M"},
    {"2 Mo", "2M"},
    {"3 Mo", "3M"},
    {"4 Mo", "4M"},
    {"6 Mo", "6M"},
    {"1 Yr", "1Y"},
    {"2 Yr", "2Y"},
    {"3 Yr", "3Y"},
    {"5 Yr", "5Y"},
    {"7 Yr", "7Y"},
    {"10 Yr", "10Y"},
    {"20 Yr", "20Y"},
    {"30 Yr", "30Y"},
}};

std::string_view treasury_header_name(std::string_view cell) {
    if (cell.size() >= 2 && cell.front() == '"' && cell.back() == '"')
        return cell.substr(1, cell.size() - 2);
    return cell;
}

std::optional<int> whole_number_of_treasury_digits(std::string_view text) {
    int value = 0;
    const auto [end, ec] = std::from_chars(text.data(), text.data() + text.size(), value);
    if (ec != std::errc{} || end != text.data() + text.size())
        return std::nullopt;
    return value;
}

/// The date of a text of digits in the order month, day and year, such as =11/27/2026=.
std::expected<std::chrono::year_month_day, std::string> treasury_date_of(std::string_view text) {
    const auto parts = cells_of(text, '/');
    if (parts.size() == 3) {
        const auto month = whole_number_of_treasury_digits(parts[0]);
        const auto day = whole_number_of_treasury_digits(parts[1]);
        const auto year = whole_number_of_treasury_digits(parts[2]);
        if (month && day && year) {
            const std::chrono::year_month_day date{
                std::chrono::year{*year},
                std::chrono::month{static_cast<unsigned>(*month)},
                std::chrono::day{static_cast<unsigned>(*day)}};
            if (date.ok())
                return date;
        }
    }
    return std::unexpected(std::format("'{}' is not a date of the form MM/DD/YYYY", text));
}

}

const std::vector<std::string>& treasury_terms() {
    static const std::vector<std::string> terms = [] {
        std::vector<std::string> out;
        for (const auto& c : term_columns)
            out.emplace_back(c.tenor);
        return out;
    }();
    return terms;
}

std::expected<std::vector<published_fixing>, std::string>
parse_treasury_par_yields(std::string_view text) {
    const auto lines = lines_of(text);
    if (lines.empty())
        return std::vector<published_fixing>{};
    std::vector<std::string_view> header;
    for (const auto cell : cells_of(lines.front(), ','))
        header.push_back(treasury_header_name(cell));
    const auto date_at = column_of(header, "Date");
    if (!date_at)
        return std::unexpected("the answer is not a par yield curve file: it names no Date column");

    std::vector<std::pair<std::size_t, std::string_view>> read;
    for (const auto& c : term_columns)
        if (const auto at = column_of(header, c.header))
            read.emplace_back(*at, c.tenor);
    if (read.empty())
        return std::unexpected("the answer is not a par yield curve file: it names no term");

    std::vector<published_fixing> out;
    for (std::size_t i = 1; i < lines.size(); ++i) {
        const auto cells = cells_of(lines[i], ',');
        if (cells.size() != header.size())
            return std::unexpected(std::format(
                "row {} has {} cells where its header has {}", i, cells.size(), header.size()));
        auto date = treasury_date_of(cells[*date_at]);
        if (!date)
            return std::unexpected(date.error());
        for (const auto& [at, tenor] : read) {
            // A term the Treasury did not publish that day is an empty cell.
            if (cells[at].empty())
                continue;
            auto value = decimal_of_percent(cells[at]);
            if (!value)
                return std::unexpected(value.error());
            out.push_back({*date, std::string(tenor), std::move(*value)});
        }
    }
    return out;
}

treasury_fetcher::treasury_fetcher(http::client::net::transport& transport, std::string base_url)
    : transport_(transport)
    , base_url_(std::move(base_url)) {
    while (!base_url_.empty() && base_url_.back() == '/')
        base_url_.pop_back();
}

std::expected<std::vector<std::string>, std::string>
treasury_fetcher::universe(std::string_view key) {
    if (key != par_yield_key)
        return std::unexpected("'" + std::string(key) +
                               "' is not a series of the US Treasury's par yield curve files: "
                               "the only one is PAR_YIELD");
    return treasury_terms();
}

std::expected<std::vector<published_fixing>, std::string> treasury_fetcher::fixings(
    std::string_view key, std::chrono::year_month_day from, std::chrono::year_month_day to) {
    if (auto known = universe(key); !known)
        return std::unexpected(known.error());
    // A year that cannot be read fails the whole window rather than leaving a hole in it. The
    // source sends each term only past the last day it sent, so the next poll reads the window
    // again and loses nothing.
    std::vector<published_fixing> out;
    for (auto y = from.year(); y <= to.year(); ++y) {
        const auto year = static_cast<int>(y);
        auto body = read_body(transport_,
                              std::format("{}/resource-center/data-chart-center/interest-rates/"
                                          "daily-treasury-rates.csv/{}/all?type="
                                          "daily_treasury_yield_curve&field_tdr_date_value={}"
                                          "&page&_format=csv",
                                          base_url_,
                                          year,
                                          year));
        if (!body)
            return std::unexpected(body.error());
        auto read = parse_treasury_par_yields(*body);
        if (!read)
            return std::unexpected(read.error());
        for (auto& f : *read)
            if (f.date >= from && f.date <= to)
                out.push_back(std::move(f));
    }
    return out;
}

}
