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

struct fred_series final {
    std::string_view id;
};

constexpr std::array<fred_series, 11> fred_cmt_ids{{
    {"DGS1MO"},
    {"DGS3MO"},
    {"DGS6MO"},
    {"DGS1"},
    {"DGS2"},
    {"DGS3"},
    {"DGS5"},
    {"DGS7"},
    {"DGS10"},
    {"DGS20"},
    {"DGS30"},
}};

/// A cell that states no value, which the Fed writes as an empty cell or as a dot.
bool fred_holds_no_value(std::string_view cell) {
    return cell.empty() || cell == ".";
}

}

const std::vector<std::string>& fred_cmt_series() {
    static const std::vector<std::string> series = [] {
        std::vector<std::string> out;
        for (const auto& s : fred_cmt_ids)
            out.emplace_back(s.id);
        return out;
    }();
    return series;
}

std::expected<std::vector<published_fixing>, std::string>
parse_fred_cmt(std::string_view text, std::string_view series) {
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
    const auto value_at = column_of(header, series);
    if (!value_at)
        return std::unexpected(
            std::format("the answer names no '{}' column", std::string(series)));

    std::vector<published_fixing> out;
    for (std::size_t i = 1; i < lines.size(); ++i) {
        const auto cells = cells_of(lines[i], ',');
        if (cells.size() != header.size())
            return std::unexpected(std::format(
                "row {} has {} cells where its header has {}", i, cells.size(), header.size()));
        auto date = date_of(cells[*date_at]);
        if (!date)
            return std::unexpected(date.error());
        // A day the series does not state, such as a market holiday, holds no fixing.
        if (fred_holds_no_value(cells[*value_at]))
            continue;
        auto value = decimal_of_percent(cells[*value_at]);
        if (!value)
            return std::unexpected(value.error());
        out.push_back({*date, std::string(series), std::move(*value)});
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
        return std::unexpected("'" + std::string(key) +
                               "' is not a series of the Fed's constant maturity rates: the only "
                               "one is CMT");
    return fred_cmt_series();
}

std::expected<std::vector<published_fixing>, std::string> fred_cmt_fetcher::fixings(
    std::string_view key, std::chrono::year_month_day from, std::chrono::year_month_day to) {
    if (auto known = universe(key); !known)
        return std::unexpected(known.error());
    if (to < from)
        return std::vector<published_fixing>{};
    // A series that cannot be read fails the whole window rather than leaving a hole in it. The
    // source sends each id only past the last day it sent, so the next poll reads the window
    // again and loses nothing.
    std::vector<published_fixing> out;
    for (const auto& series : fred_cmt_series()) {
        const auto url = std::format("{}/graph/fredgraph.csv?id={}&cosd={}&coed={}",
                                     base_url_,
                                     series,
                                     iso(from),
                                     iso(to));
        auto body = read_body_or_absent(transport_, url);
        if (!body)
            return std::unexpected(body.error());
        // Every series the universe states is one the Fed publishes, so an absence is the
        // series having moved or stopped, and not a window the Fed holds nothing for.
        if (!body->has_value())
            return std::unexpected(std::format(
                "the Fed holds no series '{}', which its own list of the curve states", series));
        auto read = parse_fred_cmt(**body, series);
        if (!read)
            return std::unexpected(
                std::format("the series '{}' cannot be read: {}", series, read.error()));
        ORES_LOG_SEV(fred_lg(), ores::logging::debug)
            << "The series '" << series << "' held " << read->size() << " fixing(s)";
        for (auto& f : *read)
            if (f.date >= from && f.date <= to)
                out.push_back(std::move(f));
    }
    return out;
}

}
