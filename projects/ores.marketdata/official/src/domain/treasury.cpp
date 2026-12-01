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
#include "ores.logging/logger.hpp"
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

auto& treasury_lg() {
    static auto instance = ores::logging::make_logger("ores.marketdata.official.domain.treasury");
    return instance;
}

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

bool treasury_fetcher::reads_its_format() const {
    return std::ranges::find(formats(), format_) != formats().end();
}

const std::vector<std::string>& treasury_fetcher::formats() {
    static const std::vector<std::string> known{"csv"};
    return known;
}

namespace {

/// The formats treasury_fetcher reads, as one line, such as =csv=.
std::string treasury_formats_line(const std::vector<std::string>& formats) {
    std::string line;
    for (const auto& format : formats)
        line += (line.empty() ? "" : ", ") + format;
    return line;
}

}

treasury_fetcher::treasury_fetcher(http::client::net::transport& transport,
                                   std::string base_url,
                                   std::string format)
    : transport_(transport)
    , base_url_(std::move(base_url))
    , format_(std::move(format)) {
    while (!base_url_.empty() && base_url_.back() == '/')
        base_url_.pop_back();
    // The setting is stated once here, so the log names it even when no window is asked for, and
    // every window is refused until it names a shape this build reads.
    if (!reads_its_format())
        ORES_LOG_SEV(treasury_lg(), ores::logging::warn)
            << "The US Treasury's par yield curve is set to be read as '" << format_
            << "', and this build reads only " << treasury_formats_line(formats());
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
    // The export is the one shape this build reads. Another shape, such as the data API the
    // publisher's site now also states, is a reader beside this one and a setting that names it.
    if (!reads_its_format())
        return std::unexpected(std::format(
            "the US Treasury's par yield curve is set to be read as '{}', and this build reads "
            "only {}: no window is read until the setting names one of them",
            format_,
            treasury_formats_line(formats())));
    // A year that cannot be read fails the whole window rather than leaving a hole in it. The
    // source sends each term only past the last day it sent, so the next poll reads the window
    // again and loses nothing.
    std::vector<published_fixing> out;
    std::size_t years = 0;
    std::size_t absent = 0;
    for (auto y = from.year(); y <= to.year(); ++y) {
        ++years;
        const auto year = static_cast<int>(y);
        // The Treasury's archive begins in 1990, and a window that reaches before it asks for
        // years the publisher holds no file for. Such a year holds nothing and costs nothing;
        // a window wider than the archive is a window, not a fault.
        auto body = read_body_or_absent(transport_,
                                        std::format("{}/resource-center/data-chart-center/"
                                                    "interest-rates/daily-treasury-rates.csv/{}/all"
                                                    "?type=daily_treasury_yield_curve"
                                                    "&field_tdr_date_value={}&page&_format=csv",
                                                    base_url_,
                                                    year,
                                                    year));
        if (!body)
            return std::unexpected(body.error());
        if (!body->has_value()) {
            ++absent;
            ORES_LOG_SEV(treasury_lg(), ores::logging::debug)
                << "The Treasury held no par yield file for " << year;
            continue;
        }
        auto read = parse_treasury_par_yields(**body);
        if (!read) {
            ORES_LOG_SEV(treasury_lg(), ores::logging::warn)
                << "The par yield file of " << year << " cannot be read: " << read.error();
            return std::unexpected(read.error());
        }
        ORES_LOG_SEV(treasury_lg(), ores::logging::debug)
            << "The par yield file of " << year << " held " << read->size() << " fixing(s)";
        for (auto& f : *read)
            if (f.date >= from && f.date <= to)
                out.push_back(std::move(f));
    }
    // A window whose every year is missing is not a quiet window: the publisher holds no file
    // for a date range the source was told to read, which is a fault of the window or of the
    // publisher's archive. It fails, so the source states it, waits longer before asking again,
    // and asks for the same window rather than moving on as if it had been read.
    if (years > 0 && absent == years) {
        const auto why = std::format("the Treasury held no par yield file for any of the {} "
                                     "year(s) from {} to {}",
                                     years,
                                     from,
                                     to);
        ORES_LOG_SEV(treasury_lg(), ores::logging::warn) << why;
        return std::unexpected(why);
    }
    return out;
}

}
