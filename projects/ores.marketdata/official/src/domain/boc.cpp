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
#include "ores.marketdata.official/domain/boc.hpp"
#include "ores.marketdata.official/domain/published_text.hpp"
#include "ores.platform/time/datetime.hpp"
#include <boost/json/parse.hpp>
#include <boost/json/value.hpp>
#include <algorithm>
#include <format>
#include <optional>
#include <utility>

namespace ores::marketdata::official::domain {

namespace {

/**
 * @brief The value a Valet observation states for @p series, or nothing when it states none.
 *
 * The Bank writes a series it holds no value for as an empty string or as null, and either is an
 * observation the window does not have. A value that is text is kept as the Bank published it;
 * a value of another shape is one this reader does not know, and is not guessed at.
 */
std::expected<std::optional<std::string>, std::string>
cell_text(const boost::json::object& row, std::string_view series, std::string_view date) {
    const auto* cell = row.if_contains(series);
    if (cell == nullptr)
        return std::optional<std::string>{};
    // A cell of another shape is one this reader does not know, and is refused rather than read
    // as an absence: a Bank that renamed the value would otherwise be read as publishing nothing.
    if (!cell->is_object())
        return std::unexpected("the observation of " + std::string(date) + " states " +
                               std::string(series) + " as no object");
    const auto* value = cell->as_object().if_contains("v");
    if (value == nullptr)
        return std::unexpected("the observation of " + std::string(date) + " states " +
                               std::string(series) + " with no value");
    if (value->is_null())
        return std::optional<std::string>{};
    if (!value->is_string())
        return std::unexpected("the observation of " + std::string(date) +
                               " holds no value as text");
    const auto text = value->as_string();
    if (text.empty())
        return std::optional<std::string>{};
    return std::optional<std::string>{std::string(text)};
}

}

std::expected<std::vector<published_fixing>, std::string>
parse_valet_text_observations(std::string_view json, std::string_view series) {
    boost::system::error_code ec;
    const auto doc = boost::json::parse(json, ec);
    if (ec)
        return std::unexpected("the observations are not JSON: " + ec.message());
    const auto* top = doc.if_object();
    const auto* rows = top == nullptr ? nullptr : top->if_contains("observations");
    if (rows == nullptr || !rows->is_array())
        return std::unexpected("the answer holds no list of observations");
    std::vector<published_fixing> out;
    bool names_the_series = false;
    for (const auto& item : rows->as_array()) {
        const auto* row = item.if_object();
        if (row == nullptr)
            return std::unexpected("an observation is not an object");
        const auto* date = row->if_contains("d");
        if (date == nullptr || !date->is_string())
            return std::unexpected("an observation lacks its date");
        if (row->if_contains(series) != nullptr)
            names_the_series = true;
        auto text = cell_text(*row, series, date->as_string());
        if (!text)
            return std::unexpected(text.error());
        if (!*text)
            continue;
        auto parsed = date_of(date->as_string());
        if (!parsed)
            return std::unexpected(parsed.error());
        out.push_back({*parsed, std::string(series), std::move(**text)});
    }
    if (!rows->as_array().empty() && !names_the_series)
        return std::unexpected("no observation names the series '" + std::string(series) + "'");
    return out;
}

std::expected<std::vector<published_fixing>, std::string>
parse_valet_observations(std::string_view json, std::string_view series) {
    auto read = parse_valet_text_observations(json, series);
    if (!read)
        return std::unexpected(read.error());
    for (auto& fixing : *read) {
        auto decimal = decimal_of_percent(fixing.value);
        if (!decimal)
            return std::unexpected(decimal.error());
        fixing.value = std::move(*decimal);
    }
    return read;
}

std::expected<std::map<std::string, std::vector<published_fixing>, std::less<>>, std::string>
parse_valet_series_text(std::string_view json, const std::vector<std::string>& series) {
    boost::system::error_code ec;
    const auto doc = boost::json::parse(json, ec);
    if (ec)
        return std::unexpected("the observations are not JSON: " + ec.message());
    const auto* top = doc.if_object();
    const auto* rows = top == nullptr ? nullptr : top->if_contains("observations");
    if (rows == nullptr || !rows->is_array())
        return std::unexpected("the answer holds no list of observations");
    // The answer lists every series it holds, whether or not the window gave it a value, so a
    // series it does not list is one the Bank no longer publishes under that name.
    const auto* detail = top->if_contains("seriesDetail");
    for (const auto& one : series)
        if (detail == nullptr || !detail->is_object() ||
            detail->as_object().if_contains(one) == nullptr)
            return std::unexpected("the answer names no series '" + one + "'");

    std::map<std::string, std::vector<published_fixing>, std::less<>> out;
    for (const auto& one : series)
        out.emplace(one, std::vector<published_fixing>{});
    for (const auto& item : rows->as_array()) {
        const auto* row = item.if_object();
        if (row == nullptr)
            return std::unexpected("an observation is not an object");
        const auto* date = row->if_contains("d");
        if (date == nullptr || !date->is_string())
            return std::unexpected("an observation lacks its date");
        auto parsed = date_of(date->as_string());
        if (!parsed)
            return std::unexpected(parsed.error());
        for (const auto& one : series) {
            auto text = cell_text(*row, one, date->as_string());
            if (!text)
                return std::unexpected(text.error());
            if (!*text)
                continue;
            out[one].push_back({*parsed, one, std::move(**text)});
        }
    }
    return out;
}

std::optional<std::string> pair_of_valet_series(std::string_view series) {
    const auto capitals = [](char c) {
        return c >= 'A' && c <= 'Z';
    };
    if (series.size() != 8 || series.substr(0, 2) != "FX" || !std::ranges::all_of(series, capitals))
        return std::nullopt;
    std::string pair(series.substr(2, 3));
    pair.push_back('/');
    pair.append(series.substr(5, 3));
    return pair;
}

boc_fetcher::boc_fetcher(http::client::net::transport& transport, std::string base_url)
    : transport_(transport)
    , base_url_(std::move(base_url)) {
    while (!base_url_.empty() && base_url_.back() == '/')
        base_url_.pop_back();
}

std::expected<std::vector<std::string>, std::string> boc_fetcher::universe(std::string_view key) {
    if (key.empty() || !std::ranges::all_of(key, [](char c) {
            return (c >= 'A' && c <= 'Z') || (c >= '0' && c <= '9') || c == '.' || c == '_';
        }))
        return std::unexpected("'" + std::string(key) +
                               "' is not a series name: it holds only capitals, digits, dots "
                               "and underscores");
    return std::vector<std::string>{std::string(key)};
}

std::expected<std::vector<published_fixing>, std::string> boc_fetcher::fixings(
    std::string_view key, std::chrono::year_month_day from, std::chrono::year_month_day to) {
    if (auto known = universe(key); !known)
        return std::unexpected(known.error());
    auto body = read_body(transport_,
                          std::format("{}/valet/observations/{}/json?start_date={}&end_date={}",
                                      base_url_,
                                      key,
                                      ores::platform::time::datetime::to_iso8601_date(from),
                                      ores::platform::time::datetime::to_iso8601_date(to)));
    if (!body)
        return std::unexpected(body.error());
    auto read = parse_valet_observations(*body, key);
    if (!read)
        return std::unexpected(read.error());
    // The API honours the window; the filter keeps the fetcher's contract if it does not.
    std::erase_if(*read, [&](const published_fixing& f) { return f.date < from || f.date > to; });
    return read;
}


boc_fx_fetcher::boc_fx_fetcher(http::client::net::transport& transport, std::string base_url)
    : transport_(transport)
    , base_url_(std::move(base_url)) {
    while (!base_url_.empty() && base_url_.back() == '/')
        base_url_.pop_back();
}

namespace {

/// The series a source's key names: one, or a list of them separated by commas.
std::expected<std::vector<std::string>, std::string> series_of_key(std::string_view key) {
    std::vector<std::string> out;
    for (std::size_t start = 0; start <= key.size();) {
        const auto comma = key.find(',', start);
        const auto end = comma == std::string_view::npos ? key.size() : comma;
        const auto series = key.substr(start, end - start);
        if (!pair_of_valet_series(series))
            return std::unexpected("'" + std::string(series) +
                                   "' is not an exchange rate series: its name is FX and six "
                                   "capitals, such as FXIDRCAD");
        out.emplace_back(series);
        start = end + 1;
    }
    return out;
}

}

std::expected<std::vector<std::string>, std::string>
boc_fx_fetcher::universe(std::string_view key) {
    auto series = series_of_key(key);
    if (!series)
        return std::unexpected(series.error());
    std::vector<std::string> out;
    out.reserve(series->size());
    for (const auto& one : *series)
        out.push_back(*pair_of_valet_series(one));
    return out;
}

std::expected<std::vector<published_fixing>, std::string> boc_fx_fetcher::fixings(
    std::string_view key, std::chrono::year_month_day from, std::chrono::year_month_day to) {
    // The Bank answers a list of series in one document, so a source reads all of its series
    // at one request and not one request a series. The key is the list it names.
    if (auto series = series_of_key(key); !series)
        return std::unexpected(series.error());
    auto body = read_body(transport_,
                          std::format("{}/valet/observations/{}/json?start_date={}&end_date={}",
                                      base_url_,
                                      key,
                                      ores::platform::time::datetime::to_iso8601_date(from),
                                      ores::platform::time::datetime::to_iso8601_date(to)));
    if (!body)
        return std::unexpected(body.error());
    auto read = parse(key, *body);
    if (!read)
        return std::unexpected(read.error());
    std::erase_if(*read, [&](const published_fixing& f) { return f.date < from || f.date > to; });
    return read;
}

std::expected<std::vector<published_fixing>, std::string>
boc_fx_fetcher::parse(std::string_view key, std::string_view body) {
    auto series = series_of_key(key);
    if (!series)
        return std::unexpected(series.error());
    auto read = parse_valet_series_text(body, *series);
    if (!read)
        return std::unexpected(read.error());
    std::vector<published_fixing> out;
    for (const auto& one : *series) {
        // The series states its pair, so every value of it is that pair's, whichever series
        // cell the answer happened to name.
        for (auto& fixing : (*read)[one]) {
            fixing.external_id = *pair_of_valet_series(one);
            out.push_back(std::move(fixing));
        }
    }
    return out;
}

}
