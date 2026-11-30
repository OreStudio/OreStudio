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
#include "ores.synthetic.api/feeds/index_fixings.hpp"
#include "ores.analytics.quant/math/rng_stream.hpp"
#include "ores.marketdata.api/datum/market_index.hpp"
#include "ores.marketdata.api/datum/oresmd_uri_codec.hpp"
#include <algorithm>
#include <cctype>
#include <cmath>
#include <deque>
#include <format>
#include <string>
#include <utility>

namespace ores::synthetic::feed {

namespace {

/**
 * The day the walk's integration starts from.
 *
 * The draws are keyed by the day's distance from here, and the integration runs from
 * here too, so a history is one slice of one series whatever window a run asks for: a
 * day's value moves only when the level does.
 */
constexpr std::chrono::year walk_origin_year{1970};

std::string upper(std::string text) {
    std::ranges::transform(
        text, text.begin(), [](unsigned char c) { return static_cast<char>(std::toupper(c)); });
    return text;
}

bool is_business_day(std::chrono::weekday day) {
    return day != std::chrono::Saturday && day != std::chrono::Sunday;
}

/// The distance of @p day from the walk's origin, in days.
std::uint64_t ordinal_of(std::chrono::year_month_day day) {
    const auto origin = std::chrono::sys_days{
        std::chrono::year_month_day{walk_origin_year, std::chrono::January, std::chrono::day{1}}};
    return static_cast<std::uint64_t>((std::chrono::sys_days{day} - origin).count());
}

}

std::expected<std::string, std::string> index_fixing_uri(const std::string& currency,
                                                         const std::string& index_family,
                                                         const std::string& tenor) {
    namespace datum = ores::marketdata::datum;

    if (currency.empty())
        return std::unexpected("The index has no currency, so its fixings have no address.");
    if (index_family.empty())
        return std::unexpected("The index has no family, so its fixings have no address.");

    std::vector<datum::market_index::field_text> fields;
    fields.push_back({.name = "name", .text = upper(index_family)});
    if (!tenor.empty())
        fields.push_back({.name = "tenor", .text = tenor});

    auto index = datum::market_index::make(datum::index_family::ibor, currency, std::move(fields));
    if (!index)
        return std::unexpected("The index '" + currency + "-" + upper(index_family) +
                               (tenor.empty() ? "" : "-" + tenor) +
                               "' has no address: " + index.error());
    return datum::oresmd_uri_codec::write_index(*index);
}

std::expected<std::string, std::string>
curve_fixing_uri(const domain::ir_curve_generation_config& curve) {
    if (curve.tenor == "FOMC")
        return std::unexpected("The meeting-dated curve states no fixings; the standard "
                               "curve of its family does.");
    return index_fixing_uri(curve.currency_code, curve.index_family, curve.tenor);
}

std::expected<std::vector<index_fixing>, std::string>
derive_fixing_history(double level,
                      std::chrono::year_month_day as_of,
                      int days,
                      std::uint64_t run_seed,
                      const std::string& index_uri,
                      const std::set<std::chrono::year_month_day>& held,
                      fixing_walk walk) {
    using namespace ores::analytics::quant::math;

    if (!std::isfinite(level))
        return std::unexpected(
            std::format("The level '{}' of '{}' is not a number, so no fixing can be stated.",
                        level,
                        index_uri));
    if (walk.kind == fixing_walk_kind::by_proportion && !(level > 0.0))
        return std::unexpected(std::format(
            "The level '{}' of '{}' is not a positive price, so no fixing can be stated.",
            level,
            index_uri));
    if (!as_of.ok())
        return std::unexpected(
            std::format("The day '{}' is no day of a month, so no fixing can be dated.", as_of));
    if (walk.daily_spread < 0.0 || walk.reversion < 0.0)
        return std::unexpected(
            std::format("The walk of '{}' has a negative spread '{}' or reversion '{}'.",
                        index_uri,
                        walk.daily_spread,
                        walk.reversion));

    if (days <= 0)
        return std::vector<index_fixing>{};

    const auto key = stream_key{
        .run_seed = run_seed, .series = series_key(index_uri), .purpose = draw_purpose::market};

    // The walk is integrated from the origin over the business days up to the as-of, so a
    // day's deviation depends on its place in the series and not on the window this call
    // asks for. Only the last `days` deviations are kept.
    const auto origin = std::chrono::sys_days{
        std::chrono::year_month_day{walk_origin_year, std::chrono::January, std::chrono::day{1}}};
    std::deque<std::pair<std::chrono::year_month_day, double>> window;
    double deviation = 0.0;
    for (auto day = origin; day <= std::chrono::sys_days{as_of}; day += std::chrono::days{1}) {
        const std::chrono::year_month_day date{day};
        if (!is_business_day(std::chrono::weekday{day}))
            continue;
        const auto z = standard_normal_at(key, ordinal_of(date));
        deviation = deviation * (1.0 - walk.reversion) + walk.daily_spread * z;
        window.emplace_back(date, deviation);
        if (window.size() > static_cast<std::size_t>(days))
            window.pop_front();
    }

    if (window.empty())
        return std::vector<index_fixing>{};

    // The last day, the as-of's own business day, is the level the curve states, so the
    // history and the curve cannot disagree on the day the run starts.
    const auto shift = window.back().second;
    std::vector<index_fixing> out;
    out.reserve(window.size());
    for (const auto& [date, e] : window) {
        if (held.contains(date))
            continue;
        const auto value = walk.kind == fixing_walk_kind::by_amount ? level + (e - shift) :
                                                                      level * std::exp(e - shift);
        out.push_back({.date = date, .value = std::format("{:.6f}", value)});
    }
    return out;
}

std::optional<double>
process_swap_rate(const ores::analytics::quant::domain::i_yield_curve_process& process,
                  int term_years,
                  double steps_per_year) {
    if (term_years <= 0 || !(steps_per_year > 0.0))
        return std::nullopt;
    double annuity = 0.0;
    double last = 1.0;
    for (int year = 1; year <= term_years; ++year) {
        last =
            process.discount_factor(static_cast<std::size_t>(std::llround(year * steps_per_year)));
        if (!(last > 0.0) || !std::isfinite(last))
            return std::nullopt;
        annuity += last;
    }
    return (1.0 - last) / annuity;
}

std::expected<std::vector<index_fixing>, std::string>
derive_swap_rate_history(double level,
                         std::chrono::year_month_day as_of,
                         int days,
                         int term_years,
                         ores::analytics::quant::domain::i_yield_curve_process& process,
                         const std::set<std::chrono::year_month_day>& held) {
    if (!std::isfinite(level))
        return std::unexpected(
            std::format("The level '{}' is not a number, so no swap rate can be stated.", level));
    if (!as_of.ok())
        return std::unexpected(
            std::format("The day '{}' is no day of a month, so no fixing can be dated.", as_of));
    if (days <= 0)
        return std::vector<index_fixing>{};

    // The business days, newest first, then turned so the path runs forward in time.
    std::vector<std::chrono::year_month_day> dates;
    dates.reserve(static_cast<std::size_t>(days));
    for (auto day = std::chrono::sys_days{as_of}; dates.size() < static_cast<std::size_t>(days);
         day -= std::chrono::days{1})
        if (is_business_day(std::chrono::weekday{day}))
            dates.emplace_back(day);
    std::ranges::reverse(dates);

    std::vector<double> rates;
    rates.reserve(dates.size());
    for (std::size_t i = 0; i < dates.size(); ++i) {
        process.next();
        const auto rate = process_swap_rate(process, term_years, business_days_a_year);
        if (!rate)
            return std::unexpected(
                std::format("The process prices no {}Y swap rate on {}.", term_years, dates[i]));
        rates.push_back(*rate);
    }

    // One amount moves the whole history, so a day's value may fall below zero where the path's
    // rate sat below today's by more than today's level, as EUR's rates did. Six decimals keep a
    // hundredth of a basis point, below any move a day states.
    const double offset = level - rates.back();
    std::vector<index_fixing> out;
    out.reserve(dates.size());
    for (std::size_t i = 0; i < dates.size(); ++i) {
        if (held.contains(dates[i]))
            continue;
        out.push_back({.date = dates[i], .value = std::format("{:.6f}", rates[i] + offset)});
    }
    return out;
}

}
