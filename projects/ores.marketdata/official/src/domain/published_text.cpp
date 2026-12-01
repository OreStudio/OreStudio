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
#include "ores.marketdata.official/domain/published_text.hpp"
#include "ores.logging/logger.hpp"
#include <algorithm>
#include <array>
#include <charconv>
#include <chrono>
#include <format>
#include <iterator>
#include <utility>

namespace ores::marketdata::official::domain {

namespace {

auto& published_text_lg() {
    static auto instance =
        ores::logging::make_logger("ores.marketdata.official.domain.published_text");
    return instance;
}

// Publishers write their months in English whatever the locale, so the table is fixed.
constexpr std::array<std::string_view, 12> month_names{
    "Jan", "Feb", "Mar", "Apr", "May", "Jun", "Jul", "Aug", "Sep", "Oct", "Nov", "Dec"};

/// A read that took long enough to state at info whatever the log's level: a publisher that
/// answers in whole seconds is the first sign of the fault this log is for.
constexpr auto slow_read = std::chrono::seconds{5};

std::string_view name_of(http::client::net::failure_kind kind) {
    switch (kind) {
    case http::client::net::failure_kind::bad_url:
        return "bad_url";
    case http::client::net::failure_kind::network:
        return "network";
    case http::client::net::failure_kind::tls:
        return "tls";
    case http::client::net::failure_kind::timeout:
        return "timeout";
    case http::client::net::failure_kind::too_large:
        return "too_large";
    }
    return "unknown";
}

/**
 * @brief Reads one publisher, and states the read whether it worked or not.
 *
 * A publisher's API that hangs, times out, refuses a certificate or answers an error is the
 * thing this log exists to explain. The address, the status, the size of the answer and the
 * time it took are what say which of those happened, so they are written for every read, and
 * a read that took seconds is written at info rather than at debug.
 */
std::expected<http::client::net::response, http::client::net::failure>
read_once(http::client::net::transport& transport, const std::string& url) {
    const auto started = std::chrono::steady_clock::now();
    const auto seconds = [&started] {
        return std::chrono::duration<double>(std::chrono::steady_clock::now() - started).count();
    };
    ORES_LOG_SEV(published_text_lg(), ores::logging::debug) << "Reading " << http::client::net::redacted(url);
    auto answer = transport.get(url);
    if (!answer) {
        ORES_LOG_SEV(published_text_lg(), ores::logging::warn)
            << "The read of " << http::client::net::redacted(url) << " failed in " << seconds()
            << "s (" << name_of(answer.error().kind) << "): " << answer.error().message;
        return answer;
    }
    const auto took = seconds();
    if (took >= std::chrono::duration<double>(slow_read).count())
        ORES_LOG_SEV(published_text_lg(), ores::logging::info)
            << "The read of " << http::client::net::redacted(url) << " answered "
            << answer->status << " with " << answer->body.size() << " byte(s) in " << took
            << "s, which is slow";
    else
        ORES_LOG_SEV(published_text_lg(), ores::logging::debug) << "The read of " << http::client::net::redacted(url)
                                  << " answered " << answer->status << " with "
                                  << answer->body.size() << " byte(s) in " << took << "s";
    return answer;
}

}

std::string text_of(double value) {
    char buffer[32];
    const auto [end, ec] = std::to_chars(std::begin(buffer), std::end(buffer), value);
    return ec == std::errc{} ? std::string(buffer, end) : std::format("{}", value);
}

std::expected<std::chrono::year_month_day, std::string> date_of(std::string_view text) {
    int y = 0;
    unsigned m = 0;
    unsigned d = 0;
    if (text.size() != 10 || text[4] != '-' || text[7] != '-' ||
        std::from_chars(text.data(), text.data() + 4, y).ec != std::errc{} ||
        std::from_chars(text.data() + 5, text.data() + 7, m).ec != std::errc{} ||
        std::from_chars(text.data() + 8, text.data() + 10, d).ec != std::errc{})
        return std::unexpected("'" + std::string(text) + "' is not a date");
    const std::chrono::year_month_day date{
        std::chrono::year{y}, std::chrono::month{m}, std::chrono::day{d}};
    if (!date.ok())
        return std::unexpected("'" + std::string(text) + "' is not a date");
    return date;
}

std::expected<std::chrono::year_month_day, std::string> date_of_day_first(std::string_view text,
                                                                          char separator) {
    const auto refused = std::unexpected(
        std::format("'{}' is not a date of the form 06{}11{}2026", text, separator, separator));
    const auto digits_only = [&] {
        for (std::size_t i = 0; i < text.size(); ++i)
            if (i != 2 && i != 5 && (text[i] < '0' || text[i] > '9'))
                return false;
        return true;
    };
    unsigned d = 0;
    unsigned m = 0;
    int y = 0;
    if (text.size() != 10 || text[2] != separator || text[5] != separator || !digits_only() ||
        std::from_chars(text.data(), text.data() + 2, d).ec != std::errc{} ||
        std::from_chars(text.data() + 3, text.data() + 5, m).ec != std::errc{} ||
        std::from_chars(text.data() + 6, text.data() + 10, y).ec != std::errc{})
        return refused;
    const std::chrono::year_month_day date{
        std::chrono::year{y}, std::chrono::month{m}, std::chrono::day{d}};
    if (!date.ok())
        return refused;
    return date;
}

std::expected<std::chrono::year_month_day, std::string> date_of_month_name(std::string_view text,
                                                                           char separator) {
    const auto refused = [&] {
        return std::unexpected(std::format(
            "'{}' is not a date of the form 29{}Oct{}2026", text, separator, separator));
    };
    unsigned d = 0;
    int y = 0;
    if (text.size() != 11 || text[2] != separator || text[6] != separator ||
        std::from_chars(text.data(), text.data() + 2, d).ec != std::errc{} ||
        std::from_chars(text.data() + 7, text.data() + 11, y).ec != std::errc{})
        return refused();
    const auto m = std::ranges::find(month_names, text.substr(3, 3));
    if (m == month_names.end())
        return refused();
    const std::chrono::year_month_day date{
        std::chrono::year{y},
        std::chrono::month{static_cast<unsigned>(m - month_names.begin()) + 1},
        std::chrono::day{d}};
    if (!date.ok())
        return refused();
    return date;
}

std::string_view month_name(std::chrono::month month) {
    return month_names[static_cast<unsigned>(month) - 1];
}

std::expected<std::string, std::string> decimal_of_percent(std::string_view text) {
    const auto refused = [&] {
        return std::unexpected("'" + std::string(text) + "' is not a number");
    };
    std::string_view rest = text;
    std::string sign;
    if (!rest.empty() && (rest.front() == '-' || rest.front() == '+')) {
        if (rest.front() == '-')
            sign = "-";
        rest.remove_prefix(1);
    }
    int exponent = 0;
    if (const auto e = rest.find_first_of("eE"); e != std::string_view::npos) {
        auto power = rest.substr(e + 1);
        if (!power.empty() && power.front() == '+')
            power.remove_prefix(1);
        if (power.empty() ||
            std::from_chars(power.data(), power.data() + power.size(), exponent).ptr !=
                power.data() + power.size())
            return refused();
        rest = rest.substr(0, e);
    }
    const auto point = rest.find('.');
    const auto whole = rest.substr(0, point);
    const auto fraction =
        point == std::string_view::npos ? std::string_view{} : rest.substr(point + 1);
    std::string digits = std::string(whole) + std::string(fraction);
    if (digits.empty() || !std::ranges::all_of(digits, [](char c) { return c >= '0' && c <= '9'; }))
        return refused();

    // The position of the point within the digits, after a division by a hundred.
    const auto at = static_cast<long>(whole.size()) + exponent - 2;
    std::string integral;
    std::string decimals;
    if (at <= 0) {
        integral = "0";
        decimals = std::string(static_cast<std::size_t>(-at), '0') + digits;
    } else if (at >= static_cast<long>(digits.size())) {
        integral = digits + std::string(static_cast<std::size_t>(at) - digits.size(), '0');
    } else {
        integral = digits.substr(0, static_cast<std::size_t>(at));
        decimals = digits.substr(static_cast<std::size_t>(at));
    }
    while (integral.size() > 1 && integral.front() == '0')
        integral.erase(0, 1);
    while (!decimals.empty() && decimals.back() == '0')
        decimals.pop_back();
    if (integral == "0" && decimals.empty())
        sign.clear();
    return sign + integral + (decimals.empty() ? "" : "." + decimals);
}

std::string iso(std::chrono::year_month_day date) {
    return std::format("{:%F}", std::chrono::sys_days{date});
}

std::expected<std::string, std::string> read_body(http::client::net::transport& transport,
                                                  const std::string& url) {
    auto answer = read_once(transport, url);
    if (!answer)
        return std::unexpected(answer.error().message);
    if (answer->status != 200)
        return std::unexpected(
            std::format("{} answered {}", http::client::net::redacted(url), answer->status));
    return std::move(answer->body);
}

std::expected<std::optional<std::string>, std::string>
read_body_or_absent(http::client::net::transport& transport, const std::string& url) {
    auto answer = read_once(transport, url);
    if (!answer)
        return std::unexpected(answer.error().message);
    if (answer->status == 200)
        return std::optional<std::string>(std::move(answer->body));
    if (answer->status == 404) {
        ORES_LOG_SEV(published_text_lg(), ores::logging::info)
            << "The publisher holds no file at " << http::client::net::redacted(url);
        return std::optional<std::string>{};
    }
    return std::unexpected(
        std::format("{} answered {}", http::client::net::redacted(url), answer->status));
}

std::expected<std::optional<std::string>, std::string>
read_window(http::client::net::transport& transport,
            const std::string& window_url,
            const std::string& latest_url) {
    auto answer = read_once(transport, window_url);
    if (!answer)
        return std::unexpected(answer.error().message);
    if (answer->status == 200)
        return std::optional<std::string>(std::move(answer->body));
    if (answer->status != 404)
        return std::unexpected(
            std::format("{} answered {}", http::client::net::redacted(window_url), answer->status));
    auto latest = read_once(transport, latest_url);
    if (!latest)
        return std::unexpected(latest.error().message);
    if (latest->status != 200)
        return std::unexpected(
            std::format("{} answered 404 and {} answered {}: the series is unknown",
                        http::client::net::redacted(window_url),
                        http::client::net::redacted(latest_url),
                        latest->status));
    return std::optional<std::string>{};
}

std::vector<std::string_view> cells_of(std::string_view line, char separator) {
    std::vector<std::string_view> out;
    std::size_t start = 0;
    for (auto end = line.find(separator); end != std::string_view::npos;
         end = line.find(separator, start)) {
        out.push_back(line.substr(start, end - start));
        start = end + 1;
    }
    out.push_back(line.substr(start));
    return out;
}

std::vector<std::string_view> lines_of(std::string_view text) {
    if (text.starts_with("\xEF\xBB\xBF"))
        text.remove_prefix(3);
    std::vector<std::string_view> out;
    for (auto line : cells_of(text, '\n')) {
        if (!line.empty() && line.back() == '\r')
            line.remove_suffix(1);
        if (!line.empty())
            out.push_back(line);
    }
    return out;
}

std::optional<std::size_t> column_of(const std::vector<std::string_view>& header,
                                     std::string_view name) {
    const auto found = std::ranges::find(header, name);
    if (found == header.end())
        return std::nullopt;
    return static_cast<std::size_t>(found - header.begin());
}

}
