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
#ifndef ORES_MARKETDATA_OFFICIAL_DOMAIN_BOC_HPP
#define ORES_MARKETDATA_OFFICIAL_DOMAIN_BOC_HPP

#include "ores.http.client/net/transport.hpp"
#include "ores.marketdata.official/domain/fetcher.hpp"
#include "ores.marketdata.official/export.hpp"
#include <chrono>
#include <expected>
#include <functional>
#include <map>
#include <optional>
#include <string>
#include <string_view>
#include <vector>

namespace ores::marketdata::official::domain {

/**
 * @brief The fixings of the series @p series in a JSON answer of the Bank of Canada's Valet
 * API.
 *
 * Each item of =observations= holds its date in =d= and the series' value as text in
 * =<series>.v=, which the Bank publishes in percent. An item without the series or with an
 * empty value is skipped, but observations of which none names the series are an error, so a
 * renamed series is not read as an empty one.
 */
[[nodiscard]] ORES_MARKETDATA_OFFICIAL_EXPORT
    std::expected<std::vector<published_fixing>, std::string>
    parse_valet_observations(std::string_view json, std::string_view series);

/**
 * @brief The values of the series @p series in a JSON answer of the Bank of Canada's Valet API,
 * as the publisher states them.
 *
 * The Bank states a rate series in its own unit, such as Canadian dollars per rupiah, and a
 * rate is not a percent, so its text is kept exactly as published. @c parse_valet_observations
 * is the percent series' reader and builds on this one.
 */
[[nodiscard]] ORES_MARKETDATA_OFFICIAL_EXPORT
    std::expected<std::vector<published_fixing>, std::string>
    parse_valet_text_observations(std::string_view json, std::string_view series);

/**
 * @brief The values of each of @p series in a JSON answer of the Bank of Canada's Valet API,
 * as the publisher states them, keyed by the series it holds them under.
 *
 * A series the answer does not list is an error, so a renamed series is not read as an empty
 * one. A listed series whose window holds no observation has none: the Bank drops a currency
 * from its daily rates and keeps the series, so an empty window is a fact and not a fault.
 */
[[nodiscard]] ORES_MARKETDATA_OFFICIAL_EXPORT
    std::expected<std::map<std::string, std::vector<published_fixing>, std::less<>>, std::string>
    parse_valet_series_text(std::string_view json, const std::vector<std::string>& series);

/**
 * @brief The pair a Valet exchange-rate series states, such as =IDR/CAD= for =FXIDRCAD=, or
 * nothing when @p series is not one.
 *
 * The Bank names an exchange rate series =FX= followed by the currency of its base and of its
 * quote, three letters each, in the order the Bank states them. That order is the publisher's
 * and not the market's: the caller normalises it to the pair's convention.
 */
[[nodiscard]] ORES_MARKETDATA_OFFICIAL_EXPORT std::optional<std::string>
pair_of_valet_series(std::string_view series);

/**
 * @brief Reads a series of the Bank of Canada's Valet API.
 *
 * A source's key is a series name, such as =AVG.INTWO= for CORRA. The API answers an unknown
 * series with a 404, which is an error.
 */
class ORES_MARKETDATA_OFFICIAL_EXPORT boc_fetcher final : public fetcher {
public:
    boc_fetcher(http::client::net::transport& transport, std::string base_url);

    [[nodiscard]] std::string_view adapter_code() const override {
        return "boc_valet";
    }

    [[nodiscard]] std::string_view id_scheme() const override {
        return "boc_valet";
    }

    [[nodiscard]] std::string_view field() const override {
        return "v";
    }

    /// The series name @p key, when it is capitals, digits, dots and underscores.
    [[nodiscard]] std::expected<std::vector<std::string>, std::string>
    universe(std::string_view key) override;

    /// The fixings of the series @p key from @p from to @p to, both included.
    [[nodiscard]] std::expected<std::vector<published_fixing>, std::string>
    fixings(std::string_view key,
            std::chrono::year_month_day from,
            std::chrono::year_month_day to) override;

private:
    http::client::net::transport& transport_;
    std::string base_url_;
};

/**
 * @brief Reads the Bank of Canada's exchange rate series, in the pair the publisher states.
 *
 * A source's key is an exchange rate series name, such as =FXIDRCAD= for the rupiah in
 * Canadian dollars. The Bank states the pair in the series' name, base first, so the id of the
 * value is the pair the Bank states, =IDR/CAD=, and the value is the rate the Bank publishes
 * for it: a rate and not a percent, kept exactly as published.
 *
 * The pair is the publisher's and not the market's. A caller that files the value under an item
 * normalises it to the pair's market convention; see the pair conventions in the reference
 * data.
 */
class ORES_MARKETDATA_OFFICIAL_EXPORT boc_fx_fetcher final : public fetcher {
public:
    boc_fx_fetcher(http::client::net::transport& transport, std::string base_url);

    [[nodiscard]] std::string_view adapter_code() const override {
        return "boc_valet_fx";
    }

    [[nodiscard]] std::string_view id_scheme() const override {
        return "pair";
    }

    [[nodiscard]] std::string_view field() const override {
        return "v";
    }

    /// The pair the exchange rate series @p key states, or why @p key is not one.
    [[nodiscard]] std::expected<std::vector<std::string>, std::string>
    universe(std::string_view key) override;

    /// The rates of the series @p key from @p from to @p to, both included.
    [[nodiscard]] std::expected<std::vector<published_fixing>, std::string>
    fixings(std::string_view key,
            std::chrono::year_month_day from,
            std::chrono::year_month_day to) override;

    /// The rates of the series @p key that one Valet answer holds, each under its pair.
    [[nodiscard]] std::expected<std::vector<published_fixing>, std::string>
    parse(std::string_view key, std::string_view body) override;

private:
    http::client::net::transport& transport_;
    std::string base_url_;
};

}

#endif
