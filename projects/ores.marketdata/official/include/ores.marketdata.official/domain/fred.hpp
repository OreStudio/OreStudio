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
#ifndef ORES_MARKETDATA_OFFICIAL_DOMAIN_FRED_HPP
#define ORES_MARKETDATA_OFFICIAL_DOMAIN_FRED_HPP

#include "ores.http.client/net/transport.hpp"
#include "ores.marketdata.official/domain/fetcher.hpp"
#include "ores.marketdata.official/export.hpp"
#include <chrono>
#include <expected>
#include <span>
#include <string>
#include <string_view>
#include <vector>

namespace ores::marketdata::official::domain {

/**
 * @brief The Fed's series ids of the daily Treasury constant maturity rates, in tenor order.
 *
 * Each is the Fed's own id of a series: =DGS10= is the ten year rate. The Fed states eleven
 * of them, from one month to thirty years. It states no two month and no four month rate, so
 * a window of this source holds no fixing for those terms.
 */
[[nodiscard]] ORES_MARKETDATA_OFFICIAL_EXPORT std::span<const std::string_view> fred_cmt_series();

/**
 * @brief The observations in one series of the Fed's daily Treasury constant maturity rates.
 *
 * The answer is CSV: a header =observation_date,DGS10= and one line a business day, such as
 * =2026-12-01,5.06=, with the date ISO and each rate in percent. A day the series does not
 * state, such as a market holiday, is an empty cell or a dot, and holds no fixing. Each fixing
 * is named by the series id it was read from, such as =DGS10=.
 */
[[nodiscard]] ORES_MARKETDATA_OFFICIAL_EXPORT
    std::expected<std::vector<published_fixing>, std::string>
    parse_fred_cmt(std::string_view text, std::string_view series);

/**
 * @brief Reads the Fed's daily Treasury constant maturity rates, one series a request.
 *
 * The only key is =CMT=, whose universe is every series of fred_cmt_series. The series need
 * no key, and the service states the window itself, so a window is one request a series
 * rather than one a year: the Fed answers =?id=<series>&cosd=<from>&coed=<to>=.
 *
 * The Fed is a supplier of the US Treasury's curve, not a second publisher of it: the values
 * are the Treasury's constant maturity par yields, and the items they fill are the Treasury's.
 */
class ORES_MARKETDATA_OFFICIAL_EXPORT fred_cmt_fetcher final : public fetcher {
public:
    fred_cmt_fetcher(http::client::net::transport& transport, std::string base_url);

    [[nodiscard]] std::string_view adapter_code() const override {
        return "fred_cmt";
    }

    [[nodiscard]] std::string_view id_scheme() const override {
        return "fred_cmt";
    }

    [[nodiscard]] std::string_view field() const override {
        return "par_yield";
    }

    /// The series ids of the curve, when @p key is =CMT=.
    [[nodiscard]] std::expected<std::vector<std::string>, std::string>
    universe(std::string_view key) override;

    /// The rates of every series from @p from to @p to, both included.
    [[nodiscard]] std::expected<std::vector<published_fixing>, std::string>
    fixings(std::string_view key,
            std::chrono::year_month_day from,
            std::chrono::year_month_day to) override;

private:
    http::client::net::transport& transport_;
    std::string base_url_;
};

}

#endif
