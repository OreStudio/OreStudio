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
 * @brief The observations one answer of the Fed's daily Treasury constant maturity rates holds,
 * for each of @p series.
 *
 * The answer is CSV: a header =observation_date,DGS1MO,...,DGS30= with one column a series, and
 * one line a business day, such as =2026-12-01,4.30,...,5.41=, with the date ISO and each rate
 * in percent. A day a series does not state is an empty cell or a dot, and holds no fixing.
 * Each fixing is named by the series id of its column, such as =DGS10=. An answer that leaves
 * out a series of @p series is an error, because a curve short of a term is not the curve.
 */
[[nodiscard]] ORES_MARKETDATA_OFFICIAL_EXPORT
    std::expected<std::vector<published_fixing>, std::string>
    parse_fred_cmt(std::string_view text, std::span<const std::string_view> series);

/**
 * @brief Reads the Fed's daily Treasury constant maturity rates, the whole curve a request.
 *
 * The only key is =CMT=, whose universe is every series of fred_cmt_series. The series need
 * no key, and the service states the window itself, so a window is one request:
 * =?id=<series>,...&cosd=<from>,...&coed=<to>,...=, with one first and one last day for each
 * series. One answer holds every series of a day, which is what the cache of the history
 * keeps and replays.
 *
 * The Fed answers a series that holds no day of the window with that series' whole history,
 * so an answer may hold days outside the window. A read keeps the days of its window only.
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

    /// The rates of every series one answer of the curve holds, when @p key is =CMT=.
    [[nodiscard]] std::expected<std::vector<published_fixing>, std::string>
    parse(std::string_view key, std::string_view body) override;

private:
    http::client::net::transport& transport_;
    std::string base_url_;
};

}

#endif
