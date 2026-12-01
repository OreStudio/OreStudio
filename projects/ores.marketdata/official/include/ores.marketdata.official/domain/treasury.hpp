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
#ifndef ORES_MARKETDATA_OFFICIAL_DOMAIN_TREASURY_HPP
#define ORES_MARKETDATA_OFFICIAL_DOMAIN_TREASURY_HPP

#include "ores.http.client/net/transport.hpp"
#include "ores.marketdata.official/domain/fetcher.hpp"
#include "ores.marketdata.official/export.hpp"
#include <chrono>
#include <expected>
#include <string>
#include <string_view>
#include <vector>

namespace ores::marketdata::official::domain {

/**
 * @brief The terms of the US Treasury par yield curve this adapter reads, as tenor codes.
 *
 * Each is the publisher's own id of a term: 1M to 30Y. The curve has also quoted a 1.5 month
 * term since 2025, which no tenor code of the platform states, so it is not read.
 */
[[nodiscard]] ORES_MARKETDATA_OFFICIAL_EXPORT const std::vector<std::string>& treasury_terms();

/**
 * @brief The fixings in a yearly file of the US Treasury's daily par yield curve.
 *
 * The file is CSV: a header =Date,"1 Mo","2 Mo",...,"30 Yr"= and one line a business day,
 * such as =11/27/2026,4.27,...=, with the date month first and each yield in percent. The
 * columns a year holds vary, since terms were added over the years, so each is found by its
 * name, and an empty cell is a term the Treasury did not publish that day. Each fixing is
 * named by its tenor code, such as =10Y=.
 */
[[nodiscard]] ORES_MARKETDATA_OFFICIAL_EXPORT
    std::expected<std::vector<published_fixing>, std::string>
    parse_treasury_par_yields(std::string_view text);

/**
 * @brief Reads the US Treasury's daily par yield curve, in the format configuration names.
 *
 * The only key is =PAR_YIELD=, whose universe is every term of treasury_terms. The files need
 * no key, and a year is one request, so a window is read one year at a time.
 *
 * The publisher states the same curve in more than one shape, and it changes the shape without
 * asking its readers, so the shape is a setting rather than a compile-time choice: the format
 * @c csv reads the yearly export. A format this build has no reader for is stated once when the
 * fetcher is built and refused by name at every window, so a setting that names a shape we do not
 * read says so instead of reading nothing.
 */
class ORES_MARKETDATA_OFFICIAL_EXPORT treasury_fetcher final : public fetcher {
public:
    /// The formats this build reads. A format outside it is refused.
    [[nodiscard]] static const std::vector<std::string>& formats();

    treasury_fetcher(http::client::net::transport& transport,
                     std::string base_url,
                     std::string format = "csv");

    [[nodiscard]] std::string_view adapter_code() const override {
        return "treasury_par_yield";
    }

    [[nodiscard]] std::string_view id_scheme() const override {
        return "treasury_par_yield";
    }

    [[nodiscard]] std::string_view field() const override {
        return "par_yield";
    }

    /// The terms of the curve, when @p key is =PAR_YIELD=.
    [[nodiscard]] std::expected<std::vector<std::string>, std::string>
    universe(std::string_view key) override;

    /// The yields of every term from @p from to @p to, both included.
    [[nodiscard]] std::expected<std::vector<published_fixing>, std::string>
    fixings(std::string_view key,
            std::chrono::year_month_day from,
            std::chrono::year_month_day to) override;

private:
    /// Whether the format this fetcher was built with is one it reads.
    [[nodiscard]] bool reads_its_format() const;

    http::client::net::transport& transport_;
    std::string base_url_;
    std::string format_;
};

}

#endif
