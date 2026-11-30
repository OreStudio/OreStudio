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
 * FOR A PARTICULAR PURPOSE. See the GNU General Public License for more details.
 *
 * You should have received a copy of the GNU General Public License along with
 * this program; if not, write to the Free Software Foundation, Inc., 51
 * Franklin Street, Fifth Floor, Boston, MA 02110-1301, USA.
 *
 */
#ifndef ORES_SYNTHETIC_API_FEEDS_DERIVED_IR_VOL_FEED_HPP
#define ORES_SYNTHETIC_API_FEEDS_DERIVED_IR_VOL_FEED_HPP

#include "ores.synthetic.api/export.hpp"
#include "ores.synthetic.api/feeds/derived_ir_vol.hpp"
#include <chrono>
#include <cstddef>
#include <expected>
#include <functional>
#include <optional>
#include <span>
#include <string>
#include <vector>

namespace ores::synthetic::feed {

/**
 * @file derived_ir_vol_feed.hpp
 * @brief The derived source of interest rate quotes, as the service serves it.
 *
 * The feed holds no connection: it reads a currency's term histories and keeps its quotes
 * through callbacks the service injects, so a test drives the whole run with fakes and the
 * adapter is wiring alone. That is the seam the FX source already uses.
 */

/// What the derived source reads, injected so the feed holds no connection.
struct derived_ir_readers final {
    /// Every term history of a currency, as the store holds them. Only the terms the store holds
    /// a series for are read, so a term with no series is absent from the surface rather than
    /// refused: nothing states which terms a currency ought to quote, and the refusal names what
    /// the caller asked for and the store did not have.
    std::function<std::expected<std::vector<derived_ir_history>, std::string>(
        const std::string& ccy)>
        terms;
    /// The short-rate model a currency's levels are carried through: the process of the curve
    /// that discounts the currency, as its config states it. A currency whose curve states no
    /// model the projection can carry is refused by name.
    std::function<std::expected<ores::analytics::quant::math::short_rate_projection, std::string>(
        const std::string& ccy)>
        model;
};

/// One quote of one day, as the store keeps it.
struct derived_ir_observation final {
    derived_ir_quote_id id;
    std::chrono::year_month_day day;
    double volatility;
};

/// Where the derived source keeps its quotes for good, injected as its readers are.
struct derived_ir_store final {
    /// The id of a currency's series, creating it the first time. A currency's surface is one
    /// series, because a term is a coordinate of a quote and not part of a series' identity.
    std::function<std::expected<std::string, std::string>(const std::string& ccy)> ensure_series;
    /**
     * @brief How many points the series holds for one day.
     *
     * The run states one day and knows how many points it has for it, so the count is what says
     * whether the day is already kept in full. A day a failed write left part done holds fewer
     * points than the run has to write, and the next run completes it rather than reading it as
     * whole.
     */
    std::function<std::expected<std::size_t, std::string>(const std::string& ccy,
                                                          std::chrono::year_month_day day)>
        points_held;
    /// Keeps the observations of one series, which are all of one day.
    std::function<std::expected<void, std::string>(
        const std::string& series_id, const std::vector<derived_ir_observation>& observations)>
        write;
};

/**
 * @brief The derived source of interest rate quotes, as an adapter serves it.
 *
 * Its universe is the currencies the catalogue holds for it and the expiry ladder they are
 * quoted on. A refresh derives each currency's surface once, over every term the store holds a
 * history for, and keeps the day the histories reach unless the series already holds it in full:
 * a second run writes nothing, which is what makes the run idempotent.
 *
 * All the quotes of one currency's surface are the points of one series, so a currency is asked
 * for its series once and its day is written once, however many terms and strikes it states.
 *
 * A currency the store holds no history for, and a term or pillar the derivation refuses, are
 * named in failures() and cost only themselves. A term the store holds no series for is not part
 * of the surface at all: nothing states which terms a currency ought to quote, so the source reads
 * the terms the store has and refuses only the cells it cannot measure.
 */
class ORES_SYNTHETIC_API_EXPORT derived_ir_vol_feed final {
public:
    derived_ir_vol_feed(std::string source_name,
                        std::string provider_code,
                        derived_ir_readers readers,
                        ores::analytics::quant::math::measurement_settings settings = {},
                        std::optional<derived_ir_store> store = {});

    /// Takes the currencies the catalogue holds and the ladder they are quoted on.
    void set_universe(std::vector<std::string> currencies, std::vector<std::string> expiries);

    [[nodiscard]] bool has_universe() const {
        return !currencies_.empty();
    }

    [[nodiscard]] const std::string& source_name() const {
        return source_name_;
    }

    [[nodiscard]] const std::string& provider_code() const {
        return provider_code_;
    }

    /**
     * @brief Derives every currency's surface and keeps the day it states, once.
     *
     * Returns how many observations were written. A day a series already holds in full is not
     * written again, so a second call over the same histories returns zero. Without a store the
     * run derives and keeps nothing, and says so in failures().
     */
    std::size_t persist();

    /**
     * @brief How many currencies the last run found the day already stated for.
     *
     * A run that writes nothing has two ordinary readings, and they are not the same: the day was
     * already kept, which is the idempotency the source is built for, or the histories stated no
     * cell, which failures() explains. Counting the first is what tells them apart.
     */
    [[nodiscard]] std::size_t days_already_held() const {
        return days_held_;
    }

    /// Why each currency or term left out of the last run was left out.
    [[nodiscard]] const std::vector<std::string>& failures() const {
        return failures_;
    }

private:
    std::string source_name_;
    std::string provider_code_;
    derived_ir_readers readers_;
    ores::analytics::quant::math::measurement_settings settings_;
    std::optional<derived_ir_store> store_;
    std::vector<std::string> currencies_;
    std::vector<std::string> expiries_;
    std::vector<std::string> failures_;
    std::size_t days_held_ = 0;
};

}

#endif
