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

#include "ores.marketdata.api/messaging/adapter_operation_protocol.hpp"
#include "ores.synthetic.api/export.hpp"
#include "ores.synthetic.api/feeds/derived_ir_vol.hpp"
#include <chrono>
#include <cstddef>
#include <cstdint>
#include <expected>
#include <functional>
#include <map>
#include <optional>
#include <set>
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

/// One currency's derivation run again for a person to read: the run, and the model that carried
/// each term's level to its swaptions.
struct derived_ir_explanation final {
    derived_ir_derivation run;
    ores::analytics::quant::math::short_rate_projection model;
    /// The expiry ladder the run was asked for, shortest first.
    std::vector<std::string> expiries;
    /// The terms the history held, shortest first.
    std::vector<std::string> terms;
};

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
 * Its universe is the vendor ids the catalogue holds for it, each naming a currency, an expiry, a
 * term and a strike level; the expiries a currency's ids name are the ladder it is quoted on. It
 * answers demand for those ids, and on a refresh publishes each demanded cell not yet sent for the
 * latest day its histories reach.
 *
 * A refresh derives each demanded currency's surface once, over every term the store holds a
 * history for and the expiries its cells name. Keeping the day is the other half of the source: it
 * writes the day's quotes to the currency's series unless the series already holds it in full, so a
 * second run writes nothing, which is what makes the run idempotent.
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
    using publish_fn = std::function<void(const marketdata::messaging::adapter_tick&)>;

    derived_ir_vol_feed(std::string source_name,
                        std::string provider_code,
                        derived_ir_readers readers,
                        ores::analytics::quant::math::measurement_settings settings = {},
                        std::optional<derived_ir_store> store = {});

    /// Takes the catalogue's vendor ids; an id outside the derived notation is left out.
    void set_universe(const std::vector<std::string>& external_ids);

    /// Whether the universe names a quote in @p ccy.
    [[nodiscard]] bool quotes(const std::string& ccy) const {
        return ladders_.contains(ccy);
    }

    [[nodiscard]] bool has_universe() const {
        return !universe_.empty();
    }

    [[nodiscard]] const std::string& source_name() const {
        return source_name_;
    }

    [[nodiscard]] const std::string& provider_code() const {
        return provider_code_;
    }

    /// The universe as the service checks it: one id of the source's notation per cell.
    [[nodiscard]] marketdata::messaging::adapter_announce_request announcement() const;

    /// The demand's ids the source serves, and the rest with the reason it does not.
    [[nodiscard]] marketdata::messaging::adapter_demand_response
    answer(const marketdata::messaging::adapter_demand_request& request) const;

    /**
     * @brief Takes the demand, which replaces the last one, and answers it.
     *
     * A cell a party needs for the first time is named in the demand's image, and is sent again
     * with the day it already went out, as a vendor sends a new subscriber its last value.
     */
    marketdata::messaging::adapter_demand_response
    demand(const marketdata::messaging::adapter_demand_request& request);

    /**
     * @brief Publishes the quotes of each demanded currency's latest day not yet sent.
     *
     * A currency's surface is derived once, over the expiries its demanded cells name, and only
     * the cells the day makes owed go out: a cell whose day has already gone out is not sent
     * again, and a cell whose histories reach a newer day is. A currency the store holds no history
     * for is left out and named in failures(); the others are still sent. Returns how many ticks
     * went out.
     */
    std::size_t refresh(std::chrono::year_month_day today, const publish_fn& publish);

    /**
     * @brief Derives every currency's surface and keeps the day it states, once.
     *
     * Returns how many observations were written. A day a series already holds in full is not
     * written again, so a second call over the same histories returns zero. Without a store the
     * run derives and keeps nothing, and says so in failures().
     */
    std::size_t persist();

    /**
     * @brief Runs a currency's derivation again on the history up to @p as_of, for a person.
     *
     * The run is the one the source publishes from, on the currency's own ladder, so every step a
     * quote was made by can be read beside it. A day before the newest the history reaches
     * replays the surface as it stood then. Nothing is kept and nothing is counted as a failure of
     * the source. A caller that serves the read beside the source's own loop passes readers of
     * its own, so the read shares no state with a refresh; without them the source's are used.
     */
    [[nodiscard]] std::expected<derived_ir_explanation, std::string>
    explain(const std::string& ccy,
            std::optional<std::chrono::year_month_day> as_of,
            const derived_ir_readers* readers = nullptr) const;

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
    /**
     * @brief One currency's quotes, over the expiries @p ladder states.
     *
     * The refusals are appended to failures() and the caller keeps what the run states. A
     * currency the store holds no history or no model for is refused as a whole.
     */
    std::expected<derived_ir_derivation, std::string>
    derive(const std::string& ccy, const std::vector<std::string>& ladder);

    /// The quotes of one currency's run that the day makes owed, as the ticks a party receives.
    std::vector<marketdata::messaging::adapter_tick>
    owed_ticks(const derived_ir_derivation& run, const std::vector<std::string>& owed) const;

    std::string source_name_;
    std::string provider_code_;
    derived_ir_readers readers_;
    ores::analytics::quant::math::measurement_settings settings_;
    std::optional<derived_ir_store> store_;
    /// The catalogue's vendor ids, each with the quote it names.
    std::map<std::string, derived_ir_quote_id> universe_;
    /// The expiries each currency is quoted on, as the catalogue's ids state them.
    std::map<std::string, std::vector<std::string>> ladders_;
    std::set<std::string> demanded_;
    /// The day each cell last went out, so a cell is sent once a day and an id that a party needs
    /// for the first time is sent the day it already has.
    std::map<std::string, std::chrono::year_month_day> last_sent_;
    std::uint64_t sequence_ = 0;
    std::vector<std::string> failures_;
    std::size_t days_held_ = 0;
};

}

#endif
