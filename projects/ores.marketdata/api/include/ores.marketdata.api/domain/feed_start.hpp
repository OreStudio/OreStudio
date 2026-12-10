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
#ifndef ORES_MARKETDATA_API_DOMAIN_FEED_START_HPP
#define ORES_MARKETDATA_API_DOMAIN_FEED_START_HPP

#include "ores.utility/decimal/decimal.hpp"
#include <chrono>
#include <optional>
#include <string>
#include <vector>

namespace ores::marketdata::domain {

/**
 * @brief How far another provider's fixing of the pair stands from the one a feed took.
 */
struct provider_dispersion final {
    std::string provider_code;
    /// The other provider's item, as the oresmd URI that names it.
    std::string item;
    /// The distance from the level the feed took, in basis points of that level.
    double basis_points = 0.0;
};

/**
 * @brief How a feed's daily variance started.
 *
 * A feed whose variance follows a GJR-GARCH records its shape, whether the shape was
 * fitted from the item's fixings or is the authored one, and the first day's variance
 * against the long-run level, so a person can see why a feed opened calm or turbulent.
 */
struct variance_start final {
    /// "constant" or "gjr_garch".
    std::string model;
    /// The approved variance calibration the run took its shape from, and the version read.
    std::string calibration_id;
    int calibration_version = 0;
    bool fitted = false;
    double alpha = 0.0;
    double gamma = 0.0;
    double beta = 0.0;
    /// alpha + beta + gamma times the mixture's p_minus, below one.
    double persistence = 0.0;
    /// The first day's variance over the long-run level.
    double initial_ratio = 1.0;
    /// The persistence of the long-run level, when the variance has two components.
    std::optional<double> long_run_persistence;
    /// The long-run level's reaction to a day's surprise, when the variance has two components.
    std::optional<double> long_run_reaction;
    /// The first day's long-run level over the long-run variance, when it has two components.
    std::optional<double> initial_level_ratio;
    /// The daily returns the fit read; zero when nothing was fitted.
    int returns = 0;
    /// Why the authored shape was kept, when it was.
    std::string note;
};

/**
 * @brief Where a feed's starting value came from, or that it kept its fixed level.
 *
 * A feed that starts from a published value records the one it took: the item, the
 * provider, the provider's own id of the item, the value as published, the date of the
 * value and the time it was received. A feed with no published value to take keeps its
 * configured level, and says why in @c note. The record belongs to the run, not to the
 * config: a feed that stops and starts again records where the new run started.
 *
 * The value is kept as the publisher wrote it, in decimal text, and not as a binary
 * float: a rate is money, and the feed's process is the only thing that reads it as a
 * double.
 */
struct feed_start final {
    /// True when a fixing set the level; false when the feed kept its fixed level.
    bool from_fixing = false;
    /// The fixing's item, as the oresmd URI that names it.
    std::string item;
    /// The provider that published the fixing.
    std::string provider_code;
    /// The provider's own id of the item, or empty when no mapping names it.
    std::string vendor_id;
    /// The fixing's value as the publisher wrote it, or the level a run kept when no fixing set it.
    ores::utility::decimal::decimal value;
    /// True when the item quotes the feed's pair the other way round.
    bool inverted = false;
    /// The date of the fixing, which is the publisher's own time for a daily fixing.
    std::optional<std::chrono::year_month_day> fixing_date;
    /// When the service stored the fixing.
    std::optional<std::chrono::system_clock::time_point> received_at;
    /// How many calendar days of fixings the window covered.
    int window_days = 0;
    /// How many fixings of the window measured the spread.
    int used = 0;
    /// The measured hourly spread, when the window had one.
    std::optional<double> hourly_spread;
    /// How many days the fixing is older than the date the feed read on or before.
    std::optional<int> age_days;
    /// The spread of the window's business-day log returns, in the feed's orientation.
    std::optional<double> daily_spread;
    /// The mean business-day log return, times 252.
    std::optional<double> annual_drift;
    /// The smallest business-day log return in the window.
    std::optional<double> min_return;
    /// The largest business-day log return in the window.
    std::optional<double> max_return;
    /// How many returns lie more than three spreads from zero.
    std::optional<int> jumps;
    /// The other providers' fixings of the pair, and how far each stands from the level.
    std::vector<provider_dispersion> dispersion;
    /// Why the feed kept its fixed level, or why its spread was not measured.
    std::string note;
    /// How the daily variance started, for a feed whose variance is modelled.
    std::optional<variance_start> variance;
};

}

#endif
