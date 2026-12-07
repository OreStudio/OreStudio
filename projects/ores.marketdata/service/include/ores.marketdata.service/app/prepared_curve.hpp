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
#ifndef ORES_MARKETDATA_SERVICE_APP_PREPARED_CURVE_HPP
#define ORES_MARKETDATA_SERVICE_APP_PREPARED_CURVE_HPP

#include "ores.analytics.quant/service/curve_bootstrap_engine.hpp"
#include "ores.marketdata.service/app/build_health.hpp"
#include "ores.marketdata.service/export.hpp"
#include "ores.refdata.api/domain/ir_curve_bootstrap_config.hpp"
#include <boost/uuid/uuid.hpp>
#include <chrono>
#include <string>
#include <vector>

namespace ores::marketdata::service::app {

/**
 * @brief What became of a curve that was built before its apply.
 *
 * Solved means it built, so the payload's points are what the apply writes.
 * Deferred means an input it declares has not arrived, so the apply waits.
 * Failed means the build broke, so applying it would publish a curve the market
 * contradicts.
 */
enum class prepared_state { solved, deferred, failed };

/**
 * @brief A curve a caller already built, so the apply writes it rather than
 * building it again.
 *
 * A curve is built in the apply, which is the right place for a publish a person
 * asked for. A firing that builds a whole set is the other case: it reads the
 * market once and solves every curve in memory, so making the apply build each
 * one again would pay the reads the batch exists to avoid.
 *
 * The config and the instant travel with the result, so the apply writes the
 * curve the build was made from and cannot be handed one curve's points under
 * another's name. A payload that names another config or another instant is
 * refused rather than quietly replaced.
 */
struct ORES_MARKETDATA_SERVICE_EXPORT prepared_curve final {
    /// The configuration the points are the output of.
    ores::refdata::domain::ir_curve_bootstrap_config config;
    /// The instant the points were solved and are stamped at.
    std::chrono::system_clock::time_point as_of{};
    prepared_state state{prepared_state::deferred};
    /// Why the curve waits or broke, in the words a person reads. Empty when solved.
    std::string reason;
    /// The discount factors the build produced, when it solved.
    std::vector<ores::analytics::quant::service::bootstrapped_point> points;
    /// The market series the quotes were read from, each named once.
    std::vector<std::string> source_series_ids;
    /// The facts the health of the curve is graded from, when it solved.
    std::vector<curve_pillar> health_pillars;
};

}

#endif
