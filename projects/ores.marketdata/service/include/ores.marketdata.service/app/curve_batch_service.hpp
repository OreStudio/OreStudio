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
#ifndef ORES_MARKETDATA_SERVICE_APP_CURVE_BATCH_SERVICE_HPP
#define ORES_MARKETDATA_SERVICE_APP_CURVE_BATCH_SERVICE_HPP

#include "ores.analytics.quant/service/curve_bootstrap_engine.hpp"
#include "ores.database/domain/context_fwd.hpp"
#include "ores.marketdata.core/service/curve_build_planner.hpp"
#include "ores.marketdata.service/app/build_health.hpp"
#include "ores.marketdata.service/export.hpp"
#include "ores.refdata.api/domain/ir_curve_bootstrap_config.hpp"
#include <boost/uuid/uuid.hpp>
#include <chrono>
#include <optional>
#include <string>
#include <vector>

namespace ores::marketdata::service::app {

/**
 * @brief What a batch did with one curve of its set.
 *
 * Solved means the curve was bootstrapped, so the outcome holds its discount
 * factors and the series they were read from. Deferred means one of the inputs
 * the curve declares is not there yet, so the next firing tries again. Failed
 * means the build broke, so the curve and the market it reads disagree and
 * repeating cannot mend it.
 */
enum class curve_batch_status { solved, deferred, failed };

/**
 * @brief One curve of a batch, and what became of it.
 */
struct ORES_MARKETDATA_SERVICE_EXPORT curve_batch_outcome final {
    /// The configuration the points are the output of.
    boost::uuids::uuid config_id{};
    /// The curve's name, so a log line or a report names it without a lookup.
    std::string name;
    /// What became of the curve, and so which of the fields below are set.
    curve_batch_status status{curve_batch_status::failed};
    /// The input that kept the curve out, or the fault that broke it, in words.
    std::string reason;
    /// The discount factors, when the curve solved.
    std::vector<ores::analytics::quant::service::bootstrapped_point> points;
    /// The market series the quotes were read from, each named once.
    std::vector<std::string> source_series_ids;
    /// The facts the health of the curve is graded from, when the curve solved.
    std::vector<curve_pillar> health_pillars;
};

/**
 * @brief What a batch came to: one outcome per curve it was given.
 *
 * The outcomes are in the order the plan allows, so a funding curve comes before
 * the projections that name it. A caller that publishes in that order never
 * publishes a projection before the curve it discounts off.
 *
 * @c refusal is set only when the set cannot be ordered at all, in which case
 * no curve was attempted and @c outcomes is empty: a cycle is a configuration
 * fault, and building part of a set that discounts off itself would publish
 * curves whose inputs are not what they declare.
 */
struct ORES_MARKETDATA_SERVICE_EXPORT curve_batch_result final {
    std::vector<curve_batch_outcome> outcomes;
    std::optional<ores::marketdata::service::curve_build_refusal> refusal;
};

/**
 * @brief Builds every curve of a set in one pass, reading its inputs once.
 */
class ORES_MARKETDATA_SERVICE_EXPORT curve_batch_service final {
public:
    /**
     * @brief Reads the set's inputs once and solves every curve of it.
     *
     * The batch reads the tenant's pillars, its reference data and one as-of
     * snapshot of its market, then solves the curves in the order their declared
     * inputs allow: a funding curve is solved before the projections that name
     * it, and a projection reads its funding curve out of memory rather than out
     * of the store, so a firing states one instant for every curve it builds and
     * none of them reads a set an earlier firing published.
     *
     * Reading once is the point. A curve read on its own asks the store for its
     * config, its pillars, its conventions, its tenors, its resolutions, its
     * schedule dates, its series and its observations; a batch of N curves asks
     * once for each of those, so the cost of a firing stops growing with the
     * number of curves the tenant holds.
     *
     * A curve is attempted whatever became of its neighbours, so one broken curve
     * does not cost the firing the curves that can build.
     *
     * @param ctx Database context, already tenant-scoped by the caller.
     * @param configs The catalogue of curves the caller knows about. Every one of
     * them is attempted. A projection names its funding curve as an input, so
     * that curve belongs in the catalogue, either because it is built here or
     * because its published set is what the projection discounts off.
     * @param as_of The instant every curve is read and solved at.
     * @return One outcome per config, in the plan's order, or the refusal that
     * says the set cannot be ordered.
     */
    [[nodiscard]] static curve_batch_result
    build(const ores::database::context& ctx,
          const std::vector<ores::refdata::domain::ir_curve_bootstrap_config>& configs,
          std::chrono::system_clock::time_point as_of);
};

}

#endif
