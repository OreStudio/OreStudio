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
#ifndef ORES_MARKETDATA_SERVICE_CURVE_PILLAR_READER_HPP
#define ORES_MARKETDATA_SERVICE_CURVE_PILLAR_READER_HPP

#include "curve_republish_resolver.hpp"
#include "ores.database/domain/context_fwd.hpp"
#include "ores.marketdata.api/domain/market_observation.hpp"
#include "ores.marketdata.api/domain/market_series.hpp"
#include "ores.marketdata.service/export.hpp"
#include "ores.refdata.api/domain/ir_curve_bootstrap_pillar.hpp"
#include "ores.refdata.api/domain/tenor.hpp"
#include "ores.refdata.api/domain/tenor_convention.hpp"
#include "ores.refdata.api/domain/tenor_convention_resolution.hpp"
#include <boost/uuid/uuid.hpp>
#include <chrono>
#include <map>
#include <string>
#include <unordered_map>
#include <vector>

namespace ores::marketdata::service {

/**
 * @brief Each pillar's observed rate, keyed by the pillar's own end tenor code --
 * the same key resolve_bootstrap_pillars() matches on -- and the market series the
 * rates were read from, each named once, in the order the pillars were read.
 *
 * One series answers every rung of a ladder, so the list holds each series once
 * however many pillars read it. The ids are what the caller writes into
 * observation_lineage's source_series_ids, so a curve's provenance names the
 * quotes it was built from.
 */
struct ORES_MARKETDATA_SERVICE_EXPORT pillar_read final {
    std::unordered_map<std::string, double> rates_by_point_id;
    /// The instant each pillar's quote was observed at, keyed as the rates are.
    std::unordered_map<std::string, std::chrono::system_clock::time_point> observed_at_by_point_id;
    std::vector<std::string> series_ids;
};

/**
 * @brief The reference data a set of curves resolves their tenor codes under, read once.
 *
 * A curve's tenor codes resolve through one convention, and the conventions,
 * their tenors and their resolutions are the same rows for every curve of a
 * firing. This holds those rows, so a batch reads them once and resolves each
 * curve from the copy rather than paying a read per curve.
 *
 * @c schedule_dates is read only when some convention walks an event-lookup
 * schedule, which is the one case that consults it.
 */
struct ORES_MARKETDATA_SERVICE_EXPORT curve_refdata_snapshot final {
    std::vector<ores::refdata::domain::tenor> tenors;
    std::vector<ores::refdata::domain::tenor_convention> conventions;
    std::vector<ores::refdata::domain::tenor_convention_resolution> resolutions;
    std::vector<std::chrono::year_month_day> schedule_dates;
};

/**
 * @brief Reads every row a curve's tenor codes resolve against, in a fixed number of queries.
 */
ORES_MARKETDATA_SERVICE_EXPORT curve_refdata_snapshot
read_refdata_snapshot(const ores::database::context& ctx);

/**
 * @brief The reference data that resolves a curve's tenor codes, out of a snapshot
 * already read.
 *
 * Pure: the rows are read once by read_refdata_snapshot(), so a batch that
 * resolves many curves pays for the reference data once.
 *
 * @throws std::invalid_argument if the convention is not defined.
 */
ORES_MARKETDATA_SERVICE_EXPORT curve_republish_refdata_context
build_refdata_context(const curve_refdata_snapshot& snapshot,
                      std::chrono::year_month_day horizon,
                      const std::string& tenor_convention_code);

/**
 * @brief The reference data that resolves a curve's tenor codes, reading the
 * snapshot first.
 *
 * @throws std::invalid_argument if the convention is not defined.
 */
ORES_MARKETDATA_SERVICE_EXPORT curve_republish_refdata_context
build_refdata_context(const ores::database::context& ctx,
                      std::chrono::year_month_day horizon,
                      const std::string& tenor_convention_code);

/**
 * @brief Every series of the tenant, and its as-of snapshot, read once.
 *
 * A curve reads one series per pillar and a projection reads its funding
 * curve's output series, so a firing asks the same two tables for every curve
 * it builds. This holds the answer to both, so the reads stop growing with the
 * number of curves.
 *
 * The observations are held together in memory, so their size follows the
 * datums the tenant's series carry and not the number of curves read.
 */
struct ORES_MARKETDATA_SERVICE_EXPORT curve_market_snapshot final {
    std::map<boost::uuids::uuid, domain::market_series> series_by_id;
    std::map<boost::uuids::uuid, std::vector<domain::market_observation>> observations_by_series;
};

/**
 * @brief Reads every series of the tenant and their as-of snapshot, in two queries.
 *
 * @param as_of The instant each series is read at, as @c read_as_of reads it.
 */
ORES_MARKETDATA_SERVICE_EXPORT curve_market_snapshot read_market_snapshot(
    const ores::database::context& ctx, std::chrono::system_clock::time_point as_of);

/**
 * @brief Reads each pillar's quote out of a snapshot already read.
 *
 * This is read_pillar_rates() without the reads: the same matching by datum
 * term, the same silence about a pillar whose series is absent, and the same
 * provenance list.
 *
 * @throws std::invalid_argument if a pillar's tenor code does not resolve under
 * @p refctx.
 */
ORES_MARKETDATA_SERVICE_EXPORT pillar_read
read_pillar_rates(const curve_market_snapshot& snapshot,
                  const std::vector<ores::refdata::domain::ir_curve_bootstrap_pillar>& pillars,
                  const curve_republish_refdata_context& refctx);

/**
 * @brief The stored discount curve of @p output_series_id, out of a snapshot already read.
 *
 * This is read_discount_curve() without the read.
 *
 * @throws std::invalid_argument if an observation is not a discount point.
 */
ORES_MARKETDATA_SERVICE_EXPORT std::vector<ores::analytics::quant::service::bootstrapped_point>
read_discount_curve(const curve_market_snapshot& snapshot,
                    const boost::uuids::uuid& output_series_id,
                    const curve_republish_refdata_context& refctx);

/**
 * @brief The stored discount curve of @p output_series_id at @p as_of, in date order.
 *
 * @throws std::invalid_argument if an observation is not a discount point.
 */
ORES_MARKETDATA_SERVICE_EXPORT std::vector<ores::analytics::quant::service::bootstrapped_point>
read_discount_curve(const ores::database::context& ctx,
                    const boost::uuids::uuid& output_series_id,
                    std::chrono::system_clock::time_point as_of,
                    const curve_republish_refdata_context& refctx);

/**
 * @brief The observation's value as a number.
 *
 * @throws std::runtime_error naming the observation when its value is not a
 *         number.
 */
ORES_MARKETDATA_SERVICE_EXPORT double observation_value(const domain::market_observation& obs);

/**
 * @brief Reads each pillar's quote from the market series the pillar names.
 *
 * A pillar carries the soft reference to the series it reads, so this asks the
 * store for that series' observations at the as-of and takes the one whose datum
 * term is the pillar's own. The term is the pillar's end tenor resolved under
 * @p refctx, so the series says which ladder and the term says which rung of it:
 * every pillar of one spot-starting ladder reads one series at its own term.
 *
 * A pillar whose series is absent, or whose series carries no observation at the
 * term this read derived, gets no rate at all. resolve_bootstrap_pillars() then
 * fails loudly on it, so a bootstrap never quietly runs on a grid it did not read.
 *
 * @throws std::invalid_argument if a pillar's tenor code does not resolve under
 * @p refctx.
 */
ORES_MARKETDATA_SERVICE_EXPORT pillar_read
read_pillar_rates(const ores::database::context& ctx,
                  const std::vector<ores::refdata::domain::ir_curve_bootstrap_pillar>& pillars,
                  const curve_republish_refdata_context& refctx,
                  std::chrono::system_clock::time_point as_of);

}

#endif
