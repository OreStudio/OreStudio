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
#ifndef ORES_MARKETDATA_SERVICE_APP_FX_VOL_SURFACE_CALIBRATION_SERVICE_HPP
#define ORES_MARKETDATA_SERVICE_APP_FX_VOL_SURFACE_CALIBRATION_SERVICE_HPP

#include "ores.database/domain/context_fwd.hpp"
#include "ores.marketdata.api/messaging/fx_vol_quote_fit_operation_protocol.hpp"
#include "ores.marketdata.api/messaging/fx_vol_surface_operation_protocol.hpp"
#include "ores.marketdata.service/app/fx_vol_surface_calibration_plan.hpp"
#include "ores.marketdata.service/export.hpp"
#include <boost/uuid/uuid.hpp>
#include <chrono>
#include <map>
#include <span>
#include <vector>

namespace ores::marketdata::service::app {

/**
 * @brief The id of the calibration record of a blueprint at an as-of, the same on every rerun, so
 * a calibration and its publish name one record.
 */
[[nodiscard]] ORES_MARKETDATA_SERVICE_EXPORT boost::uuids::uuid
calibration_id_of(const boost::uuids::uuid& blueprint_id,
                  std::chrono::system_clock::time_point as_of);

/**
 * @brief Calibrates a party's FX volatility surface blueprint at an as-of into a candidate.
 *
 * The service reads the blueprint, its pillars and their sources, and the pair's FX option
 * convention, and checks the recipe before it reads a quote. It then reads the party's published
 * forward set of the pair and the quote of each source series at the as-of, fits the smile model,
 * and writes the candidate: the grid as observations of the blueprint's output series, each with a
 * lineage that names the source series, their weights and the blueprint version, the series'
 * expiry and strike axes, and the calibration record with the fit and its checks. A candidate is
 * not a published surface. A rerun at the same as-of writes new versions of the same rows.
 */
class ORES_MARKETDATA_SERVICE_EXPORT fx_vol_surface_calibration_service final {
public:
    /// The largest error of a pillar, in volatility, that is not reported: a tenth of a point.
    static constexpr double pillar_tolerance = 0.001;

    /// The fewest expiries a surface is published with: below this its term structure is too
    /// thin to read, and the calibration is refused.
    static constexpr std::size_t minimum_expiries = 3;

    /**
     * @brief The recipes of every blueprint the party holds.
     *
     * One read of the party's blueprints, one of their pillars, one of the
     * pillars' sources and one of the conventions they name: the catalogue a
     * party's surfaces are fitted from, read once for the party rather than
     * once for each of its surfaces.
     */
    [[nodiscard]] static std::vector<surface_calibration_recipe>
    read_party_recipes(const ores::database::context& ctx);

    /**
     * @brief The party's quotes at one instant, in one statement.
     *
     * Every series the party sees, each giving the latest point of each datum at
     * or before @p as_of. A surface reads the series its own pillars name out of
     * this snapshot, so a party's surfaces share one read of the market.
     */
    [[nodiscard]] static std::map<boost::uuids::uuid, surface_series_quotes>
    read_party_quotes(const ores::database::context& ctx,
                      std::chrono::system_clock::time_point as_of);

    /**
     * @brief Calibrates a set of recipes at one instant, as one batch.
     *
     * The batch runs in stages over every surface: it reads what each fit needs, fits them all
     * with no store touched, builds each candidate's rows, and writes the candidates of the set
     * as one act, each entity as one set of rows. A surface that is refused at any stage is
     * answered with why and leaves the batch; the others go on. A set the store refuses is
     * written again one surface at a time, so one refusal does not cost its neighbours.
     *
     * @param ctx     The party's context.
     * @param recipes The recipes to calibrate, each with its pillars, sources and convention.
     * @param quotes  The party's quote snapshot, as @c read_party_quotes gives it.
     * @param as_of   The instant every surface of the batch reads its quotes and forwards at.
     * @return One answer for each recipe, in the order of @p recipes.
     */
    [[nodiscard]] static std::vector<ores::marketdata::messaging::calibrate_fx_vol_surface_response>
    calibrate_batch(const ores::database::context& ctx,
                    std::span<const surface_calibration_recipe* const> recipes,
                    const std::map<boost::uuids::uuid, surface_series_quotes>& quotes,
                    std::chrono::system_clock::time_point as_of);

    /**
     * @brief Calibrates a recipe the caller has already read, as a batch of one.
     *
     * @param ctx     The party's context.
     * @param recipe  The blueprint's recipe, with its pillars, sources and convention.
     * @param quotes  The party's quote snapshot, as @c read_party_quotes gives it.
     * @param request Names the blueprint to calibrate and the as-of to calibrate at.
     */
    [[nodiscard]] static ores::marketdata::messaging::calibrate_fx_vol_surface_response
    calibrate_from(const ores::database::context& ctx,
                   const surface_calibration_recipe& recipe,
                   const std::map<boost::uuids::uuid, surface_series_quotes>& quotes,
                   const ores::marketdata::messaging::calibrate_fx_vol_surface_request& request);

    [[nodiscard]] static ores::marketdata::messaging::calibrate_fx_vol_surface_response
    calibrate(const ores::database::context& ctx,
              const ores::marketdata::messaging::calibrate_fx_vol_surface_request& request);

    /**
     * @brief Reads each source's quotes as a smile by delta, and writes nothing.
     *
     * The convention is the pair's own, read from reference data, and the market is the party's
     * published forward set at the as-of, read once for every source. Each source is fitted on its
     * own, so one that cannot be fitted is answered with why and the others still are.
     */
    [[nodiscard]] static ores::marketdata::messaging::fit_fx_vol_quotes_response
    fit_quotes(const ores::database::context& ctx,
               const ores::marketdata::messaging::fit_fx_vol_quotes_request& request);
};

}

#endif
