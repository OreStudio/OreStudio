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
#ifndef ORES_MARKETDATA_SERVICE_APP_IR_VOL_SURFACE_CALIBRATION_SERVICE_HPP
#define ORES_MARKETDATA_SERVICE_APP_IR_VOL_SURFACE_CALIBRATION_SERVICE_HPP

#include "ores.database/domain/context_fwd.hpp"
#include "ores.marketdata.api/messaging/ir_vol_surface_operation_protocol.hpp"
#include "ores.marketdata.service/export.hpp"
#include <boost/uuid/uuid.hpp>
#include <chrono>

namespace ores::marketdata::service::app {

/**
 * @brief The id of the calibration record of a blueprint at an as-of, the same on every rerun, so
 * a calibration and its publish name one record.
 */
[[nodiscard]] ORES_MARKETDATA_SERVICE_EXPORT boost::uuids::uuid
ir_vol_calibration_id_of(const boost::uuids::uuid& blueprint_id,
                         std::chrono::system_clock::time_point as_of);

/**
 * @brief Calibrates a party's interest rate volatility surface blueprint at an as-of into a
 * candidate.
 *
 * The service reads the blueprint, checks its grid before it reads a quote, reads the quotes the
 * blueprint's source series holds at the as-of, fits a smile to each cell, joins the fitted
 * expiries by the blueprint's rule, and writes the candidate: the surface as observations of the
 * blueprint's output series, each with a lineage that names the source series and the blueprint
 * version, the series' expiry, term and strike axes, and the calibration record with the fits and
 * their checks. A candidate is not a published surface. A rerun at the same as-of writes new
 * versions of the same rows.
 */
class ORES_MARKETDATA_SERVICE_EXPORT ir_vol_surface_calibration_service final {
public:
    /// The largest error of a cell's quote, in volatility, that is not reported: a hundredth of a
    /// volatility point.
    static constexpr double cell_tolerance = 0.0001;

    /**
     * @brief Fits the blueprint at the request's as-of and writes the candidate.
     *
     * A refusal is a reply with =success= false and a message that names what failed, because the
     * caller is a handler that replies with what it is given rather than catching what it is
     * thrown.
     */
    [[nodiscard]] static ::ores::marketdata::messaging::calibrate_ir_vol_surface_response
    calibrate(const ores::database::context& ctx,
              const ::ores::marketdata::messaging::calibrate_ir_vol_surface_request& request);
};

}

#endif
