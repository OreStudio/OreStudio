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
#ifndef ORES_MARKETDATA_SERVICE_APP_SURFACE_RESOLUTION_RECORD_HPP
#define ORES_MARKETDATA_SERVICE_APP_SURFACE_RESOLUTION_RECORD_HPP

#include "ores.database/domain/context_fwd.hpp"
#include "ores.marketdata.api/domain/surface_resolution.hpp"
#include "ores.refdata.api/domain/ir_vol_surface_blueprint.hpp"
#include <boost/uuid/uuid.hpp>
#include <chrono>
#include <expected>
#include <string>
#include <vector>

namespace ores::marketdata::service::app {

/**
 * @brief How a party resolves a finding of one surface at one as-of, as a trader states it.
 */
struct surface_resolution_statement {
    /// =ir_vol_surface= or =fx_vol_surface=.
    std::string surface_kind;
    /// The blueprint of the surface, as a UUID string.
    std::string blueprint_id;
    std::chrono::system_clock::time_point as_of;
    /// =exclude_quote=, =roll_forward=, =override_mark= or =pin_parameter=.
    std::string resolution_kind;
    /// The oresmd address of an excluded quote or of a marked surface point, the cell and
    /// parameter a pin keeps, or empty for the whole surface.
    std::string target;
    /// The mark an override writes, as a volatility, or the value a pin keeps; zero for every
    /// other kind.
    double value = 0.0;
    /// A change reason of the surface category that applies to a new record.
    std::string reason_code;
    /// Why, in the person's own words.
    std::string commentary;
};

/**
 * @brief What a record or a withdrawal came to, in the words a screen shows.
 */
struct surface_resolution_result {
    bool success = false;
    std::string message;
    /// The resolution recorded, when a record succeeded.
    std::string id;
};

/**
 * @brief Records a party's resolution of a finding of a surface.
 *
 * The act reads the blueprint to find the surface's party, and the session's account is who
 * recorded it. Refused, with the words a person reads: an unknown surface kind or resolution
 * kind, a blueprint the caller cannot read, an exclusion that names no quote or a roll forward
 * that names one, a reason outside the surface category or one that does not apply to a new
 * record, an empty commentary, and a point of the surface that already carries a resolution.
 */
surface_resolution_result record_surface_resolution(const ores::database::context& ctx,
                                                    const surface_resolution_statement& statement);

/**
 * @brief Withdraws a resolution that stands.
 *
 * The act writes a version that carries the reason for the withdrawal and then deletes the row,
 * so the history keeps who withdrew it and why. Refused: an unknown resolution, a reason outside
 * the surface category or one that does not apply to a delete, and an empty commentary.
 */
surface_resolution_result withdraw_surface_resolution(const ores::database::context& ctx,
                                                      const std::string& id,
                                                      const std::string& reason_code,
                                                      const std::string& commentary);

/**
 * @brief The resolutions that stand for a blueprint at an as-of, which its calibration applies.
 */
std::vector<domain::surface_resolution>
standing_surface_resolutions(const ores::database::context& ctx,
                             const boost::uuids::uuid& blueprint_id,
                             std::chrono::system_clock::time_point as_of);

/**
 * @brief The series a source switch chooses for a surface, or why the calibration cannot read it
 * in place of the blueprint's source.
 *
 * The chosen series quotes what the source quotes under another provider: it has the source's
 * address, the blueprint's party holds it, and it is neither the source nor the output series.
 * The act that records a switch and the calibration that applies it both ask this, so a switch
 * that stands is one the calibration reads.
 */
[[nodiscard]] std::expected<boost::uuids::uuid, std::string>
switched_source_of(const ores::database::context& ctx,
                   const ores::refdata::domain::ir_vol_surface_blueprint& blueprint,
                   const std::string& target);

}

#endif
