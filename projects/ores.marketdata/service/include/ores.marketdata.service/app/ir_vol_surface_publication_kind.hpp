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
#ifndef ORES_MARKETDATA_SERVICE_APP_IR_VOL_SURFACE_PUBLICATION_KIND_HPP
#define ORES_MARKETDATA_SERVICE_APP_IR_VOL_SURFACE_PUBLICATION_KIND_HPP

#include "ores.database/domain/context_fwd.hpp"
#include "ores.marketdata.api/domain/ir_vol_surface_calibration.hpp"
#include "ores.marketdata.api/messaging/ir_vol_surface_operation_protocol.hpp"
#include "ores.marketdata.service/export.hpp"
#include <optional>
#include <string>

namespace ores::marketdata::service::app {

/**
 * @brief Why a calibration may not be published under any rule, or nothing when it may.
 *
 * A surface with calendar or wing arbitrage fails a blocking check, and so does one whose checks
 * cannot be read. A cell error beyond the tolerance is advisory: the decider weighs it.
 */
[[nodiscard]] ORES_MARKETDATA_SERVICE_EXPORT std::optional<std::string>
ir_vol_blocking_failure_of(const ores::marketdata::domain::ir_vol_surface_calibration& calibration);

/**
 * @brief The published interest rate surfaces the filters select, the one in use first.
 *
 * A set that a request raised and no person or rule published is not a published
 * surface, so it is not in the list: the acts screen reads the request, and this
 * reads the sets a party can price from.
 *
 * The publish records are read in @p ctx, the caller's. The blueprint's display
 * facts are read in @p blueprint_ctx, which is the installation's read of the
 * reference data: a person's session holds the party the surface belongs to and
 * not the reference-data privilege the blueprint's own policy asks for, so a
 * join in the caller's context answers with a row's columns and none of its
 * blueprint.
 */
[[nodiscard]] ORES_MARKETDATA_SERVICE_EXPORT
    ores::marketdata::messaging::list_published_ir_vol_surfaces_response
    list_published_ir_vol_surfaces(
        const ores::database::context& ctx,
        const ores::database::context& blueprint_ctx,
        const ores::marketdata::messaging::list_published_ir_vol_surfaces_request& request);

/**
 * @brief The published surface a person reads, and the subject a request states.
 *
 * The read answers with the surface the as-of rule selects, never with a candidate: the publish
 * records which calibration became the set in use, and this class finds that set and hands it to
 * the caller. The publish itself is the lifecycle's, in publication_lifecycle.cpp.
 */
class ORES_MARKETDATA_SERVICE_EXPORT ir_vol_surface_published_reader final {
public:
    /**
     * @brief The published surface of a blueprint at an as-of, or a slice of it.
     *
     * Never a candidate. The publish records are read in @p ctx, the caller's, and the
     * blueprint in @p blueprint_ctx, the installation's read of the reference data, for
     * the reason the list states: the blueprint's own policy answers a person's session
     * with the publish row and none of the blueprint it names, so a party that published
     * a surface could not draw it.
     */
    [[nodiscard]] static ores::marketdata::messaging::get_published_ir_vol_surface_response
    read_published(
        const ores::database::context& ctx,
        const ores::database::context& blueprint_ctx,
        const ores::marketdata::messaging::get_published_ir_vol_surface_request& request);

    [[nodiscard]] static ores::marketdata::messaging::get_ir_vol_surface_publish_subject_response
    read(const ores::database::context& ctx,
         const ores::marketdata::messaging::get_ir_vol_surface_publish_subject_request& request);
};

}

#endif
