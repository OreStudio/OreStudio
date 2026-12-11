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
/**
 * AUTO-GENERATED FILE - DO NOT EDIT MANUALLY
 * Template: cpp_domain_type_class.hpp.mustache
 * To modify, update the template and regenerate.
 */
#ifndef ORES_MARKETDATA_API_DOMAIN_IR_VOL_SURFACE_CALIBRATION_HPP
#define ORES_MARKETDATA_API_DOMAIN_IR_VOL_SURFACE_CALIBRATION_HPP

#include "ores.utility/uuid/tenant_id.hpp"
#include <boost/uuid/uuid.hpp>
#include <chrono>
#include <string>
#include <string_view>

namespace ores::marketdata::domain {

/**
 * @brief The candidate of one interest rate volatility surface calibration and its checks.
 *
 * A calibration fits a blueprint's smile model to the quotes its grid reads at an as-of,
 * and writes the surface as observations of the blueprint's output series. Those
 * observations are the candidate's grid. This record is what the calibration found
 * beside them: the level at the money and the eSSVI rho and psi of each cell, how far each cell's
 * quotes are from the smile, the arbitrage the surface admits, and the cells no
 * contributor quoted. They belong to one calibration, not to the blueprint, so they
 * are held here, against the candidate, and the publish of the candidate reads them.
 *
 * The blueprint and the as-of are the natural key. A calibration of the same
 * blueprint at the same as-of writes a new version of this record, so a rerun
 * converges on one candidate and its history keeps the earlier fits.
 *
 * The three JSON arrays are the checks, in the shapes the calibrate reply uses.
 * cell_fits has one entry for each cell that had a full set of quotes, naming its
 * expiry, its term, its level at the money, its rho and psi, the largest error of its
 * quotes and whether that error is beyond the tolerance. violations names each
 * arbitrage condition the surface breaks, by kind, cell and expiry. missing_cells
 * names each cell the surface does not state, with the strike levels it lacks: a cell
 * no contributor quoted, and one the interpolation could not join. A cell in neither
 * array is one the blueprint's interpolation rule stated from the two fitted expiries
 * it lies between, so the two arrays and the rule account for every cell of the grid.
 * The source series of each grid point is in the point's observation_lineage.
 *
 * This is a record of its own and not a widening of fx_vol_surface_calibration:
 * that record holds the three scalars of an SSVI fit and the forward publish it read,
 * and a grid of cells is neither.
 */
struct ir_vol_surface_calibration final {
    /**
     * @brief Version number for optimistic locking and change tracking.
     */
    int version = 0;

    /**
     * @brief Tenant identifier for multi-tenancy isolation.
     */
    utility::uuid::tenant_id tenant_id = utility::uuid::tenant_id::system();

    /**
     * @brief Surrogate UUID identifying this record, derived from the blueprint and the as-of so a
     * rerun names the same record.
     */
    boost::uuids::uuid id;

    /**
     * @brief The ir_vol_surface_blueprint (in ores.refdata) the calibration followed.
     */
    boost::uuids::uuid blueprint_id;

    /**
     * @brief The instant the calibration read its quotes at, and the instant its grid is dated.
     */
    std::chrono::system_clock::time_point as_of;

    /**
     * @brief The party that owns the blueprint, and so the surface.
     */
    boost::uuids::uuid party_id;

    /**
     * @brief The version of the blueprint the calibration followed.
     */
    int blueprint_version = 0;

    /**
     * @brief The market_series the grid was written to, as observations at the as-of.
     */
    boost::uuids::uuid output_series_id;

    /**
     * @brief The model fitted at each cell, such as normal_essvi.
     */
    std::string smile_model;

    /**
     * @brief The rule the blueprint names for joining two fitted expiries, such as
     * linear_total_variance.
     */
    std::string expiry_interpolation;

    /**
     * @brief The largest absolute error of a quote of a cell, in volatility.
     */
    double max_cell_error{};

    /**
     * @brief How many cells hold a quote further from the smile than the tolerance.
     */
    int cells_beyond_tolerance = 0;

    /**
     * @brief Serialised JSON array: for each fitted cell its expiry, term, level at the money, rho,
     * psi, largest quote error and whether that error is beyond the tolerance.
     */
    std::string cell_fits;

    /**
     * @brief Serialised JSON array of the arbitrage conditions the surface breaks, each a kind
     * (calendar or wing), a cell, an expiry and a description. Empty for a surface free of
     * arbitrage.
     */
    std::string violations;

    /**
     * @brief Serialised JSON array of the cells the surface does not state, each its expiry, its
     * term and the strike levels it lacks: a cell no contributor quoted, and one the interpolation
     * could not join. A cell in neither this array nor cell_fits was stated by the interpolation
     * rule.
     */
    std::string missing_cells;

    /**
     * @brief Username of the person who last modified this interest rate volatility surface
     * calibration.
     */
    std::string modified_by;

    /**
     * @brief Username of the account that performed this action.
     */
    std::string performed_by;

    /**
     * @brief Code identifying the reason for the change.
     *
     * References change_reasons table (soft FK).
     */
    std::string change_reason_code;

    /**
     * @brief Free-text commentary explaining the change.
     */
    std::string change_commentary;

    /**
     * @brief Timestamp when this version of the record was recorded.
     *
     * The transaction-time window's start, which the store sets from its own
     * clock. It travels with the audit members because it is only ever read
     * with them: the history builder takes a version type that carries an
     * actor *and* this timestamp, so an entity without the actor has no use
     * for the timestamp either.
     */
    std::chrono::system_clock::time_point recorded_at;

    /**
     * @brief Value equality.
     *
     * Every generated domain type is a value: two of them are equal when their
     * members are, whatever the entity means. A test that round-trips one
     * through the wire asserts exactly that, so equality is part of the shape
     * rather than something each entity decides -- an entity without it cannot
     * be round-trip tested at all, which is why the omission went unnoticed
     * until the diff payloads were the first generated types to have a test.
     */
    friend bool operator==(const ir_vol_surface_calibration&,
                           const ir_vol_surface_calibration&) = default;
};

/**
 * @brief Dispatch-key identifier for ir_vol_surface_calibration, e.g. for the
 * generic history-diff request and action registries. Single source
 * of truth: every call site spells entity_type_of(value) regardless
 * of which entity it holds.
 */
[[nodiscard]] constexpr std::string_view entity_type_of(const ir_vol_surface_calibration&) {
    return "ores.marketdata.ir_vol_surface_calibration";
}

}

#endif
