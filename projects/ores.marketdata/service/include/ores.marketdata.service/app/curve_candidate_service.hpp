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
#ifndef ORES_MARKETDATA_SERVICE_APP_CURVE_CANDIDATE_SERVICE_HPP
#define ORES_MARKETDATA_SERVICE_APP_CURVE_CANDIDATE_SERVICE_HPP

#include "ores.database/domain/context_fwd.hpp"
#include "ores.marketdata.api/domain/ir_curve_candidate.hpp"
#include "ores.marketdata.service/app/prepared_curve.hpp"
#include "ores.marketdata.service/export.hpp"
#include <boost/uuid/uuid.hpp>
#include <chrono>
#include <optional>

namespace ores::marketdata::service::app {

/**
 * @brief The id of the candidate of a curve configuration at an as-of, the same
 * on every rerun, so a compute and the publish that names it reach one record.
 */
[[nodiscard]] ORES_MARKETDATA_SERVICE_EXPORT boost::uuids::uuid
curve_candidate_id_of(const boost::uuids::uuid& bootstrap_config_id,
                      std::chrono::system_clock::time_point as_of);

/**
 * @brief Computes and stores the candidate of a curve, before anyone is asked
 * to publish it.
 *
 * A candidate is the points a bootstrap wrote to the curve's output series at
 * the as-of and the record of what it found beside them. The read rule keeps the
 * points from every reader until a set is published, so storing one publishes
 * nothing.
 */
class ORES_MARKETDATA_SERVICE_EXPORT curve_candidate_service final {
public:
    using context = ores::database::context;

    /// The candidate of a configuration at an as-of, or none when none was stored.
    [[nodiscard]] static std::optional<domain::ir_curve_candidate>
    read(const context& ctx,
         const boost::uuids::uuid& bootstrap_config_id,
         std::chrono::system_clock::time_point as_of);

    /**
     * @brief Stores what a build found.
     *
     * A solved curve writes its points and its record, and a failed one writes
     * its record, so the raise can say why it is refused. A deferred curve writes
     * nothing: its inputs have not arrived and the next compute tries again. A
     * result the stored candidate already holds writes nothing, so a retried
     * compute does not add a version.
     *
     * The points and the record are written in one transaction of their own.
     *
     * @return The candidate as stored, or none for a deferred curve.
     */
    static std::optional<domain::ir_curve_candidate> store(const context& ctx,
                                                           const prepared_curve& built);

    /**
     * @brief store(), inside the caller's transaction, so a firing stores every
     * candidate of its set in one.
     */
    static std::optional<domain::ir_curve_candidate> store_in(const context& tx,
                                                              const prepared_curve& built);

    /**
     * @brief Builds one curve at an as-of and stores its candidate.
     *
     * This is the compute a person asks for before raising a publish. A firing
     * builds its whole set in one pass and calls store() for each curve instead.
     */
    static prepared_curve compute(const context& ctx,
                                  const boost::uuids::uuid& bootstrap_config_id,
                                  std::chrono::system_clock::time_point as_of);
};

}

#endif
