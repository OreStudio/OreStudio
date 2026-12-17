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
#ifndef ORES_MARKETDATA_SERVICE_APP_CURVE_REPUBLISH_SERVICE_HPP
#define ORES_MARKETDATA_SERVICE_APP_CURVE_REPUBLISH_SERVICE_HPP

#include "ores.analytics.quant/service/curve_bootstrap_engine.hpp"
#include "ores.database/domain/context_fwd.hpp"
#include "ores.logging/logger.hpp"
#include "ores.marketdata.service/app/build_health.hpp"
#include "ores.marketdata.service/app/prepared_curve.hpp"
#include "ores.marketdata.service/export.hpp"
#include "ores.refdata.api/domain/ir_curve_bootstrap_config.hpp"
#include <boost/uuid/uuid.hpp>
#include <chrono>
#include <expected>
#include <string>
#include <vector>

namespace ores::marketdata::service::app {

/**
 * @brief Why a build did not run: one of its declared inputs is not there.
 *
 * A deferral is not a failure. The build did not start, so the curve keeps the
 * set it published before, and the next firing tries again: a projection curve
 * is deferred in the pass that builds its funding curve, and any curve is
 * deferred until its quotes arrive.
 */
struct ORES_MARKETDATA_SERVICE_EXPORT curve_deferral final {
    /// The input that was not there, named so a read of the log says which.
    std::string reason;
};

/**
 * @brief Bootstraps an IR curve configuration, and writes the points a build produced.
 *
 * compute() and prepare() build a curve and write nothing; write_points() writes
 * what a build produced to the output series. Writing points publishes nothing:
 * curve_candidate_service stores them as a candidate, and a publish request that
 * names the candidate is what makes them a published set.
 */
class ORES_MARKETDATA_SERVICE_EXPORT curve_republish_service {
private:
    inline static std::string_view logger_name = "ores.marketdata.service.curve_republish_service";

    [[nodiscard]] static auto& lg() {
        using namespace ores::logging;
        static auto instance = make_logger(logger_name);
        return instance;
    }

public:
    using context = ores::database::context;

    /**
     * @brief Resolves and bootstraps @p bootstrap_config_id's pillars as of @p as_of, without
     * writing anything -- the preview half of the compute/publish split (see class docs).
     *
     * @param ctx Database context, already tenant-scoped by the caller.
     * @param bootstrap_config_id The ir_curve_bootstrap_config to bootstrap.
     * @param as_of The raw grid's as-of snapshot to bootstrap from.
     * @return One bootstrapped_point per pillar, or the deferral that says which
     * input is not there yet.
     * @throws std::invalid_argument if the config does not exist.
     * @throws std::runtime_error if the build fails, with the reason prepare() states.
     */
    static std::expected<std::vector<ores::analytics::quant::service::bootstrapped_point>,
                         curve_deferral>
    compute(const context& ctx,
            const boost::uuids::uuid& bootstrap_config_id,
            std::chrono::system_clock::time_point as_of);

    /**
     * @brief Builds one curve and states what became of it, writing nothing.
     *
     * Solved carries the points, the series they read and the facts the health
     * is graded from; deferred names the input that has not arrived; failed says
     * why the bootstrap broke. A configuration that does not exist is not a
     * build that broke, so it throws as compute() does.
     *
     * One curve is a batch of one, so it reads every curve the config names, its
     * funding curve and the curves a cross-currency anchor is placed against, as
     * they were published.
     */
    static prepared_curve prepare(const context& ctx,
                                  const boost::uuids::uuid& bootstrap_config_id,
                                  std::chrono::system_clock::time_point as_of);

    /**
     * @brief Writes the points a caller already built, without building them.
     *
     * A firing that solved every curve of its set states each result here, so the
     * apply writes the observations and their lineage instead of paying for the
     * build a second time. republish() is this after compute(), which is why the
     * two share one body.
     *
     * @param ctx Database context, already tenant-scoped by the caller.
     * @param config The configuration the points are the output of.
     * @param points The discount factors, in the order the pillars were solved.
     * @param source_series_ids The market series the quotes were read from, each
     * named once; this is what the lineage records.
     * @param as_of The instant the points are stamped at, and the lineage's
     * source as-of.
     * @throws std::invalid_argument if the config, its output market_series row,
     * or a point's datum is missing or malformed. The write is all or nothing, so
     * a fault leaves no half-written set.
     */
    static void
    write_points(const context& ctx,
                 const ores::refdata::domain::ir_curve_bootstrap_config& config,
                 const std::vector<ores::analytics::quant::service::bootstrapped_point>& points,
                 const std::vector<std::string>& source_series_ids,
                 std::chrono::system_clock::time_point as_of);
};

}

#endif
