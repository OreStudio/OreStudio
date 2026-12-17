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
#ifndef ORES_MARKETDATA_CORE_SERVICE_PUBLISHED_CURVE_SET_HPP
#define ORES_MARKETDATA_CORE_SERVICE_PUBLISHED_CURVE_SET_HPP

#include "ores.database/domain/context_fwd.hpp"
#include "ores.marketdata.api/domain/curve_publish.hpp"
#include "ores.marketdata.api/domain/market_observation.hpp"
#include "ores.marketdata.api/domain/market_series.hpp"
#include "ores.marketdata.core/export.hpp"
#include <boost/uuid/uuid.hpp>
#include <chrono>
#include <optional>
#include <span>
#include <string_view>
#include <vector>

namespace ores::marketdata::service {

/**
 * @brief A curve's published set at an as-of, and the points it published.
 */
struct resolved_curve_set final {
    domain::curve_publish set;
    /// The observations of the output series at exactly the set's as-of.
    std::vector<domain::market_observation> points;
};

/**
 * @brief The read rule for a curve's output series: a read by as-of takes a published set.
 *
 * The output series holds every candidate's points as well as every published
 * set's, so a read of its observations by as-of would serve whatever was
 * computed last. A reader resolves the set first and reads the points at that
 * set's own as-of, so no candidate and no withdrawn set reaches it.
 */
class ORES_MARKETDATA_CORE_EXPORT published_curve_set final {
public:
    /**
     * @brief The set a reader at @p as_of uses, out of the sets of one series.
     *
     * The newest published set at or before @p as_of that is not withdrawn,
     * and at an equal as-of the one published last. A superseded set is still
     * taken, because it was the set in force at its own as-of.
     */
    [[nodiscard]] static std::optional<domain::curve_publish>
    select(std::span<const domain::curve_publish> sets,
           std::chrono::system_clock::time_point as_of);

    /// The derivation kind the bootstrap stamps on the output series it writes to.
    static constexpr std::string_view curve_bootstrap_kind = "IR_CURVE_BOOTSTRAP";

    /**
     * @brief Whether @p series is the output of a curve bootstrap.
     *
     * The address does not tell: an imported zero quote has the address of a
     * curve's zero series. The bootstrap stamps the series it writes to.
     */
    [[nodiscard]] static bool is_curve_output(const domain::market_series& series);

    /**
     * @brief The published set of a curve's output series at @p as_of, with its points.
     *
     * Nothing when no set is published at or before @p as_of.
     */
    [[nodiscard]] static std::optional<resolved_curve_set>
    read(const ores::database::context& ctx,
         const boost::uuids::uuid& output_series_id,
         std::chrono::system_clock::time_point as_of);

    /**
     * @brief The as-ofs of a curve's published sets from @p from to @p to, in order.
     *
     * A read over a range states these instants, so it shows each published set
     * at its own as-of and no candidate. A withdrawn set is left out; a superseded
     * one is kept, because it was the set in force at its own as-of.
     */
    [[nodiscard]] static std::vector<std::chrono::system_clock::time_point>
    published_as_ofs(const ores::database::context& ctx,
                     const boost::uuids::uuid& output_series_id,
                     std::chrono::system_clock::time_point from,
                     std::chrono::system_clock::time_point to);

    /**
     * @brief The instants a range read of a series states, under the read rule.
     *
     * For a series that is no curve's output, @p stated as it came. For a curve's,
     * the as-ofs of its published sets in the range, kept to @p stated when the
     * caller named instants. Nothing means the read has no instant to show.
     */
    [[nodiscard]] static std::optional<std::vector<std::chrono::system_clock::time_point>>
    range_instants(const ores::database::context& ctx,
                   const domain::market_series& series,
                   std::chrono::system_clock::time_point from,
                   std::chrono::system_clock::time_point to,
                   const std::vector<std::chrono::system_clock::time_point>& stated);

    /**
     * @brief Whether an observation at @p observed is one of @p set's points.
     *
     * The store keeps microseconds, so the instants compare at that precision.
     */
    [[nodiscard]] static bool is_point_of(const domain::curve_publish& set,
                                          std::chrono::system_clock::time_point observed);

    /**
     * @brief The points of one set: the observations of its series at exactly its as-of.
     */
    [[nodiscard]] static std::vector<domain::market_observation>
    points_of(const ores::database::context& ctx, const domain::curve_publish& set);
};

}

#endif
