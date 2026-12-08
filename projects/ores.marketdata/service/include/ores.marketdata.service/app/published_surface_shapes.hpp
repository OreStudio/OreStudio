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
#ifndef ORES_MARKETDATA_SERVICE_APP_PUBLISHED_SURFACE_SHAPES_HPP
#define ORES_MARKETDATA_SERVICE_APP_PUBLISHED_SURFACE_SHAPES_HPP

#include "ores.database/domain/context_fwd.hpp"
#include <map>
#include <string>
#include <string_view>
#include <vector>

namespace ores::marketdata::service::app {

/**
 * @brief One at the money point of a published surface: its expiry, its term
 * where the surface has terms, and its volatility.
 */
struct surface_shape_point final {
    std::string expiry;
    std::string term;
    double volatility = 0.0;
};

/**
 * @brief The shape of a surface for the small plot of its line: the at the
 * money volatility of each expiry, in the order of the expiries.
 *
 * A surface with terms is read at its middle term, so the plot is one line and
 * not a cube. A point whose expiry or term does not read as a tenor makes the
 * shape empty: a plot that left a point out would state a shape the surface
 * does not have.
 */
std::vector<double> surface_shape_of(std::vector<surface_shape_point> points);

/**
 * @brief Which points of a published set make its shape.
 *
 * A surface is read along its expiries at the money. A curve has no expiry and
 * no strike: every point of it is a pillar, read along its terms.
 */
enum class shape_axis { expiry_at_the_money, term };

/**
 * @brief The shapes of the published sets of one page, by publish id, read in
 * one statement.
 *
 * @p publishes_table is the table of the publish records of the kind. A set
 * whose points do not read has no entry, so its line draws no plot.
 * A failure of the read gives no shapes and is logged: the list is whole
 * without its plots.
 */
std::map<std::string, std::vector<double>>
read_surface_shapes(const ores::database::context& ctx,
                    std::string_view publishes_table,
                    shape_axis axis,
                    const std::vector<std::string>& publish_ids);

}

#endif
