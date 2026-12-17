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
#ifndef ORES_MARKETDATA_CORE_CLASSIFICATION_FITTED_MEASURE_HPP
#define ORES_MARKETDATA_CORE_CLASSIFICATION_FITTED_MEASURE_HPP

#include "ores.marketdata.core/export.hpp"
#include <span>
#include <string>
#include <string_view>

namespace ores::marketdata::core {

/**
 * @brief The measure of a value fitted to series, from the measures those series state.
 *
 * A fit is risk-neutral only when every series it read is: a surface fitted to one physical
 * quote among risk-neutral ones is not a price, so it states the physical measure. A fit that
 * read nothing has no claim to a price either.
 */
[[nodiscard]] ORES_MARKETDATA_CORE_EXPORT std::string_view
fitted_measure(std::span<const std::string> source_measures);

}

#endif
