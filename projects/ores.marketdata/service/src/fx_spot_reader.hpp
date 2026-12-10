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
#ifndef ORES_MARKETDATA_SERVICE_FX_SPOT_READER_HPP
#define ORES_MARKETDATA_SERVICE_FX_SPOT_READER_HPP

#include "fx_forward_ladder_plan.hpp"
#include "ores.database/domain/context_fwd.hpp"
#include "ores.marketdata.service/export.hpp"
#include <boost/uuid/uuid.hpp>
#include <chrono>
#include <optional>
#include <string>

namespace ores::marketdata::service {

/// A pair's spot as read: its value, when it was observed and the series that held it.
struct spot_reading final {
    double value = 0.0;
    std::chrono::system_clock::time_point observed_at{};
    std::string series_id;
};

/// The latest spot of a pair at or before the as-of, from the party's highest-ranked source that
/// holds one, or nothing when no source does.
ORES_MARKETDATA_SERVICE_EXPORT std::optional<spot_reading>
find_spot(const ores::database::context& ctx,
          const fx_pair_codes& pair,
          std::chrono::system_clock::time_point as_of,
          const std::optional<boost::uuids::uuid>& party_id);

}

#endif
