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
#ifndef ORES_SYNTHETIC_API_FEEDS_DERIVED_IR_PROJECTION_HPP
#define ORES_SYNTHETIC_API_FEEDS_DERIVED_IR_PROJECTION_HPP

#include "ores.synthetic.api/export.hpp"
#include "ores.synthetic.api/feeds/derived_ir_vol_feed.hpp"
#include "ores.synthetic.api/messaging/derived_ir_projection_protocol.hpp"

namespace ores::synthetic::feed {

/**
 * @brief The answer to a projection read: every cell of a run with the steps it was made by.
 *
 * The expiry factor is what the model multiplied the physical level by, so a reader can follow
 * the level to the at-the-money volatility one step at a time; it is zero for a level of zero.
 * Alpha is the risk-neutral at-the-money volatility the smile is pinned to.
 */
ORES_SYNTHETIC_API_EXPORT messaging::get_derived_ir_projection_response
derived_ir_projection_of(const derived_ir_explanation& explanation);

}

#endif
