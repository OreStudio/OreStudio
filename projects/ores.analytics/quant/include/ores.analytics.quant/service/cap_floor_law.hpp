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
#ifndef ORES_ANALYTICS_QUANT_SERVICE_CAP_FLOOR_LAW_HPP
#define ORES_ANALYTICS_QUANT_SERVICE_CAP_FLOOR_LAW_HPP

#include "ores.analytics.quant/export.hpp"
#include "ores.analytics.quant/service/essvi_surface.hpp"

namespace ores::analytics::quant::service {

/**
 * @brief A caplet's slice at one expiry: its law's, moved by a swaption tenor's deviation from
 * its own law.
 *
 * A currency's caps and swaptions share one state. A caplet on an index of tenor delta is an
 * option on a one-period swap, so its law is the swaption tenor law at term delta, read from the
 * same short rate; the swaption tenor carries the latent state, the noise by which a surface
 * strays from its law. The caplet takes that state as the tenor's deviation from its law at the
 * same expiry:
 *
 * - theta is the caplet law's theta times the tenor's over its law's, so the caplet's ATM normal
 *   variance strays from its law in the same proportion as the tenor's;
 * - rho is the caplet law's rho plus the tenor's less its law's, held within essvi_rho_bound;
 * - the curvature psi over root theta is the caplet law's plus the tenor's less its law's, kept
 *   at or above essvi_psi_floor.
 *
 * A tenor that sits on its law therefore gives the caplet law's slice. The slice is held free of
 * butterfly arbitrage alone, since each caplet is an option on a forward rate of its own.
 *
 * @pre Every theta is above zero.
 *
 * @param tenor The swaption tenor's slice at the expiry.
 * @param tenor_law The slice the tenor's law gives at the expiry.
 * @param caplet_law The slice the caplet's law gives at the expiry.
 */
[[nodiscard]] ORES_ANALYTICS_QUANT_EXPORT essvi_slice caplet_slice_of(
    const essvi_slice& tenor, const essvi_slice& tenor_law, const essvi_slice& caplet_law) noexcept;

}

#endif
