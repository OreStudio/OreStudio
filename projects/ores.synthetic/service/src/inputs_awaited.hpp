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
#ifndef ORES_SYNTHETIC_SERVICE_INPUTS_AWAITED_HPP
#define ORES_SYNTHETIC_SERVICE_INPUTS_AWAITED_HPP

#include <stdexcept>

namespace ores::synthetic::service {

/**
 * @brief A generator that cannot be built yet, because reference data it reads is still to
 * come, such as a calendar's dates before a tenant's provisioning builds them.
 *
 * The generator runner builds it again on the next demand, so it is a wait and not a fault.
 */
class inputs_awaited final : public std::runtime_error {
public:
    using std::runtime_error::runtime_error;
};

}

#endif
