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
#ifndef ORES_PLATFORM_CONCURRENCY_HPP
#define ORES_PLATFORM_CONCURRENCY_HPP

/**
 * @brief Concurrency primitives whose standard spelling is not portable.
 *
 * Holds the types that stand in for a C++20 standard facility a supported
 * standard library does not implement, so the portability decision lives here
 * rather than as a preprocessor branch in every caller.
 */
#include "ores.platform/concurrency/backoff.hpp"
#include "ores.platform/concurrency/stoppable_thread.hpp"

namespace ores::platform::concurrency {}


#endif
