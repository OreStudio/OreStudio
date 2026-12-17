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
#ifndef ORES_ANALYTICS_QUANT_TESTS_COST_MEASUREMENT_HPP
#define ORES_ANALYTICS_QUANT_TESTS_COST_MEASUREMENT_HPP

#include <cstddef>

/**
 * @brief The allocations of this thread, counted by the operator new that
 * schedule_engine_cost_tests.cpp replaces for the whole test binary. Work done on another
 * thread is not counted here.
 */
extern thread_local std::size_t counted_allocations;

/// Whether this build is optimised and unsanitised, so a measured time may be held to a bound.
#if !defined(NDEBUG) || defined(__SANITIZE_ADDRESS__) || defined(__SANITIZE_THREAD__)
inline constexpr bool build_is_optimised = false;
#elif defined(__has_feature)
#    if __has_feature(address_sanitizer) || __has_feature(thread_sanitizer) || \
        __has_feature(memory_sanitizer)
inline constexpr bool build_is_optimised = false;
#    else
inline constexpr bool build_is_optimised = true;
#    endif
#else
inline constexpr bool build_is_optimised = true;
#endif

#endif
