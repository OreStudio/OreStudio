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
#ifndef ORES_HTTP_IAM_TESTS_TEST_SUITE_HPP
#define ORES_HTTP_IAM_TESTS_TEST_SUITE_HPP

#include "ores.platform/environment/environment.hpp"
#include <optional>
#include <string>
#include <string_view>

/**
 * @brief The logger name of every test file in this target.
 */
inline constexpr std::string_view test_suite("ores.http.iam.tests");

/**
 * @brief The value the run stated for @p name, or nothing when it stated none
 * or stated it empty.
 *
 * A live case is written to skip where a deployment states nothing, and the
 * stating is the same reading in every case: the environment, one name, an
 * empty value read as absent.
 */
inline std::optional<std::string> test_suite_environment(const char* name) {
    auto value = ores::platform::environment::environment::get_value(name);
    if (value && !value->empty())
        return value;
    return std::nullopt;
}

#endif
