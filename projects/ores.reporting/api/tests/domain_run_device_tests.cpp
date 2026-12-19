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
#include "ores.reporting.api/domain/run_device.hpp"
#include <catch2/catch_test_macros.hpp>

using ores::reporting::domain::is_gpu;
using ores::reporting::domain::run_device;
using ores::reporting::domain::run_device_of;
using ores::reporting::domain::to_code;

TEST_CASE("every_device_reads_back_from_its_code", "[run_device]") {
    for (const auto device : {run_device::cpu, run_device::gpu_double, run_device::gpu_single})
        CHECK(run_device_of(to_code(device)) == device);
}

TEST_CASE("a_code_that_names_no_device_is_refused", "[run_device]") {
    CHECK_FALSE(run_device_of("").has_value());
    CHECK_FALSE(run_device_of("cuda").has_value());
    CHECK_FALSE(run_device_of("CPU").has_value());
}

TEST_CASE("only_the_two_gpu_devices_need_a_card", "[run_device]") {
    CHECK_FALSE(is_gpu(run_device::cpu));
    CHECK(is_gpu(run_device::gpu_double));
    CHECK(is_gpu(run_device::gpu_single));
}
