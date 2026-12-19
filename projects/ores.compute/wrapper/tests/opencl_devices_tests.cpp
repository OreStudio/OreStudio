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
#include "ores.compute.wrapper/app/opencl_devices.hpp"
#include <catch2/catch_test_macros.hpp>
#include <string>
#include <vector>

namespace {

using ores::compute::wrapper::app::find_opencl_device;
using ores::compute::wrapper::app::list_opencl_devices;
using ores::compute::wrapper::app::opencl_device;

}

TEST_CASE("a_listed_device_is_found_by_the_name_ore_gives_it") {
    const std::vector<opencl_device> devices{{.name = "OpenCL/A/Card", .gpu_double = false},
                                             {.name = "OpenCL/B/Card", .gpu_double = true}};

    const auto found = find_opencl_device(devices, "OpenCL/B/Card");

    REQUIRE(found.has_value());
    CHECK(*found == devices[1]);
}

TEST_CASE("a_device_that_is_not_there_is_refused_with_those_that_are") {
    const auto wrong = find_opencl_device({{.name = "OpenCL/A/Card"}}, "OpenCL/A/Other");
    const auto none = find_opencl_device({}, "OpenCL/A/Other");

    REQUIRE(!wrong.has_value());
    CHECK(wrong.error() ==
          "This computer has no OpenCL device named OpenCL/A/Other. It has: OpenCL/A/Card.");
    REQUIRE(!none.has_value());
    CHECK(none.error().ends_with("It has: none."));
}

TEST_CASE("listing_the_devices_answers_on_a_computer_with_or_without_opencl") {
    const auto devices = list_opencl_devices();

    if (!devices) {
        CHECK_FALSE(devices.error().empty());
        return;
    }
    for (const auto& device : *devices) {
        INFO(device.name << " in double: " << device.gpu_double);
        CHECK(device.name.starts_with("OpenCL/"));
        CHECK(find_opencl_device(*devices, device.name).has_value());
    }
}
