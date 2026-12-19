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
#ifndef ORES_COMPUTE_WRAPPER_APP_OPENCL_DEVICES_HPP
#define ORES_COMPUTE_WRAPPER_APP_OPENCL_DEVICES_HPP

#include "ores.compute.wrapper/export.hpp"
#include <expected>
#include <string>
#include <string_view>
#include <vector>

namespace ores::compute::wrapper::app {

/**
 * @brief An OpenCL device of this computer.
 */
struct opencl_device final {
    /** @brief The name ORE gives it, OpenCL/platform/device, or empty for no device. */
    std::string name;
    /** @brief Whether it prices in double precision. */
    bool gpu_double = false;

    friend bool operator==(const opencl_device&, const opencl_device&) = default;
};

/**
 * @brief The devices the OpenCL library of this computer lists.
 *
 * The library is loaded when the node runs, so a node with no GPU needs none.
 *
 * @return the devices, or the sentence that says why they could not be listed.
 */
[[nodiscard]] ORES_COMPUTE_WRAPPER_EXPORT std::expected<std::vector<opencl_device>, std::string>
list_opencl_devices();

/**
 * @brief The device of a name among those listed.
 *
 * @return the device, or the sentence that names the devices there are.
 */
[[nodiscard]] ORES_COMPUTE_WRAPPER_EXPORT std::expected<opencl_device, std::string>
find_opencl_device(const std::vector<opencl_device>& devices, std::string_view name);

}

#endif
