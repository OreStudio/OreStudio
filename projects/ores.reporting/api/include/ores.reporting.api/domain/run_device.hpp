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
#ifndef ORES_REPORTING_API_DOMAIN_RUN_DEVICE_HPP
#define ORES_REPORTING_API_DOMAIN_RUN_DEVICE_HPP

#include <optional>
#include <string_view>

namespace ores::reporting::domain {

/**
 * @brief What a run prices its scripted trades on, and at which precision.
 */
enum class run_device { cpu, gpu_double, gpu_single };

/**
 * @brief The setting of the system that names the device of every run.
 */
inline constexpr std::string_view run_device_setting = "reporting.device";

/**
 * @brief The code a device travels and is stored under.
 */
[[nodiscard]] constexpr std::string_view to_code(run_device device) {
    switch (device) {
        case run_device::cpu:
            return "cpu";
        case run_device::gpu_double:
            return "gpu_double";
        case run_device::gpu_single:
            return "gpu_single";
    }
    return "cpu";
}

/**
 * @brief The device a code names, or nothing when it names none.
 */
[[nodiscard]] constexpr std::optional<run_device> run_device_of(std::string_view code) {
    for (const auto device : {run_device::cpu, run_device::gpu_double, run_device::gpu_single})
        if (to_code(device) == code)
            return device;
    return std::nullopt;
}

[[nodiscard]] constexpr bool is_gpu(run_device device) {
    return device != run_device::cpu;
}

}

#endif
