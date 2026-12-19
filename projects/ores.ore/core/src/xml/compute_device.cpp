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
#include "ores.ore.core/xml/compute_device.hpp"
#include <format>

namespace ores::ore::xml {

namespace {

constexpr std::string_view device_parameter = R"(<Parameter name="ExternalComputeDevice">)";
constexpr std::string_view precision_parameter =
    R"(<Parameter name="UseDoublePrecisionForExternalCalculation">)";
constexpr std::string_view parameter_end = "</Parameter>";

void erase_parameters(std::string& document, std::string_view parameter) {
    for (auto at = document.find(parameter); at != std::string::npos;
         at = document.find(parameter, at)) {
        const auto end = document.find(parameter_end, at);
        if (end == std::string::npos)
            return;
        document.erase(at, end + parameter_end.size() - at);
    }
}

}

input_files
with_compute_device(const input_files& files, std::string_view device, bool double_precision) {
    auto out = files;
    const auto stated = std::format("{}{}{}{}{}{}",
                                    device_parameter,
                                    device,
                                    parameter_end,
                                    precision_parameter,
                                    double_precision ? "true" : "false",
                                    parameter_end);
    for (auto& [name, document] : out) {
        if (document.find(device_parameter) == std::string::npos)
            continue;
        erase_parameters(document, precision_parameter);
        for (auto at = document.find(device_parameter); at != std::string::npos;
             at = document.find(device_parameter, at + stated.size())) {
            const auto end = document.find(parameter_end, at);
            if (end == std::string::npos)
                break;
            document.replace(at, end + parameter_end.size() - at, stated);
        }
    }
    return out;
}

std::string with_node_device(std::string document, std::string_view device) {
    for (auto at = document.find(node_device); at != std::string::npos;
         at = document.find(node_device, at + device.size()))
        document.replace(at, node_device.size(), device);
    return document;
}

}
