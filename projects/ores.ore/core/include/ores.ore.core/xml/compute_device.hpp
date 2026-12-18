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
#ifndef ORES_ORE_CORE_XML_COMPUTE_DEVICE_HPP
#define ORES_ORE_CORE_XML_COMPUTE_DEVICE_HPP

#include "ores.ore.core/export.hpp"
#include "ores.ore.core/xml/run_package.hpp"
#include <string>
#include <string_view>

/**
 * @file compute_device.hpp
 * @brief The device ORE prices a run's scripted trades on.
 *
 * A pricing configuration says which scripted products may price on a device. The
 * run says which device that is, so one configuration serves a CPU and a GPU run.
 */
namespace ores::ore::xml {

/**
 * @brief ORE's own CPU device, which every build carries.
 */
inline constexpr std::string_view cpu_device = "BasicCpu/Default/Default";

/**
 * @brief Stands for the OpenCL device of the node that takes the run.
 *
 * ORE names a device after its card, so the name is known only on the node. The
 * node writes its own name in place of this one before it starts ORE.
 */
inline constexpr std::string_view node_device = "OpenCL/Node/Default";

/**
 * @brief The input files, with every pricing configuration that names a device
 * naming this one, at this precision. A file that names no device is unchanged.
 */
ORES_ORE_CORE_EXPORT input_files with_compute_device(const input_files& files,
                                                     std::string_view device,
                                                     bool double_precision);

/**
 * @brief The document with the node's own device in place of node_device.
 */
ORES_ORE_CORE_EXPORT std::string with_node_device(std::string document, std::string_view device);

}

#endif
