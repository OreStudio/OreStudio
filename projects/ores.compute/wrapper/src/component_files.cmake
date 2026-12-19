# -*- mode: cmake; cmake-tab-width: 4; indent-tabs-mode: nil -*-
#
# Copyright (C) 2026 Marco Craveiro <marco.craveiro@gmail.com>
#
# This program is free software; you can redistribute it and/or modify it under
# the terms of the GNU General Public License as published by the Free Software
# Foundation; either version 3 of the License, or (at your option) any later
# version.
#
# This program is distributed in the hope that it will be useful, but WITHOUT
# ANY WARRANTY; without even the implied warranty of MERCHANTABILITY or FITNESS
# FOR A PARTICULAR PURPOSE. See the GNU General Public License for more
# details.
#
# You should have received a copy of the GNU General Public License along with
# this program; if not, write to the Free Software Foundation, Inc., 51
# Franklin Street, Fifth Floor, Boston, MA 02110-1301, USA.
#
# AUTO-GENERATED FILE - DO NOT EDIT MANUALLY
# Template: cmake_component_files_src.mustache
# To modify, update the template and regenerate.
set(files
    "app/application.cpp"
    "app/claim_loop.cpp"
    "app/host.cpp"
    "app/job_scratch.cpp"
    "app/log_publisher.cpp"
    "app/opencl_devices.cpp"
    "app/package_cache.cpp"
    "config/options.cpp"
    "config/parser.cpp"
    "main.cpp"
)

# The headers are listed for the install and IDE targets.
set(HEADERS
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.compute.wrapper/app/application.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.compute.wrapper/app/claim_loop.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.compute.wrapper/app/host.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.compute.wrapper/app/job_scratch.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.compute.wrapper/app/log_publisher.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.compute.wrapper/app/opencl_devices.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.compute.wrapper/app/package_cache.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.compute.wrapper/config/options.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.compute.wrapper/config/parser.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.compute.wrapper/config/parser_exception.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.compute.wrapper/export.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.compute.wrapper/ores.compute.wrapper.hpp"
)
