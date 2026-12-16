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
# FOR A PARTICULAR PURPOSE. See the GNU General Public License for more details.
#
# You should have received a copy of the GNU General Public License along with
# this program; if not, write to the Free Software Foundation, Inc., 51 Franklin
# Street, Fifth Floor, Boston, MA 02110-1301, USA.
#
#
# A downstream project that builds against the installed ORE Studio package
# and nothing else. The check_package_devel target configures, builds and runs
# it against a fresh install of the devel component, so a package that does
# not work for a consumer fails the check.
cmake_minimum_required(VERSION 3.28 FATAL_ERROR)

project(ores_package_consumer LANGUAGES CXX)

set(CMAKE_CXX_STANDARD 23)
set(CMAKE_CXX_STANDARD_REQUIRED ON)

find_package(OreStudio CONFIG REQUIRED)

add_executable(ores_package_consumer main.cpp)
target_link_libraries(ores_package_consumer PRIVATE
    ores::utility
    ores::iam.client)
