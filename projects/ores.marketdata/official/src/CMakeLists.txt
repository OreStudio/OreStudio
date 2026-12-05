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
# Template: cmake_component_service_src.mustache
# To modify, update the template and regenerate.
set(name "ores.marketdata.official")
set(lib_binary_name ${name})
set(lib_target_name ${name}.lib)

include(${CMAKE_CURRENT_SOURCE_DIR}/component_files.cmake)

set(lib_files ${files})
list(FILTER lib_files EXCLUDE REGEX "main.cpp")

add_library(${lib_target_name} ${lib_files})
target_compile_definitions(${lib_target_name} PRIVATE ORES_MARKETDATA_OFFICIAL_LIBRARY)
set_target_properties(${lib_target_name} PROPERTIES
    OUTPUT_NAME ${lib_binary_name})
set_target_properties(${lib_target_name}
    PROPERTIES VERSION ${PROJECT_VERSION} SOVERSION ${PROJECT_VERSION_MAJOR})

target_include_directories(${lib_target_name} PUBLIC
    ${CMAKE_CURRENT_SOURCE_DIR}/../include)

target_link_libraries(${lib_target_name}
    PUBLIC
        ores.service.lib
        ores.security.lib
        ores.marketdata.core.lib
        ores.nats.lib
        ores.database.lib
        ores.utility.lib
        ores.telemetry.core.lib)

# A component declares here what the profile cannot know: the libraries it
# needs beyond the baseline above, and the find_package calls they bring.

find_package(Boost REQUIRED COMPONENTS json program_options)

target_link_libraries(${lib_target_name}
    PUBLIC
        ores.marketdata.api.lib
        ores.http.client.lib
        ores.nats.lib
        ores.service.lib
        ores.utility.lib
        # A publisher's key is sealed to the account this unit acts for, and the
        # exchange that opens it is the client's, not this component's.
        ores.vault.client.lib
        # The store's verbs demand a session, and the adapter signs in on the
        # account its deployment states.
        ores.iam.client.lib
        Boost::json
        Boost::program_options)

target_link_libraries(${lib_target_name}
    PRIVATE
        # The horizon a fetch window starts after is the as_of_date of the dataset the
        # source caches, and its message types are DQ's.
        ores.dq.api.lib)

install(TARGETS ${lib_target_name} LIBRARY DESTINATION lib)

set(exe_binary_name ${name})
set(exe_target_name ${name}.exe)

set(exe_files ${files})
list(FILTER exe_files INCLUDE REGEX "main.cpp")

add_executable(${exe_target_name} ${exe_files})
set_target_properties(${exe_target_name} PROPERTIES
    OUTPUT_NAME ${exe_binary_name})

target_link_libraries(${exe_target_name}
    PRIVATE
        ${lib_target_name}
        ores.openssl_cleanup
        Threads::Threads)

install(TARGETS ${exe_target_name} RUNTIME DESTINATION bin)
