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

set(name "ores.http.iam")
set(lib_binary_name ${name})
set(lib_target_name ${name}.lib)
set(ORES_HTTP_IAM_DIR ${CMAKE_CURRENT_SOURCE_DIR}/..)

include(${CMAKE_CURRENT_SOURCE_DIR}/component_files.cmake)

# ores.http is an application-internal component: its parts are linked into
# ores.http.server.exe and are not useful as redistributable artifacts. Keep
# static, so the parts share no import/export macro.
add_library(${lib_target_name} STATIC ${files} ${HEADERS})
set_target_properties(${lib_target_name} PROPERTIES
    OUTPUT_NAME ${lib_binary_name})

target_include_directories(${lib_target_name} PUBLIC
    ${ORES_HTTP_IAM_DIR}/include)

target_link_libraries(${lib_target_name}
    PUBLIC
        ores.http.api.lib
        ores.nats.lib
        ores.logging.lib
        # The account screens answer an account's picture, an assets image.
        ores.assets.api.lib
        # The tenancy screens paint each status and type with a dq badge.
        ores.dq.api.lib
        # Party provisioning places the new party under the tenant's root party.
        ores.refdata.api.lib
        # The tenant roster joins each tenant with the run that set it up.
        ores.workflow.api.lib
        # The setup screens read the wizards' settings and record the first run's end.
        ores.variability.api.lib
        # The door reads a provider's discovery and its published keys over https.
        ores.http.client.lib
    PRIVATE
        ores.http.nats.lib
        # A tenant's parties, read inside it, are the refdata part's party page.
        ores.http.refdata.lib
        ores.iam.api.lib
        ores.utility.lib)

if(NOT WIN32)
    install(TARGETS ${lib_target_name} ARCHIVE DESTINATION lib)
endif()
