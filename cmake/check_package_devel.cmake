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
# Proves the development package works for a downstream project. Run by the
# check_package_devel target with -P, it installs the devel component into an
# empty prefix, then configures, builds and runs the consumer project against
# that prefix. Any step that fails, fails the check.
#
# Inputs, all required: BINARY_DIR, CONSUMER_SOURCE_DIR, WORK_DIR, GENERATOR,
# MAKE_PROGRAM, CXX_COMPILER, BUILD_TYPE, DEPENDENCY_PREFIX.

foreach(input BINARY_DIR CONSUMER_SOURCE_DIR WORK_DIR GENERATOR MAKE_PROGRAM
        CXX_COMPILER BUILD_TYPE DEPENDENCY_PREFIX)
    if(NOT DEFINED ${input})
        message(FATAL_ERROR "check_package_devel: ${input} is not set.")
    endif()
endforeach()

# The vcpkg variables this comes from are empty outside a vcpkg build, which
# would leave the consumer's find_dependency calls failing with no hint why.
if(NOT IS_DIRECTORY "${DEPENDENCY_PREFIX}/share")
    message(FATAL_ERROR
        "check_package_devel: DEPENDENCY_PREFIX '${DEPENDENCY_PREFIX}' holds no "
        "installed packages. The check needs a vcpkg build.")
endif()

set(prefix ${WORK_DIR}/prefix)
set(consumer_build ${WORK_DIR}/consumer)

function(run_step description)
    message(STATUS "check_package_devel: ${description}")
    execute_process(COMMAND ${ARGN} RESULT_VARIABLE result)
    if(NOT result EQUAL 0)
        message(FATAL_ERROR "check_package_devel: failed to ${description}.")
    endif()
endfunction()

file(REMOVE_RECURSE ${WORK_DIR})

run_step("install the devel component into ${prefix}"
    ${CMAKE_COMMAND} --install ${BINARY_DIR} --component devel --prefix ${prefix})

# The consumer sees ORE Studio only through the prefix, and its third-party
# packages only through the dependency prefix: no path into this tree.
run_step("configure the consumer"
    ${CMAKE_COMMAND}
        -S ${CONSUMER_SOURCE_DIR}
        -B ${consumer_build}
        -G ${GENERATOR}
        -DCMAKE_MAKE_PROGRAM=${MAKE_PROGRAM}
        -DCMAKE_CXX_COMPILER=${CXX_COMPILER}
        -DCMAKE_BUILD_TYPE=${BUILD_TYPE}
        "-DCMAKE_PREFIX_PATH=${prefix}\;${DEPENDENCY_PREFIX}")

run_step("build the consumer"
    ${CMAKE_COMMAND} --build ${consumer_build})

run_step("run the consumer"
    ${consumer_build}/ores_package_consumer)
