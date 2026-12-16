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
# Exports ORE Studio as a CMake package, so a downstream project links it with
# find_package(OreStudio CONFIG) and ores:: targets.
#
# The module runs once, after every component is added. It finds each shared
# ores.*.lib target by walking the directory tree, so a new library joins the
# package with no edit of its own. Everything it installs goes in the devel
# install component:
#
#   lib/                      every exported library
#   include/                  the public headers of every exported library
#   lib/cmake/OreStudio/      OreStudioTargets.cmake, OreStudioConfig.cmake and
#                             its version file
#
# A shared library joins the export, and so does every ORE Studio target its
# interface links name, whatever its type. A third-party target in those links
# must come from a package in ores_package_dependencies below, because the
# config file finds exactly those packages and nothing else. Configure fails on
# a target from any other package, so the config file cannot drift from what
# the libraries need.

set(ORES_PACKAGE_INSTALL_CMAKEDIR lib/cmake/OreStudio)

set(ORES_DEVEL_PUBLISH_DIR "" CACHE PATH
    "When set, every build installs the devel component here, so a downstream \
project builds against it with this directory on CMAKE_PREFIX_PATH. A local \
stand-in until CI publishes the package.")

# One entry per third-party package an exported target may link, as
# <key>=<find_dependency arguments>, and no other: configure fails on a link
# the table does not name and on an entry no link uses. The key is the namespace of a target such
# as OpenSSL::SSL, or the whole name of a link with no namespace, such as
# msgpack-c. Boost is not here: its components come from the targets
# themselves.
set(ores_package_dependencies
    "Eigen3=Eigen3 CONFIG"
    "LibArchive=LibArchive"
    "OpenSSL=OpenSSL"
    "PostgreSQL=PostgreSQL"
    "cli=cli CONFIG"
    "cnats=cnats CONFIG"
    "magic_enum=magic_enum CONFIG"
    "msgpack-c=msgpack-c CONFIG"
    "yyjson=yyjson CONFIG")

function(_ores_package_collect_targets directory out_var)
    get_property(targets DIRECTORY ${directory} PROPERTY BUILDSYSTEM_TARGETS)
    get_property(subdirectories DIRECTORY ${directory} PROPERTY SUBDIRECTORIES)
    foreach(subdirectory IN LISTS subdirectories)
        _ores_package_collect_targets(${subdirectory} sub_targets)
        list(APPEND targets ${sub_targets})
    endforeach()
    set(${out_var} ${targets} PARENT_SCOPE)
endfunction()

# Strips the generator expressions a link item may carry. LINK_ONLY marks the
# private links of a static library, which its consumers still link. Any other
# generator expression is refused, because the walk cannot tell which branch a
# consumer takes.
function(_ores_package_unwrap_link item out_var)
    if(item MATCHES "^\\$<LINK_ONLY:([^<>]+)>$")
        set(item "${CMAKE_MATCH_1}")
    elseif(item MATCHES "\\$<")
        message(FATAL_ERROR
            "ores_package: cannot export the link item '${item}': the walk "
            "does not follow generator expressions other than LINK_ONLY.")
    endif()
    set(${out_var} "${item}" PARENT_SCOPE)
endfunction()

function(ores_package_export)
    # The publish target installs on every build, so report only the files that
    # changed rather than thirteen thousand up-to-date headers.
    set(CMAKE_INSTALL_MESSAGE LAZY)

    _ores_package_collect_targets(${CMAKE_SOURCE_DIR}/projects all_targets)

    set(pending "")
    foreach(target IN LISTS all_targets)
        get_target_property(type ${target} TYPE)
        if(target MATCHES "^ores\\..+\\.lib$" AND type STREQUAL "SHARED_LIBRARY")
            list(APPEND pending ${target})
        endif()
    endforeach()
    if(NOT pending)
        message(FATAL_ERROR "ores_package: found no shared ores.*.lib target.")
    endif()

    # A worklist over interface links: each ORE Studio target found joins the
    # export, and each third-party target found names a package to depend on.
    set(exported "")
    set(boost_components "")
    set(dependency_keys "")
    while(pending)
        list(POP_FRONT pending target)
        if(target IN_LIST exported)
            continue()
        endif()
        list(APPEND exported ${target})

        get_target_property(links ${target} INTERFACE_LINK_LIBRARIES)
        if(NOT links)
            continue()
        endif()
        foreach(raw_link IN LISTS links)
            _ores_package_unwrap_link("${raw_link}" link)

            # A package found in a subdirectory gives imported targets that are
            # not visible from here, so a third-party link is known by its name:
            # its namespace when it has one, else the whole name.
            set(is_ores_target FALSE)
            if(TARGET ${link})
                get_target_property(imported ${link} IMPORTED)
                if(NOT imported)
                    set(is_ores_target TRUE)
                endif()
            endif()

            if(is_ores_target)
                list(APPEND pending ${link})
            elseif(link MATCHES "^Boost::(.+)$")
                set(component "${CMAKE_MATCH_1}")
                if(NOT component MATCHES "^(boost|headers)$")
                    list(APPEND boost_components ${component})
                endif()
                list(APPEND dependency_keys Boost)
            elseif(link MATCHES "^([^:]+)::")
                list(APPEND dependency_keys ${CMAKE_MATCH_1})
            else()
                list(APPEND dependency_keys ${link})
            endif()
        endforeach()
    endwhile()

    list(REMOVE_DUPLICATES boost_components)
    list(SORT boost_components)
    list(REMOVE_DUPLICATES dependency_keys)
    list(SORT dependency_keys)

    # An entry no exported target links is a package the libraries no longer
    # use publicly, or no longer use at all, and the config would find it for
    # nothing.
    foreach(entry IN LISTS ores_package_dependencies)
        string(FIND "${entry}" "=" separator)
        string(SUBSTRING "${entry}" 0 ${separator} key)
        if(NOT key IN_LIST dependency_keys)
            message(FATAL_ERROR
                "ores_package: no exported target links '${key}'. Remove its "
                "entry from ores_package_dependencies in "
                "${CMAKE_CURRENT_FUNCTION_LIST_FILE}.")
        endif()
    endforeach()

    set(find_dependencies "")
    foreach(key IN LISTS dependency_keys)
        if(key STREQUAL "Boost")
            string(JOIN " " components ${boost_components})
            string(APPEND find_dependencies
                "find_dependency(Boost ${Boost_VERSION} CONFIG COMPONENTS ${components})\n")
            continue()
        endif()
        set(arguments "")
        foreach(entry IN LISTS ores_package_dependencies)
            string(FIND "${entry}" "=" separator)
            string(SUBSTRING "${entry}" 0 ${separator} entry_key)
            if(entry_key STREQUAL key)
                math(EXPR value_start "${separator} + 1")
                string(SUBSTRING "${entry}" ${value_start} -1 arguments)
                break()
            endif()
        endforeach()
        if(NOT arguments)
            message(FATAL_ERROR
                "ores_package: an exported target links '${key}', but "
                "ores_package_dependencies in "
                "${CMAKE_CURRENT_FUNCTION_LIST_FILE} names no package for it. "
                "Add one, so OreStudioConfig.cmake finds it.")
        endif()
        string(APPEND find_dependencies "find_dependency(${arguments})\n")
    endforeach()

    set(header_directories "")
    foreach(target IN LISTS exported)
        get_target_property(type ${target} TYPE)
        if(NOT type MATCHES "^(SHARED|STATIC|INTERFACE)_LIBRARY$")
            message(FATAL_ERROR
                "ores_package: cannot export ${target}, a ${type}: the package "
                "holds libraries only.")
        endif()

        string(REGEX REPLACE "^ores\\.(.+)\\.lib$" "\\1" export_name ${target})
        set_target_properties(${target} PROPERTIES EXPORT_NAME ${export_name})

        # The include path names a directory of this tree, which a consumer of
        # the installed package does not have. BUILD_INTERFACE keeps it for the
        # build, and INSTALL_INTERFACE gives the consumer the installed copy.
        get_target_property(includes ${target} INTERFACE_INCLUDE_DIRECTORIES)
        if(includes)
            set(wrapped "")
            foreach(include IN LISTS includes)
                if(include MATCHES "\\$<")
                    list(APPEND wrapped "${include}")
                    continue()
                endif()
                cmake_path(NORMAL_PATH include)
                cmake_path(IS_PREFIX CMAKE_SOURCE_DIR "${include}" in_source)
                cmake_path(IS_PREFIX CMAKE_BINARY_DIR "${include}" in_binary)
                if(NOT in_source AND NOT in_binary)
                    message(FATAL_ERROR
                        "ores_package: ${target} has the include path "
                        "'${include}', which is outside this tree.")
                endif()
                list(APPEND header_directories "${include}")
                list(APPEND wrapped "$<BUILD_INTERFACE:${include}>")
            endforeach()
            list(APPEND wrapped "$<INSTALL_INTERFACE:include>")
            set_target_properties(${target} PROPERTIES
                INTERFACE_INCLUDE_DIRECTORIES "${wrapped}")
        endif()
    endforeach()

    install(TARGETS ${exported}
        EXPORT OreStudioTargets
        LIBRARY DESTINATION lib COMPONENT devel
        ARCHIVE DESTINATION lib COMPONENT devel)

    list(REMOVE_DUPLICATES header_directories)
    foreach(directory IN LISTS header_directories)
        install(DIRECTORY ${directory}/
            DESTINATION include
            COMPONENT devel
            FILES_MATCHING PATTERN "*.hpp" PATTERN "*.h")
    endforeach()

    install(EXPORT OreStudioTargets
        NAMESPACE ores::
        DESTINATION ${ORES_PACKAGE_INSTALL_CMAKEDIR}
        COMPONENT devel)

    include(CMakePackageConfigHelpers)
    set(ORES_PACKAGE_FIND_DEPENDENCIES "${find_dependencies}")
    configure_package_config_file(
        ${CMAKE_SOURCE_DIR}/cmake/OreStudioConfig.cmake.in
        ${CMAKE_BINARY_DIR}/package/OreStudioConfig.cmake
        INSTALL_DESTINATION ${ORES_PACKAGE_INSTALL_CMAKEDIR})
    write_basic_package_version_file(
        ${CMAKE_BINARY_DIR}/package/OreStudioConfigVersion.cmake
        VERSION ${PROJECT_VERSION}
        COMPATIBILITY ExactVersion)
    install(FILES
        ${CMAKE_BINARY_DIR}/package/OreStudioConfig.cmake
        ${CMAKE_BINARY_DIR}/package/OreStudioConfigVersion.cmake
        DESTINATION ${ORES_PACKAGE_INSTALL_CMAKEDIR}
        COMPONENT devel)

    list(LENGTH exported exported_count)
    message(STATUS "ores_package: exporting ${exported_count} targets as ores::")
    message(STATUS "ores_package: dependencies: ${dependency_keys}")

    # The development package is the devel component on its own: libraries,
    # headers and CMake files, with none of the applications.
    set(package_name
        "OreStudio-devel-${PROJECT_VERSION}-${CMAKE_SYSTEM_NAME}-${CMAKE_SYSTEM_PROCESSOR}")
    set(staging ${CMAKE_BINARY_DIR}/package/staging/${package_name})
    file(MAKE_DIRECTORY ${CMAKE_BINARY_DIR}/package/staging ${CMAKE_BINARY_DIR}/packages)
    add_custom_target(package_devel
        COMMENT "Packaging ${package_name}"
        COMMAND ${CMAKE_COMMAND} -E rm -rf ${staging}
        COMMAND ${CMAKE_COMMAND} --install ${CMAKE_BINARY_DIR}
            --component devel --prefix ${staging}
        COMMAND ${CMAKE_COMMAND} -E tar czf
            ${CMAKE_BINARY_DIR}/packages/${package_name}.tar.gz
            --format=gnutar ${package_name}
        COMMAND ${CMAKE_COMMAND} -E echo
            "Wrote ${CMAKE_BINARY_DIR}/packages/${package_name}.tar.gz"
        WORKING_DIRECTORY ${CMAKE_BINARY_DIR}/package/staging
        DEPENDS ${exported}
        VERBATIM)

    # Installing in place, rather than unpacking a fresh tarball, leaves an
    # unchanged file's timestamp alone, so the consumer rebuilds only what an
    # ORE Studio change touched. A file ORE Studio deletes stays behind.
    if(ORES_DEVEL_PUBLISH_DIR)
        add_custom_target(publish_devel ALL
            COMMENT "Publishing the devel component to ${ORES_DEVEL_PUBLISH_DIR}"
            COMMAND ${CMAKE_COMMAND} --install ${CMAKE_BINARY_DIR}
                --component devel --prefix ${ORES_DEVEL_PUBLISH_DIR}
            DEPENDS ${exported}
            VERBATIM)
    endif()

    add_custom_target(check_package_devel
        COMMENT "Building a consumer against the installed devel component"
        COMMAND ${CMAKE_COMMAND}
            -DBINARY_DIR=${CMAKE_BINARY_DIR}
            -DCONSUMER_SOURCE_DIR=${CMAKE_SOURCE_DIR}/cmake/package_consumer
            -DWORK_DIR=${CMAKE_BINARY_DIR}/package/check
            -DGENERATOR=${CMAKE_GENERATOR}
            -DMAKE_PROGRAM=${CMAKE_MAKE_PROGRAM}
            -DCXX_COMPILER=${CMAKE_CXX_COMPILER}
            -DBUILD_TYPE=${CMAKE_BUILD_TYPE}
            -DDEPENDENCY_PREFIX=${VCPKG_INSTALLED_DIR}/${VCPKG_TARGET_TRIPLET}
            -P ${CMAKE_SOURCE_DIR}/cmake/check_package_devel.cmake
        DEPENDS ${exported}
        VERBATIM)
endfunction()
