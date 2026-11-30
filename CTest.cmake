# -*- mode: cmake; cmake-tab-width: 4; indent-tabs-mode: nil -*-
#
# Copyright (C) 2024 Marco Craveiro <marco.craveiro@gmail.com>
#
# This program is free software; you can redistribute it and/or modify
# it under the terms of the GNU General Public License as published by
# the Free Software Foundation; either version 3 of the License, or
# (at your option) any later version.
#
# This program is distributed in the hope that it will be  useful,
# but WITHOUT ANY WARRANTY; without even the implied warranty of
# MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE. See the
# GNU General Public License for more details.
#
# You should have received a copy of the GNU General Public License
# along with this program; if not, write to the Free Software
# Foundation, Inc., 51 Franklin Street, Fifth Floor, Boston,
# MA 02110-1301, USA.
#
cmake_minimum_required(VERSION 3.29 FATAL_ERROR)

#
# Handle input parameters to script. Define them as internal CMake
# variables.
#
if(DEFINED CTEST_SCRIPT_ARG)
    # transform ctest script arguments of the form
    # script.ctest,var1=value1,var2=value2
    # to variables with the respective names set to the respective values
    string(REPLACE "," ";" script_args "${CTEST_SCRIPT_ARG}")
    foreach(current_var ${script_args})
        if ("${current_var}" MATCHES "^([^=]+)=(.+)$")
            set("${CMAKE_MATCH_1}" "${CMAKE_MATCH_2}")
        endif()
    endforeach()
endif()

#
# Detect if we are in GitHub or not.
#
if(NOT DEFINED "ENV{GITHUB_ACTIONS}")
    message(STATUS "This script is being run outside of GitHub-Actions.")
else ()
    message(STATUS "This script is being run inside of GitHub-Actions")
endif()

#
# Ensure all mandatory parameters have been set. Handle all optional parameters
# as well.
#
if(NOT DEFINED preset)
    message(FATAL_ERROR "Parameter preset not defined.")
endif()
message(STATUS "CDash preset: ${preset}")

set(build_name ${preset})
if(DEFINED build_postfix)
    set(build_name ${build_name}-${build_postfix})
endif()
message(STATUS "CDash build name: ${build_name}")

if(NOT DEFINED build_group)
    message(FATAL_ERROR "Parameter build_group not defined.")
endif()

if(NOT DEFINED with_memcheck)
    set(with_memcheck OFF)
endif()
message(STATUS "Memory Check: ${with_memcheck}")

#
# Parse the preset to extract input parameters, and validate them.
#
string(TOLOWER "${preset}" preset_lower)
string(REPLACE "-" ";" preset_list ${preset_lower})
list(LENGTH preset_list pl_length)
if (NOT pl_length EQUAL 4)
    message(FATAL_ERROR "Invalid preset: ${preset}")
endif()

# Setup the operative system.
list(GET preset_list 0 operative_system)
if(NOT DEFINED operative_system)
    message(FATAL_ERROR "Operative system not supplied.")
endif()

 if(${operative_system} STREQUAL "linux")
     message(STATUS "OS: Linux")
 elseif(${operative_system} STREQUAL "windows")
     message(STATUS "OS: Windows")
 elseif(${operative_system} STREQUAL "macos")
     message(STATUS "OS: Mac OS")
 else()
    message(FATAL_ERROR "Unsupported operative system: ${operative_system}")
endif()

# Setup the compiler.
list(GET preset_list 1 compiler)
if(NOT DEFINED compiler)
    message(FATAL_ERROR "Compiler not supplied.")
endif()

if(${compiler} STREQUAL "gcc")
    message(STATUS "Compiler: GCC")
elseif(${compiler} STREQUAL "clang")
    message(STATUS "Compiler: Clang")
elseif(${compiler} STREQUAL "msvc")
    message(STATUS "Compiler: MSVC")
elseif(${compiler} STREQUAL "msvc-clang-cl")
    message(STATUS "Compiler: Clang-CL (MSVC)")
else()
    message(FATAL_ERROR "Unsupported compiler: ${compiler}")
endif()

# Setup the configuration
list(GET preset_list 2 configuration)
if(NOT DEFINED configuration)
     message(FATAL_ERROR "Configuration not supplied.")
 endif()

if(configuration STREQUAL "debug")
    message(STATUS "CMake configuration: Debug")
    set(CTEST_CONFIGURATION_TYPE "Debug")
elseif(configuration STREQUAL "release")
    message(STATUS "CMake configuration: Release")
    set(CTEST_CONFIGURATION_TYPE "Release")
elseif(configuration STREQUAL "asan")
    # The sanitizer preset builds with RelWithDebInfo: the sanitizer needs
    # symbols to name a frame, and the optimisation it keeps is what lets the
    # leg finish a run.
    message(STATUS "CMake configuration: AddressSanitizer")
    set(CTEST_CONFIGURATION_TYPE "RelWithDebInfo")
else()
    message(FATAL_ERROR "Configuration not supported: ${configuration}")
endif()

# Setup the build tool.
list(GET preset_list 3 build_tool)
if(NOT DEFINED build_tool)
    message(FATAL_ERROR "Build tool not supplied.")
endif()

if(build_tool STREQUAL "ninja")
    message(STATUS "Build tool: Ninja")
    set(CTEST_CMAKE_GENERATOR "Ninja")
elseif(build_tool STREQUAL "make")
    message(STATUS "Build tool: Unix Makefiles")
    set(CTEST_CMAKE_GENERATOR "Unix Makefiles")
else()
    message(FATAL_ERROR "Unsupported build tool: ${build_tool}")
endif()

# Setup the build group.
if(build_group STREQUAL "Nightly")
    message(STATUS "CDash build_group: Nightly")
elseif(build_group STREQUAL "Continuous")
    message(STATUS "CDash build_group: Continuous")
elseif(build_group STREQUAL "Canary")
    message(STATUS "CDash build_group: Canary")
elseif(build_group STREQUAL "Experimental")
    message(STATUS "CDash build_group: Experimental")
else()
    message(FATAL_ERROR "Build group not supported: ${build_group}")
endif()

#
# Setup CTest variables
#
if (DEFINED ENV{VORE_BUILD_PROVIDER})
    set(CTEST_SITE $ENV{VORE_BUILD_PROVIDER})
else()
    site_name(APP_SITE)
    set(CTEST_SITE "${APP_SITE}")
endif()

#
# Setup the build name
#
set(CTEST_BUILD_NAME "${build_name}")

# Note that we expect CTest to be executed at the top-level directory.
set(CTEST_SOURCE_DIRECTORY "${CMAKE_CURRENT_SOURCE_DIR}")
message(STATUS "Source directory: ${CTEST_SOURCE_DIRECTORY}")

# Note that we have hard-coded the paths to match the presets. This is not very
# nice but since it should not change often, it suffices.
set(CTEST_BINARY_DIRECTORY "${CTEST_SOURCE_DIRECTORY}/build/output/${preset}")
message(STATUS "Binary directory: ${CTEST_BINARY_DIRECTORY}")

# Determine the number of jobs to run in parallel.
include(ProcessorCount)
ProcessorCount(nproc)
message(STATUS "Available processors: ${nproc}")
if(NOT "$ENV{CTEST_MAX_PARALLELISM}" STREQUAL "")
    if(nproc GREATER "$ENV{CTEST_MAX_PARALLELISM}")
        set(nproc "$ENV{CTEST_MAX_PARALLELISM}")
    endif()
endif()

# We assume Ninja, but this also works for make.
message(STATUS "Number of parallel jobs: ${nproc}")
set(CTEST_BUILD_FLAGS "-l${nproc}")

# How long to wait between timed-out CTest submissions
set(retry_delay 300)

# How many times to retry timed-out CTest submissions
set(retry_count 10)

set(WITH_COVERAGE false)
if(DEFINED code_coverage)
    if(${code_coverage} EQUAL 1)
        if(${compiler} STREQUAL "gcc")
            message(STATUS "Looking for gcov.")
            find_program(CTEST_COVERAGE_COMMAND NAMES gcov)
        elseif(${compiler} STREQUAL "clang")
            message(STATUS "Looking for llvm-cov.")
            find_program(CTEST_COVERAGE_COMMAND NAMES llvm-cov)
            set(CTEST_COVERAGE_EXTRA_FLAGS "gcov")
        else()
            message(STATUS "Compiler does not support code coverage.")
        endif()

        if(NOT CTEST_COVERAGE_COMMAND)
            message(STATUS "Coverage command not found, disabling coverage.")
            set(WITH_COVERAGE false)
        else()
            message(STATUS "Found coverage command: (${CTEST_COVERAGE_COMMAND}).")
            set(cmake_args ${cmake_args} "-DWITH_PROFILING=On")
            set(CTEST_COVERAGE_EXTRA_FLAGS
                "${CTEST_COVERAGE_EXTRA_FLAGS} --preserve-paths")
            set(WITH_COVERAGE true)
        endif()
    else()
        message(STATUS "Coverage not enabled.")
    endif()
else()
    message(STATUS "Coverage not enabled.")
endif()

#
# Step: start the build
#
# Only this repository submits to the OreStudio CDash project. A fork runs
# the same scheduled workflows on its own code, and its results would sit
# beside main's as if they were main's. ORES_CDASH_NOSUBMIT=1 skips it too.
set(cdash_submit ON)
if("$ENV{ORES_CDASH_NOSUBMIT}" STREQUAL "1")
    set(cdash_submit OFF)
    message(STATUS "ORES_CDASH_NOSUBMIT=1: skipping CDash submission.")
elseif(DEFINED ENV{GITHUB_REPOSITORY}
        AND NOT "$ENV{GITHUB_REPOSITORY}" STREQUAL "OreStudio/OreStudio")
    set(cdash_submit OFF)
    message(STATUS "Repository $ENV{GITHUB_REPOSITORY} is not OreStudio/OreStudio: "
        "skipping CDash submission.")
endif()

ctest_start(${build_group})

# Read custom files. This must be called after ctest_start() but before other
# ctest_* commands, to ensure warning exceptions are applied.
ctest_read_custom_files(${CTEST_SOURCE_DIRECTORY})

#
# Memory Checks
#
set(USE_MEMCHECK OFF)
if(with_memcheck)
    # setup valgrind
    find_program(CTEST_MEMORYCHECK_COMMAND NAMES valgrind)
    if(NOT CTEST_MEMORYCHECK_COMMAND)
        message("valgrind not found, disabling it.")
    else()
        message("Found valgrind (${CTEST_MEMORYCHECK_COMMAND})...")
        set(USE_MEMCHECK ON)

        set(valgrind_options "--trace-children=yes")
        set(valgrind_options "${valgrind_options} --quiet")
        set(valgrind_options "${valgrind_options} --tool=memcheck")
        set(valgrind_options "${valgrind_options} --leak-check=full")
        set(valgrind_options "${valgrind_options} --show-reachable=yes")
        set(valgrind_options "${valgrind_options} --num-callers=50")
        set(valgrind_options "${valgrind_options} --demangle=yes")
        set(valgrind_options "${valgrind_options} --gen-suppressions=all")
        set(CTEST_MEMORYCHECK_COMMAND_OPTIONS ${valgrind_options})
        set(CTEST_MEMORYCHECK_SUPPRESSIONS_FILE
            "${CTEST_SOURCE_DIRECTORY}/build/valgrind/custom.supp")
    endif()
endif()

# Track if any step fails so we can still submit results to CDash before
# exiting with an error.
set(had_failures OFF)

#
# Step: Version control.
#
find_package(Git)
set(CTEST_UPDATE_COMMAND "${GIT_EXECUTABLE}")

# In CI, we do not actually want to run an update, just retrieve the current
# version. On PR builds the checkout is a detached HEAD merge ref so git has
# no tracking branch; ctest_update() returns non-zero in that situation even
# though nothing is wrong. Treat a non-zero result here as informational only.
set(CTEST_UPDATE_VERSION_ONLY ON)
ctest_update(RETURN_VALUE update_result)
if(NOT update_result EQUAL 0)
    message(WARNING "ctest_update returned ${update_result} "
        "(expected on detached-HEAD PR checkouts — not a build failure).")
endif()

# Setup the preset for configuration.
set(cmake_args ${cmake_args} "--preset ${preset}")

# Use dynamic libraries.
set(cmake_args ${cmake_args} "-DBUILD_SHARED_LIBS=ON")

if(USE_MEMCHECK)
    set(cmake_args ${cmake_args} "-DWITH_MEMCHECK=ON")
endif()

# warnings_as_errors=1 or 0 sets ORES_WARNINGS_AS_ERRORS; without it the
# project default applies.
if(DEFINED warnings_as_errors)
    if(warnings_as_errors)
        set(cmake_args ${cmake_args} "-DORES_WARNINGS_AS_ERRORS=ON")
    else()
        set(cmake_args ${cmake_args} "-DORES_WARNINGS_AS_ERRORS=OFF")
    endif()
endif()

# Hosted Linux Debug builds can exhaust disk while linking full DWARF into
# every executable and shared library. Opt in to lossless compression at link
# time, preserving compile/cache inputs, debug symbols and coverage data.
if(operative_system STREQUAL "linux" AND configuration STREQUAL "debug"
        AND DEFINED compress_debug_sections AND compress_debug_sections)
    foreach(link_type EXE SHARED MODULE)
        list(APPEND cmake_args
            "-DCMAKE_${link_type}_LINKER_FLAGS_DEBUG=-Wl,--compress-debug-sections=zlib")
    endforeach()
endif()

message(STATUS "CMake args: ${cmake_args}")
ctest_configure(OPTIONS "${cmake_args}" RETURN_VALUE configure_result)

# Every test carries its component as a label, and configure lists those
# components (see projects/CMakeLists.txt). Naming them as subprojects makes
# CDash group the test cases by component.
set(subprojects_file "${CTEST_BINARY_DIRECTORY}/cdash_subprojects.txt")
if(EXISTS "${subprojects_file}")
    file(STRINGS "${subprojects_file}" CTEST_LABELS_FOR_SUBPROJECTS)
    list(LENGTH CTEST_LABELS_FOR_SUBPROJECTS subproject_count)
    message(STATUS "CDash subprojects: ${subproject_count}")

    # CDash only groups by the subprojects a project declares. Declaring them
    # in a Project.xml with every submission keeps them in step with the
    # components, with no manual edit on CDash.
    set(project_xml "${CTEST_BINARY_DIRECTORY}/Project.xml")
    set(xml "<Project name=\"${CTEST_PROJECT_NAME}\">\n")
    foreach(subproject IN LISTS CTEST_LABELS_FOR_SUBPROJECTS)
        string(APPEND xml "  <SubProject name=\"${subproject}\"></SubProject>\n")
    endforeach()
    string(APPEND xml "</Project>\n")
    file(WRITE "${project_xml}" "${xml}")
    if(cdash_submit)
        ctest_submit(FILES "${project_xml}"
            RETRY_COUNT 2 RETRY_DELAY 30
            RETURN_VALUE project_submit_result)
        if(project_submit_result)
            message(WARNING "CDash did not take the subproject list "
                "(exit code: ${project_submit_result}).")
        endif()
    endif()
endif()

if(NOT configure_result EQUAL 0)
    message(WARNING "Failed to configure")
    set(had_failures ON)
endif()

#
# Step: build.
#
# Only attempt build if configuration succeeded.
set(build_result 0)
if(configure_result EQUAL 0)
    # A continuous run proves the tree builds and the suites pass, so it passes
    # package=0 and builds the default target without invoking cpack. The
    # package is the deliverable of the nightly and tag runs.
    set(want_package ON)
    if(DEFINED package)
        if(${package} EQUAL 0)
            set(want_package OFF)
        endif()
    endif()

    # A sanitizer build is a check, not a deliverable: nothing it produces is
    # installed anywhere, so it never packages.
    if(configuration STREQUAL "asan")
        set(want_package OFF)
    endif()

    # On Windows Debug the static ores.trading.core.lib exceeds the WiX v3
    # 2 GB single-file limit and cpack has no chance of succeeding. Release
    # is the only Windows deliverable, so on Debug build the default target
    # (everything + tests) without invoking the package step.
    #
    # On macOS Debug, CPACK_STRIP_FILES is set unconditionally and Xcode 16.x
    # strip aborts when LC_DYLD_EXPORTS_TRIE grows after pruning. Debug DMGs
    # are not useful artifacts, so skip packaging the same way we do on Windows.
    if(NOT want_package)
        set(CTEST_BUILD_TARGET "all")
    elseif((operative_system STREQUAL "windows" OR operative_system STREQUAL "macos")
            AND configuration STREQUAL "debug")
        set(CTEST_BUILD_TARGET "all")
    else()
        set(CTEST_BUILD_TARGET "package")
    endif()
    ctest_build(PARALLEL_LEVEL ${nproc} RETURN_VALUE build_result)
    if(NOT build_result EQUAL 0)
        message(WARNING "Build failed with error code: ${build_result}")
        set(had_failures ON)
    endif()
endif()

#
# Step: submit the configure and build.
#
# The final submit below is the only other one, and a job that runs out of
# time before it reaches CDash with nothing at all. The memcheck run is the one
# that does: a suite that hangs under valgrind can hold the step until the job
# limit. Sending these parts now keeps the build on CDash whatever the tests do.
# Two quick retries: the tests wait on this, and the final submit retries in full.
if(cdash_submit)
    ctest_submit(PARTS Start Configure Build
        RETRY_COUNT 2 RETRY_DELAY 30
        RETURN_VALUE early_submit_result)
endif()
if(early_submit_result)
    message(WARNING "CDash submission of the build failed "
        "(exit code: ${early_submit_result}).")
endif()

#
# Step: test.
#
# If memcheck is enabled, run tests with valgrind, otherwise, run them normally.
# Only run tests if the build succeeded.
if(configure_result EQUAL 0 AND build_result EQUAL 0)
    if(USE_MEMCHECK)
        # The ores.web suites are labelled 'web' and run under Node, which
        # valgrind cannot check and would abort on; the memcheck run skips them.
        ctest_memcheck(PARALLEL_LEVEL ${nproc} EXCLUDE_LABEL web RETURN_VALUE test_result)
    else()
        ctest_test(PARALLEL_LEVEL ${nproc} RETURN_VALUE test_result)
    endif()

    # Every leg splits: CDash shows one entry per ctest test, and each suite is
    # one test, so a failed suite names no case. The suites already write their
    # Catch2 results, so the script turns each suite's entry in Test.xml into
    # one entry per case before the submit, whatever the run wrapped them in.
    # The suites still run as one process each. Without Python the suite
    # entries are submitted.
    #
    # A memcheck entry carries valgrind's own verdict on the suite, and the
    # cases carry Catch2's: one case failing under valgrind reports as that
    # case, while a suite whose cases all pass and whose valgrind log does not
    # stays one entry, because its cases cannot account for it.
    #
    # One Test.xml with every case is tens of megabytes, and CDash drops it
    # while processing it. The script therefore also writes one file per
    # subproject, in parts of bounded case count, and the final submit sends
    # those instead: a part CDash drops then costs that many cases and not a
    # whole component's worth.
    find_program(ores_python NAMES python3 python)
    file(STRINGS "${CTEST_BINARY_DIRECTORY}/Testing/TAG" testing_tag LIMIT_COUNT 1)
    set(test_xml "${CTEST_BINARY_DIRECTORY}/Testing/${testing_tag}/Test.xml")
    set(split_dir "${CTEST_BINARY_DIRECTORY}/Testing/${testing_tag}/subprojects")
    if(ores_python AND EXISTS "${test_xml}")
        file(REMOVE_RECURSE "${split_dir}")
        execute_process(
            COMMAND ${ores_python}
                "${CTEST_SOURCE_DIRECTORY}/build/scripts/expand_catch2_cases.py"
                "${test_xml}" --split "${split_dir}"
            RESULT_VARIABLE expand_result)
        if(NOT expand_result EQUAL 0)
            message(WARNING "Could not expand the Catch2 cases in ${test_xml} "
                "(exit code: ${expand_result}); CDash shows one entry per suite.")
        elseif(EXISTS "${split_dir}/files.txt")
            file(STRINGS "${split_dir}/files.txt" subproject_test_files)
        endif()
    else()
        message(WARNING "No Python or no ${test_xml}; CDash shows one entry per suite.")
    endif()
    if(NOT test_result EQUAL 0)
        message(WARNING "Tests failed with error code: ${test_result}")
        set(had_failures ON)
    endif()
endif()

#
# Step: code coverage
#
# CAPTURE_CMAKE_ERROR prevents gcov/llvm-cov "no such file" errors on
# vcpkg headers from propagating to ctest's exit code (which would
# otherwise produce a spurious exit 255 even when all tests pass).
if(WITH_COVERAGE AND configure_result EQUAL 0 AND build_result EQUAL 0)
    ctest_coverage(QUIET CAPTURE_CMAKE_ERROR coverage_error)
    if(coverage_error)
        message(WARNING "Coverage collection encountered errors "
            "(code: ${coverage_error}). Results may be incomplete.")
    endif()
endif()

#
# Step: attach Notes
#
# When building a pull request, write the PR URL (and commit) to a notes
# file so the CDash build entry links straight back to the PR. The build
# name is unchanged. Must be set before ctest_submit so the Notes part is
# included.
if(NOT "$ENV{ORES_PR_URL}" STREQUAL "")
    set(notes_file "${CTEST_BINARY_DIRECTORY}/cdash_notes.txt")
    file(WRITE "${notes_file}"
        "Pull request: $ENV{ORES_PR_URL}\n"
        "Commit: $ENV{ORES_BUILD_COMMIT}\n")
    set(CTEST_NOTES_FILES "${notes_file}")
    message(STATUS "CDash notes: PR $ENV{ORES_PR_URL}")
endif()

#
# Step: submit build results
#
# Always attempt to submit results to CDash, even if there were failures.
# Capture the return value so that CDash being unreachable does not fail CI.
if(cdash_submit)
    if(subproject_test_files)
        foreach(test_file IN LISTS subproject_test_files)
            ctest_submit(FILES "${test_file}"
                RETRY_COUNT ${retry_count} RETRY_DELAY ${retry_delay}
                RETURN_VALUE file_submit_result)
            if(file_submit_result)
                get_filename_component(test_file_name "${test_file}" NAME)
                message(WARNING "CDash did not take ${test_file_name} "
                    "(exit code: ${file_submit_result}).")
                set(submit_result ${file_submit_result})
            endif()
        endforeach()
        ctest_submit(PARTS Update Coverage MemCheck Notes ExtraFiles Upload Done
            RETRY_COUNT ${retry_count} RETRY_DELAY ${retry_delay}
            RETURN_VALUE parts_submit_result)
        if(parts_submit_result)
            set(submit_result ${parts_submit_result})
        endif()
    else()
        ctest_submit(RETRY_COUNT ${retry_count} RETRY_DELAY ${retry_delay}
            RETURN_VALUE submit_result)
    endif()
endif()
if(submit_result)
    message(WARNING "CDash submission failed (exit code: ${submit_result}). "
        "Build and test results are unaffected.")
endif()

#
# Exit with error if any step failed
#
if(had_failures)
    message(FATAL_ERROR "Build completed with failures. Results submitted to CDash.")
endif()
