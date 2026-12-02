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
    "credentials/credential_store.cpp"
    "environment/environment.cpp"
    "environment/real_environment_provider.cpp"
    "filesystem/file.cpp"
    "filesystem/scoped_temp_paths.cpp"
    "net/network_info.cpp"
    "numeric/floating_point.cpp"
    "process/executable.cpp"
    "process/memory.cpp"
    "process/pid.cpp"
    "system/system_info.cpp"
    "time/datetime.cpp"
    "time/relative_time_formatter.cpp"
    "time/time_of_day.cpp"
    "time/time_utils.cpp"
    "time/zone_offset.cpp"
)

# The headers are listed for the install and IDE targets.
set(HEADERS
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.platform/concurrency/atomic_shared_ptr.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.platform/concurrency/backoff.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.platform/concurrency/ores.platform.concurrency.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.platform/concurrency/stoppable_thread.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.platform/credentials/credential_store.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.platform/environment/environment.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.platform/environment/environment_provider.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.platform/environment/fake_environment_provider.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.platform/environment/ores.platform.environment.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.platform/environment/real_environment_provider.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.platform/export.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.platform/filesystem/file.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.platform/filesystem/file_not_found.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.platform/filesystem/filesystem.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.platform/filesystem/io_error.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.platform/filesystem/ores.platform.filesystem.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.platform/filesystem/scoped_temp_directory.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.platform/filesystem/scoped_temp_file.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.platform/net/network_info.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.platform/net/ores.platform.net.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.platform/numeric/floating_point.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.platform/numeric/ores.platform.numeric.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.platform/ores.platform.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.platform/process/executable.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.platform/process/memory.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.platform/process/pid.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.platform/process/signals.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.platform/system/system_info.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.platform/time/datetime.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.platform/time/ores.platform.time.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.platform/time/relative_time_formatter.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.platform/time/time_of_day.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.platform/time/time_utils.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.platform/time/zone_offset.hpp"
)
