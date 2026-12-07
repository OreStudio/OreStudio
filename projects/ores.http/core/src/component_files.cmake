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
    "routes/assistant_routes.cpp"
    "routes/bundle_manifest.cpp"
    "routes/change_reason_routes.cpp"
    "routes/change_routes.cpp"
    "routes/history_routes.cpp"
    "routes/ore_value_set_tables.cpp"
    "routes/ore_value_sets.cpp"
    "routes/site_routes.cpp"
    "routes/storage_entry_source.cpp"
    "routes/storage_file_source.cpp"
    "routes/storage_routes.cpp"
    "routes/storage_upload_sink.cpp"
    "routes/variability_routes.cpp"
    "routes/web_bundle_routes.cpp"
    "site/site_configuration.cpp"
    "stream/change_coalescer.cpp"
    "stream/change_feed.cpp"
    "stream/change_pump.cpp"
    "stream/change_ticker.cpp"
)

# The headers are listed for the install and IDE targets.
set(HEADERS
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.http.core/export.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.http.core/ores.http.core.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.http.core/routes/assistant_routes.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.http.core/routes/bundle_manifest.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.http.core/routes/change_reason_routes.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.http.core/routes/change_routes.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.http.core/routes/history_routes.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.http.core/routes/ore_value_set_tables.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.http.core/routes/ore_value_sets.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.http.core/routes/site_routes.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.http.core/routes/storage_entry_source.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.http.core/routes/storage_file_source.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.http.core/routes/storage_routes.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.http.core/routes/storage_upload_sink.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.http.core/routes/variability_routes.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.http.core/routes/web_bundle_routes.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.http.core/site/site_configuration.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.http.core/stream/change_coalescer.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.http.core/stream/change_feed.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.http.core/stream/change_hub.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.http.core/stream/change_pump.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.http.core/stream/change_ticker.hpp"
)
