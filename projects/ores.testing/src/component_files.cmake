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
    "database_helper.cpp"
    "database_lifecycle_listener.cpp"
    "logging_listener.cpp"
    "make_generation_context.cpp"
    "project_root.cpp"
    "publish_helper.cpp"
    "test_database_manager.cpp"
    "test_timeout_listener.cpp"
)

# The headers are listed for the install and IDE targets.
set(HEADERS
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.testing/calendar_names_seed.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.testing/conventions_rows.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.testing/database_helper.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.testing/database_lifecycle_listener.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.testing/export.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.testing/fx_vol_surface_fixture.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.testing/handler_test_support.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.testing/logging_listener.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.testing/make_generation_context.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.testing/mock_http_endpoint.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.testing/mock_oidc_provider.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.testing/nats_options_helper.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.testing/ore_parameter_fixture.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.testing/ores.testing.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.testing/party_fixture.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.testing/project_root.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.testing/publish_helper.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.testing/run_coroutine_test.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.testing/running_under_valgrind.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.testing/scoped_database_helper.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.testing/scoped_environment_override.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.testing/series_classification_rule_seed.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.testing/sql_values_rows.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.testing/stamp_audit.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.testing/test_database_manager.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.testing/test_files.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.testing/test_timeout_listener.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.testing/two_parties.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.testing/uuid_of.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.testing/wire_roundtrip.hpp"
)
