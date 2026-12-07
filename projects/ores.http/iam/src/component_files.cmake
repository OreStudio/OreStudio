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
    "routes/iam/access_read_routes.cpp"
    "routes/iam/account_contact_information_routes.cpp"
    "routes/iam/account_credential_routes.cpp"
    "routes/iam/account_door_routes.cpp"
    "routes/iam/account_operations_routes.cpp"
    "routes/iam/account_routes.cpp"
    "routes/iam/account_screen_routes.cpp"
    "routes/iam/account_view.cpp"
    "routes/iam/agent_grant_operations_routes.cpp"
    "routes/iam/agent_key_exchange.cpp"
    "routes/iam/audit_routes.cpp"
    "routes/iam/auth_event_operations_routes.cpp"
    "routes/iam/auth_session_routes.cpp"
    "routes/iam/authorization_routes.cpp"
    "routes/iam/bootstrap_routes.cpp"
    "routes/iam/bootstrap_screen_routes.cpp"
    "routes/iam/browser_session.cpp"
    "routes/iam/browser_session_routes.cpp"
    "routes/iam/deployment_access.cpp"
    "routes/iam/external_sign_in_routes.cpp"
    "routes/iam/geo_operations_routes.cpp"
    "routes/iam/iam_routes.cpp"
    "routes/iam/login_info_routes.cpp"
    "routes/iam/login_routes.cpp"
    "routes/iam/oauth_authorization_routes.cpp"
    "routes/iam/oauth_authorizations.cpp"
    "routes/iam/oauth_client_registry.cpp"
    "routes/iam/oauth_token_routes.cpp"
    "routes/iam/pending_sign_in.cpp"
    "routes/iam/permission_routes.cpp"
    "routes/iam/profile_routes.cpp"
    "routes/iam/provisioning_routes.cpp"
    "routes/iam/role_routes.cpp"
    "routes/iam/role_write_routes.cpp"
    "routes/iam/seed_profile_routes.cpp"
    "routes/iam/session_operations_routes.cpp"
    "routes/iam/session_renewal.cpp"
    "routes/iam/session_routes.cpp"
    "routes/iam/session_statistics_operations_routes.cpp"
    "routes/iam/sign_in_routes.cpp"
    "routes/iam/signup_routes.cpp"
    "routes/iam/tenancy_catalogue_routes.cpp"
    "routes/iam/tenant_inside_routes.cpp"
    "routes/iam/tenant_parties.cpp"
    "routes/iam/tenant_roster_routes.cpp"
    "routes/iam/tenant_routes.cpp"
    "routes/iam/tenant_status_routes.cpp"
    "routes/iam/tenant_type_routes.cpp"
)

# The headers are listed for the install and IDE targets.
set(HEADERS
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.http/ores.http.iam.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.http/routes/iam/access_read_routes.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.http/routes/iam/access_screen_shapes.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.http/routes/iam/account_contact_information_routes.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.http/routes/iam/account_credential_routes.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.http/routes/iam/account_door_routes.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.http/routes/iam/account_operations_routes.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.http/routes/iam/account_routes.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.http/routes/iam/account_screen_routes.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.http/routes/iam/account_view.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.http/routes/iam/agent_grant_operations_routes.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.http/routes/iam/agent_key_exchange.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.http/routes/iam/audit_routes.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.http/routes/iam/auth_event_operations_routes.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.http/routes/iam/auth_session_routes.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.http/routes/iam/authorization_routes.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.http/routes/iam/bootstrap_routes.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.http/routes/iam/bootstrap_screen_routes.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.http/routes/iam/browser_session.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.http/routes/iam/browser_session_routes.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.http/routes/iam/deployment_access.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.http/routes/iam/external_sign_in_routes.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.http/routes/iam/geo_operations_routes.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.http/routes/iam/iam_routes.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.http/routes/iam/login_info_routes.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.http/routes/iam/login_routes.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.http/routes/iam/oauth_authorization_routes.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.http/routes/iam/oauth_authorizations.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.http/routes/iam/oauth_client_registry.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.http/routes/iam/oauth_token_routes.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.http/routes/iam/pending_sign_in.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.http/routes/iam/permission_routes.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.http/routes/iam/profile_routes.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.http/routes/iam/provisioning_routes.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.http/routes/iam/role_routes.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.http/routes/iam/role_write_routes.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.http/routes/iam/seed_profile_routes.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.http/routes/iam/session_operations_routes.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.http/routes/iam/session_renewal.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.http/routes/iam/session_routes.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.http/routes/iam/session_statistics_operations_routes.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.http/routes/iam/sign_in_routes.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.http/routes/iam/signup_routes.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.http/routes/iam/tenancy_catalogue_routes.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.http/routes/iam/tenancy_screen_shapes.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.http/routes/iam/tenant_inside_routes.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.http/routes/iam/tenant_parties.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.http/routes/iam/tenant_roster_routes.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.http/routes/iam/tenant_routes.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.http/routes/iam/tenant_status_routes.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.http/routes/iam/tenant_type_routes.hpp"
)
