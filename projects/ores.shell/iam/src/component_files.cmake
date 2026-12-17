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
    "app/commands/iam/account_commands.cpp"
    "app/commands/iam/account_contact_information_commands.cpp"
    "app/commands/iam/account_credential_commands.cpp"
    "app/commands/iam/account_operations_operations_commands.cpp"
    "app/commands/iam/account_party_commands.cpp"
    "app/commands/iam/account_role_commands.cpp"
    "app/commands/iam/account_signup_request_commands.cpp"
    "app/commands/iam/account_status_commands.cpp"
    "app/commands/iam/account_type_commands.cpp"
    "app/commands/iam/agent_grant_commands.cpp"
    "app/commands/iam/agent_key_commands.cpp"
    "app/commands/iam/auth_event_operations_operations_commands.cpp"
    "app/commands/iam/authorization_operations_commands.cpp"
    "app/commands/iam/bootstrap_operations_commands.cpp"
    "app/commands/iam/external_identity_commands.cpp"
    "app/commands/iam/geo_operations_operations_commands.cpp"
    "app/commands/iam/identity_provider_commands.cpp"
    "app/commands/iam/login_info_commands.cpp"
    "app/commands/iam/permission_commands.cpp"
    "app/commands/iam/registration_policy_operations_commands.cpp"
    "app/commands/iam/reset_operations_commands.cpp"
    "app/commands/iam/role_commands.cpp"
    "app/commands/iam/role_grant_request_commands.cpp"
    "app/commands/iam/role_grant_request_role_commands.cpp"
    "app/commands/iam/role_permission_commands.cpp"
    "app/commands/iam/role_product_type_commands.cpp"
    "app/commands/iam/role_request_operations_operations_commands.cpp"
    "app/commands/iam/run_grant_commands.cpp"
    "app/commands/iam/seed_profile_commands.cpp"
    "app/commands/iam/seed_profile_parameter_commands.cpp"
    "app/commands/iam/seed_profile_step_commands.cpp"
    "app/commands/iam/session_commands.cpp"
    "app/commands/iam/session_operations_operations_commands.cpp"
    "app/commands/iam/session_samples_operations_commands.cpp"
    "app/commands/iam/session_statistics_operations_operations_commands.cpp"
    "app/commands/iam/signup_operations_commands.cpp"
    "app/commands/iam/tenant_commands.cpp"
    "app/commands/iam/tenant_status_commands.cpp"
    "app/commands/iam/tenant_type_commands.cpp"
)

# The headers are listed for the install and IDE targets.
set(HEADERS
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.shell/app/commands/iam/account_commands.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.shell/app/commands/iam/account_contact_information_commands.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.shell/app/commands/iam/account_credential_commands.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.shell/app/commands/iam/account_operations_operations_commands.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.shell/app/commands/iam/account_party_commands.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.shell/app/commands/iam/account_role_commands.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.shell/app/commands/iam/account_signup_request_commands.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.shell/app/commands/iam/account_status_commands.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.shell/app/commands/iam/account_type_commands.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.shell/app/commands/iam/agent_grant_commands.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.shell/app/commands/iam/agent_key_commands.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.shell/app/commands/iam/auth_event_operations_operations_commands.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.shell/app/commands/iam/authorization_operations_commands.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.shell/app/commands/iam/bootstrap_operations_commands.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.shell/app/commands/iam/external_identity_commands.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.shell/app/commands/iam/geo_operations_operations_commands.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.shell/app/commands/iam/identity_provider_commands.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.shell/app/commands/iam/login_info_commands.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.shell/app/commands/iam/permission_commands.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.shell/app/commands/iam/registration_policy_operations_commands.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.shell/app/commands/iam/reset_operations_commands.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.shell/app/commands/iam/role_commands.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.shell/app/commands/iam/role_grant_request_commands.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.shell/app/commands/iam/role_grant_request_role_commands.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.shell/app/commands/iam/role_permission_commands.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.shell/app/commands/iam/role_product_type_commands.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.shell/app/commands/iam/role_request_operations_operations_commands.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.shell/app/commands/iam/run_grant_commands.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.shell/app/commands/iam/seed_profile_commands.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.shell/app/commands/iam/seed_profile_parameter_commands.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.shell/app/commands/iam/seed_profile_step_commands.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.shell/app/commands/iam/session_commands.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.shell/app/commands/iam/session_operations_operations_commands.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.shell/app/commands/iam/session_samples_operations_commands.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.shell/app/commands/iam/session_statistics_operations_operations_commands.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.shell/app/commands/iam/signup_operations_commands.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.shell/app/commands/iam/tenant_commands.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.shell/app/commands/iam/tenant_status_commands.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.shell/app/commands/iam/tenant_type_commands.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.shell/ores.shell.iam.hpp"
)
