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
    "app/application.cpp"
    "app/host.cpp"
    "config/options.cpp"
    "config/parser.cpp"
    "main.cpp"
    "messaging/account_contact_information_event_registrar.cpp"
    "messaging/account_credential_event_registrar.cpp"
    "messaging/account_event_registrar.cpp"
    "messaging/account_party_event_registrar.cpp"
    "messaging/account_role_event_registrar.cpp"
    "messaging/account_signup_request_event_registrar.cpp"
    "messaging/account_status_event_registrar.cpp"
    "messaging/account_type_event_registrar.cpp"
    "messaging/agent_grant_event_registrar.cpp"
    "messaging/agent_key_event_registrar.cpp"
    "messaging/event_registrar.cpp"
    "messaging/external_identity_event_registrar.cpp"
    "messaging/identity_provider_event_registrar.cpp"
    "messaging/login_info_event_registrar.cpp"
    "messaging/permission_event_registrar.cpp"
    "messaging/role_event_registrar.cpp"
    "messaging/role_grant_request_event_registrar.cpp"
    "messaging/role_grant_request_role_event_registrar.cpp"
    "messaging/role_permission_event_registrar.cpp"
    "messaging/role_product_type_event_registrar.cpp"
    "messaging/run_grant_event_registrar.cpp"
    "messaging/seed_profile_event_registrar.cpp"
    "messaging/seed_profile_parameter_event_registrar.cpp"
    "messaging/seed_profile_step_event_registrar.cpp"
    "messaging/session_event_registrar.cpp"
    "messaging/tenant_event_registrar.cpp"
    "messaging/tenant_status_event_registrar.cpp"
    "messaging/tenant_type_event_registrar.cpp"
)

# The headers are listed for the install and IDE targets.
set(HEADERS
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.iam.service/app/application.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.iam.service/app/application_exception.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.iam.service/app/host.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.iam.service/config/options.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.iam.service/config/parser.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.iam.service/config/parser_exception.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.iam.service/export.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.iam.service/messaging/account_contact_information_event_registrar.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.iam.service/messaging/account_credential_event_registrar.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.iam.service/messaging/account_event_registrar.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.iam.service/messaging/account_party_event_registrar.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.iam.service/messaging/account_role_event_registrar.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.iam.service/messaging/account_signup_request_event_registrar.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.iam.service/messaging/account_status_event_registrar.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.iam.service/messaging/account_type_event_registrar.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.iam.service/messaging/agent_grant_event_registrar.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.iam.service/messaging/agent_key_event_registrar.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.iam.service/messaging/event_registrar.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.iam.service/messaging/external_identity_event_registrar.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.iam.service/messaging/identity_provider_event_registrar.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.iam.service/messaging/login_info_event_registrar.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.iam.service/messaging/permission_event_registrar.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.iam.service/messaging/role_event_registrar.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.iam.service/messaging/role_grant_request_event_registrar.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.iam.service/messaging/role_grant_request_role_event_registrar.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.iam.service/messaging/role_permission_event_registrar.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.iam.service/messaging/role_product_type_event_registrar.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.iam.service/messaging/run_grant_event_registrar.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.iam.service/messaging/seed_profile_event_registrar.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.iam.service/messaging/seed_profile_parameter_event_registrar.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.iam.service/messaging/seed_profile_step_event_registrar.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.iam.service/messaging/session_event_registrar.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.iam.service/messaging/tenant_event_registrar.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.iam.service/messaging/tenant_status_event_registrar.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.iam.service/messaging/tenant_type_event_registrar.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.iam.service/ores.iam.service.hpp"
)
