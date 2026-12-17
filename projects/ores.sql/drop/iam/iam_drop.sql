/* -*- sql-product: postgres; tab-width: 4; indent-tabs-mode: nil -*-
 *
 * Copyright (C) 2025 Marco Craveiro <marco.craveiro@gmail.com>
 *
 * This program is free software; you can redistribute it and/or modify it under
 * the terms of the GNU General Public License as published by the Free Software
 * Foundation; either version 3 of the License, or (at your option) any later
 * version.
 *
 * This program is distributed in the hope that it will be useful, but WITHOUT
 * ANY WARRANTY; without even the implied warranty of MERCHANTABILITY or FITNESS
 * FOR A PARTICULAR PURPOSE. See the GNU General Public License for more
 * details.
 *
 * You should have received a copy of the GNU General Public License along with
 * this program; if not, write to the Free Software Foundation, Inc., 51
 * Franklin Street, Fifth Floor, Boston, MA 02110-1301, USA.
 *
 */

-- Tenant lifecycle (dropped first - depends on all tables)
\ir ./iam_system_provisioner_drop.sql
\ir ./iam_tenant_deprovisioner_drop.sql
\ir ./iam_tenant_reset_drop.sql
\ir ./iam_tenant_bootstrap_reset_drop.sql
\ir ./iam_tenant_activate_drop.sql
\ir ./iam_tenant_purger_drop.sql
\ir ./iam_tenant_terminator_drop.sql
\ir ./iam_system_reset_drop.sql
\ir ./iam_tenant_provisioner_drop.sql

-- Sign-up requests (dropped before the accounts they name)
\ir ./iam_account_signup_requests_notify_trigger_drop.sql
\ir ./iam_account_signup_requests_drop.sql

-- Account-party association (dropped before accounts and RBAC)
\ir ./iam_role_grant_request_functions_drop.sql
\ir ./iam_role_grant_request_roles_notify_trigger_drop.sql
\ir ./iam_role_grant_request_role_drop.sql
\ir ./iam_role_grant_requests_notify_trigger_drop.sql
\ir ./iam_role_grant_requests_drop.sql
\ir ./iam_service_account_credential_set_drop.sql
\ir ./iam_account_party_functions_drop.sql
\ir ./iam_account_parties_notify_trigger_drop.sql
\ir ./iam_account_party_drop.sql

-- Run grants (dropped before the accounts and roles they reference)
\ir ./iam_agent_keys_notify_trigger_drop.sql
\ir ./iam_agent_keys_drop.sql
\ir ./iam_agent_grants_notify_trigger_drop.sql
\ir ./iam_agent_grants_drop.sql
\ir ./iam_run_grants_notify_trigger_drop.sql
\ir ./iam_run_grants_drop.sql

-- RBAC
\ir ./iam_member_role_drop.sql
\ir ./iam_rbac_functions_drop.sql
\ir ./iam_account_roles_notify_trigger_drop.sql
\ir ./iam_account_role_drop.sql
\ir ./iam_role_permissions_notify_trigger_drop.sql
\ir ./iam_role_permission_drop.sql
\ir ./iam_role_product_types_notify_trigger_drop.sql
\ir ./iam_role_product_types_drop.sql
\ir ./iam_roles_notify_trigger_drop.sql
\ir ./iam_roles_drop.sql
\ir ./iam_permissions_notify_trigger_drop.sql
\ir ./iam_permissions_drop.sql

-- Sessions and login
\ir ./iam_auth_events_drop.sql
\ir ./iam_assistant_turns_drop.sql
\ir ./iam_assistant_conversations_drop.sql
\ir ./iam_agent_held_writes_drop.sql
\ir ./iam_agent_calls_drop.sql
\ir ./iam_agent_token_issues_drop.sql
\ir ./iam_run_token_issues_drop.sql
\ir ./iam_session_samples_drop.sql
\ir ./iam_session_stats_drop.sql
\ir ./iam_sessions_notify_trigger_drop.sql
\ir ./iam_sessions_drop.sql
\ir ./iam_login_info_notify_trigger_drop.sql
\ir ./iam_login_info_drop.sql

-- Identity links and the providers they sign in through (dropped before the
-- accounts and the providers they reference)
\ir ./iam_external_identities_notify_trigger_drop.sql
\ir ./iam_external_identities_drop.sql
\ir ./iam_identity_providers_notify_trigger_drop.sql
\ir ./iam_identity_providers_drop.sql

-- Accounts
\ir ./iam_account_contact_informations_notify_trigger_drop.sql
\ir ./iam_account_contact_informations_drop.sql
\ir ./iam_account_credentials_notify_trigger_drop.sql
\ir ./iam_account_credentials_drop.sql
\ir ./iam_accounts_notify_trigger_drop.sql
\ir ./iam_accounts_drop.sql
\ir ./iam_account_types_notify_trigger_drop.sql
\ir ./iam_account_types_drop.sql
\ir ./iam_account_statuses_notify_trigger_drop.sql
\ir ./iam_account_statuses_drop.sql

-- Seed profiles (children first - they depend on the profile)
\ir ./iam_seed_profile_steps_notify_trigger_drop.sql
\ir ./iam_seed_profile_steps_drop.sql
\ir ./iam_seed_profile_parameters_notify_trigger_drop.sql
\ir ./iam_seed_profile_parameters_drop.sql
\ir ./iam_seed_profiles_notify_trigger_drop.sql
\ir ./iam_seed_profiles_drop.sql

-- Population functions
\ir ./iam_population_functions_drop.sql

-- Tenant infrastructure (dropped last - other tables depend on tenants)
\ir ./iam_tenants_notify_trigger_drop.sql
\ir ./iam_tenants_drop.sql
\ir ./iam_tenant_functions_drop.sql
\ir ./iam_session_functions_drop.sql
\ir ./iam_tenant_statuses_notify_trigger_drop.sql
\ir ./iam_tenant_statuses_drop.sql
\ir ./iam_tenant_types_notify_trigger_drop.sql
\ir ./iam_tenant_types_drop.sql
