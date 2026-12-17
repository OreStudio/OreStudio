/* -*- sql-product: postgres; tab-width: 4; indent-tabs-mode: nil -*-
 *
 * Copyright (C) 2026 Marco Craveiro <marco.craveiro@gmail.com>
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

-- =============================================================================
-- Drop Row-Level Security Policies for IAM Tables
-- =============================================================================
-- Must be dropped before the corresponding tables are dropped.

-- Account Contact Informations
drop policy if exists account_contact_informations_tenant_isolation_policy on "ores_iam_account_contact_informations_tbl";

-- Account Parties
drop policy if exists account_parties_tenant_isolation_policy on "ores_iam_account_parties_tbl";
drop policy if exists role_grant_request_roles_tenant_isolation_policy on "ores_iam_role_grant_request_roles_tbl";
drop policy if exists auth_events_tenant_isolation_policy on "ores_iam_auth_events_tbl";
drop policy if exists run_token_issues_tenant_isolation_policy on "ores_iam_run_token_issues_tbl";
drop policy if exists agent_token_issues_tenant_isolation_policy on "ores_iam_agent_token_issues_tbl";
drop policy if exists agent_calls_tenant_isolation_policy on "ores_iam_agent_calls_tbl";
drop policy if exists agent_held_writes_tenant_isolation_policy on "ores_iam_agent_held_writes_tbl";
drop policy if exists assistant_conversations_tenant_isolation_policy on "ores_iam_assistant_conversations_tbl";
drop policy if exists assistant_turns_tenant_isolation_policy on "ores_iam_assistant_turns_tbl";

-- Tenants
drop policy if exists tenants_write_policy on "ores_iam_tenants_tbl";
drop policy if exists tenants_read_policy on "ores_iam_tenants_tbl";

-- Login Info
drop policy if exists login_info_tenant_isolation_policy on "ores_iam_login_info_tbl";

-- Sessions
drop policy if exists sessions_tenant_isolation_policy on "ores_iam_sessions_tbl";

-- Role Permissions
drop policy if exists role_permissions_tenant_isolation_policy on "ores_iam_role_permissions_tbl";

-- Account Roles
drop policy if exists account_roles_tenant_isolation_policy on "ores_iam_account_roles_tbl";

-- Permissions
drop policy if exists permissions_tenant_isolation_policy on "ores_iam_permissions_tbl";

-- Roles
drop policy if exists roles_tenant_isolation_policy on "ores_iam_roles_tbl";

-- Accounts
drop policy if exists accounts_tenant_isolation_policy on "ores_iam_accounts_tbl";

-- Seed profiles and their parts
drop policy if exists seed_profile_select_policy on "ores_iam_seed_profiles_tbl";
drop policy if exists seed_profile_insert_policy on "ores_iam_seed_profiles_tbl";
drop policy if exists seed_profile_update_policy on "ores_iam_seed_profiles_tbl";
drop policy if exists seed_profile_delete_policy on "ores_iam_seed_profiles_tbl";
drop policy if exists seed_profile_step_select_policy on "ores_iam_seed_profile_steps_tbl";
drop policy if exists seed_profile_step_insert_policy on "ores_iam_seed_profile_steps_tbl";
drop policy if exists seed_profile_step_update_policy on "ores_iam_seed_profile_steps_tbl";
drop policy if exists seed_profile_step_delete_policy on "ores_iam_seed_profile_steps_tbl";
drop policy if exists seed_profile_parameter_select_policy on "ores_iam_seed_profile_parameters_tbl";
drop policy if exists seed_profile_parameter_insert_policy on "ores_iam_seed_profile_parameters_tbl";
drop policy if exists seed_profile_parameter_update_policy on "ores_iam_seed_profile_parameters_tbl";
drop policy if exists seed_profile_parameter_delete_policy on "ores_iam_seed_profile_parameters_tbl";
