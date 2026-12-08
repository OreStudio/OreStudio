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

-- Tenant infrastructure (must be first - other tables depend on tenants)
\ir ./iam_tenant_types_create.sql
\ir ./iam_tenant_types_notify_trigger_create.sql
\ir ./iam_tenant_statuses_create.sql
\ir ./iam_tenant_statuses_notify_trigger_create.sql
\ir ./iam_tenant_functions_create.sql
\ir ./iam_tenants_create.sql
\ir ./iam_tenants_notify_trigger_create.sql

-- Account types (must come before accounts)
\ir ./iam_account_types_create.sql
\ir ./iam_account_types_notify_trigger_create.sql

-- Account statuses (must come before accounts)
\ir ./iam_account_statuses_create.sql
\ir ./iam_account_statuses_notify_trigger_create.sql

-- Accounts
\ir ./iam_accounts_create.sql
\ir ./iam_accounts_notify_trigger_create.sql

-- Account credentials (the secret an account proves; depends on accounts)
\ir ./iam_account_credentials_create.sql
\ir ./iam_account_credentials_notify_trigger_create.sql

\ir ./iam_login_info_create.sql
\ir ./iam_login_info_notify_trigger_create.sql

-- Account contact information (an account's real name; depends on accounts)
\ir ./iam_account_contact_informations_create.sql
\ir ./iam_account_contact_informations_notify_trigger_create.sql

-- Identity providers, and the links that sign a person in through them. The
-- link names an account and a provider, so it comes after the accounts.
\ir ./iam_identity_providers_create.sql
\ir ./iam_identity_providers_notify_trigger_create.sql
\ir ./iam_external_identities_create.sql
\ir ./iam_external_identities_notify_trigger_create.sql

-- Seed profiles (system-owned registered data; the step and parameter
-- children depend on the profile)
\ir ./iam_seed_profiles_create.sql
\ir ./iam_seed_profiles_notify_trigger_create.sql
\ir ./iam_seed_profile_steps_create.sql
\ir ./iam_seed_profile_steps_notify_trigger_create.sql
\ir ./iam_seed_profile_parameters_create.sql
\ir ./iam_seed_profile_parameters_notify_trigger_create.sql

-- Sessions
\ir ./iam_sessions_create.sql
\ir ./iam_sessions_notify_trigger_create.sql
\ir ./iam_session_stats_create.sql
\ir ./iam_session_samples_create.sql
\ir ./iam_auth_events_create.sql

-- RBAC
\ir ./iam_permissions_create.sql
\ir ./iam_permissions_notify_trigger_create.sql
\ir ./iam_roles_create.sql
\ir ./iam_roles_notify_trigger_create.sql
\ir ./iam_role_permission_create.sql
\ir ./iam_role_permissions_notify_trigger_create.sql
\ir ./iam_role_product_type_create.sql
\ir ./iam_role_product_types_notify_trigger_create.sql
\ir ./iam_account_role_create.sql
\ir ./iam_account_roles_notify_trigger_create.sql
\ir ./iam_rbac_functions_create.sql

-- Every person account holds Member (needs accounts, roles and account roles)
\ir ./iam_member_role_create.sql

-- Run grants (a person's consent for scheduled runs; depends on accounts and
-- roles)
\ir ./iam_run_grants_create.sql
\ir ./iam_run_grants_notify_trigger_create.sql
\ir ./iam_agent_grants_create.sql
\ir ./iam_agent_grants_notify_trigger_create.sql
\ir ./iam_agent_keys_create.sql
\ir ./iam_agent_keys_notify_trigger_create.sql

-- Run token issues: the log the exchange appends to, and the one it counts a
-- grant's served runs from.
\ir ./iam_run_token_issues_create.sql
\ir ./iam_agent_token_issues_create.sql
\ir ./iam_agent_calls_create.sql
\ir ./iam_agent_held_writes_create.sql
\ir ./iam_assistant_conversations_create.sql
\ir ./iam_assistant_turns_create.sql

-- Account-party association (depends on accounts and refdata.parties)
\ir ./iam_account_party_create.sql
\ir ./iam_account_parties_notify_trigger_create.sql
\ir ./iam_account_party_functions_create.sql

-- Role grant requests: the IAM detail of an iam.role_grant approval request.
-- Their checks and the two reads into the inbox resolve when they run, so
-- they need only the inbox tables to exist by then, not now.
\ir ./iam_role_grant_requests_create.sql
\ir ./iam_role_grant_requests_notify_trigger_create.sql
\ir ./iam_role_grant_request_role_create.sql
\ir ./iam_role_grant_request_roles_notify_trigger_create.sql
\ir ./iam_role_grant_request_functions_create.sql

-- Sign-up requests: the IAM detail of an iam.account_signup approval request.
-- Their checks and the read into the inbox resolve when they run, so they need
-- only the accounts and the inbox tables to exist by then, not now.
\ir ./iam_account_signup_requests_create.sql
\ir ./iam_account_signup_requests_notify_trigger_create.sql

-- Publish-from-DQ functions (must follow accounts, account contact
-- informations, roles, and account-party association)
\ir ./iam_publish_from_dq_create.sql

-- Tenant lifecycle (must come after all tables it references)
\ir ./iam_system_provisioner_create.sql
\ir ./iam_tenant_provisioner_create.sql
\ir ./iam_tenant_deprovisioner_create.sql
\ir ./iam_tenant_reset_create.sql
\ir ./iam_tenant_bootstrap_reset_create.sql
\ir ./iam_tenant_activate_create.sql
\ir ./iam_tenant_purger_create.sql
\ir ./iam_system_reset_create.sql
\ir ./iam_tenant_terminator_create.sql

-- Admin utilities (helper functions for administrative tasks)
\ir ./iam_admin_utilities_create.sql

-- Credential rotation (needs the account and credential tables, so it comes
-- after every table it writes)
\ir ./iam_service_account_credential_set_create.sql
