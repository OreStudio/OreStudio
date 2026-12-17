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

/**
 * Permissions Population Script
 *
 * Seeds the RBAC permissions table with predefined permission codes.
 * This script is idempotent - running it multiple times will not create
 * duplicate entries.
 *
 * Permission naming convention: "component::resource:action"
 * - component: The system component (iam, refdata, variability, etc.)
 * - resource: The entity type (accounts, currencies, etc.)
 * - action: The operation (create, read, update, delete, etc.)
 *
 * Wildcard permissions:
 * - "*" grants all permissions (superuser)
 * - "component::*" grants all permissions within a component
 */

DO $$
BEGIN
    -- =============================================================================
    -- IAM Component Permissions
    -- =============================================================================

    -- Account management permissions
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'iam::accounts:create', 'Create new user accounts');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'iam::accounts:read', 'View user account details');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'iam::organisation:read', 'View the people of the parties you work in and of those who report to you, who they report to, and their pictures');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'iam::accounts:update', 'Modify user account settings');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'iam::accounts:delete', 'Delete user accounts');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'iam::accounts:lock', 'Lock user accounts');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'iam::accounts:unlock', 'Unlock user accounts');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'iam::accounts:reset_password', 'Force password reset on user accounts');

    -- Account credential permissions. A credential is written by the security
    -- path alone, never by the profile path, so its write is its own code: an
    -- administrator who may reissue a password holds this one, and holds it
    -- separately from iam::accounts:update, which reaches the profile and
    -- nothing else. The read is what the generated reads of
    -- iam.v1.account_credentials check: the record carries no secret, so an
    -- administrator may ask which accounts hold a credential and when it
    -- changed, and may not see one.
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'iam::account_credentials:read', 'View which accounts hold a credential');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'iam::account_credentials:write', 'Set or reissue an account password');

    -- Role management permissions. The generated role write checks
    -- iam::roles:write, and the bundle write checks iam::roles:update, whose
    -- description already names the permission list rather than the role.
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'iam::roles:create', 'Create new roles');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'iam::roles:read', 'View role details');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'iam::roles:write', 'Create and modify roles');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'iam::roles:update', 'Modify role permissions');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'iam::roles:delete', 'Delete roles');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'iam::roles:assign', 'Assign roles to accounts');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'iam::roles:revoke', 'Revoke roles from accounts');

    -- Role product types: the product types a role may book
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'iam::role_product_types:read', 'View the product types a role permits');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'iam::role_product_types:write', 'Grant a role the product types it may book');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'iam::role_product_types:delete', 'Withdraw a role''s product types');

    -- Run grant permissions. Any person may create a grant for a role they
    -- hold in full, and its grantor may revoke it; this permission lets an
    -- administrator revoke any grant of the tenant. The generated reads check
    -- the read code, which the tenant administrators hold through '*'.
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'iam::run_grants:read', 'View run grants of the tenant');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'iam::run_grants:revoke', 'Revoke any run grant of the tenant');

    -- A step service exchanges a grant for a run token. Only the services a
    -- grant's audience names hold it.
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'iam::run_grants:exchange', 'Exchange a run grant for a run token');

    -- Agent grant permissions. Delegating to an LLM agent is a permission of
    -- its own, which Member does not hold: a person with it creates, lists
    -- and revokes their own grants and keys. Administrators read and revoke
    -- everyone's. ores.http alone exchanges a key, and no agent holds any of
    -- these, because IAM withholds them from every agent token.
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'iam::agent_grants:create', 'Delegate to an LLM agent: create, list and revoke one''s own agent grants and keys');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'iam::agent_grants:read', 'View every agent grant of one''s parties');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'iam::agent_grants:revoke', 'Revoke any agent grant or key of one''s parties');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'iam::agent_keys:read', 'View every agent key of one''s parties, never its secret');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'iam::agent_keys:exchange', 'Exchange an LLM agent''s key for a token naming its person and the agent');

    -- A service that dispatches work mints the object-scoped capability a
    -- worker node presents to storage. The grants are the caller's to state,
    -- so only a service trusted to scope an assignment holds it.
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'iam::storage_capabilities:mint', 'Mint a storage capability for a node''s assignment');

    -- Permission catalogue permissions. The generated permission CRUD checks
    -- these two; the catalogue itself is seeded, so a screen picks from it
    -- rather than creating a code nothing would enforce.
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'iam::permissions:read',  'View permissions');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'iam::permissions:write', 'Create and modify permissions');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'iam::permissions:delete', 'Delete permissions');

    -- Tenant management permissions
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'iam::tenants:create', 'Create new tenants');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'iam::tenants:read', 'View tenant details');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'iam::tenants:update', 'Modify tenant settings');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'iam::tenants:delete', 'Delete tenants');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'iam::tenants:suspend', 'Suspend tenants');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'iam::tenants:terminate', 'Terminate tenants');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'iam::tenants:impersonate', 'Access other tenants');
    -- A service account enters a tenant it serves, so the work it does there
    -- names that tenant and the tenant's party rather than its own.
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'iam::tenants:enter_as_service', 'Serve a tenant as a service account');

    -- Party provisioning: the party stage a tenant administrator runs inside the
    -- tenant they already work in, which is a narrower act than creating one.
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'iam::parties:provision', 'Provision a party of the tenant the caller works in');

    -- System-level admin reset permissions (SuperAdmin only)
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'iam::system:reset-tenant', 'Bootstrap-reset a tenant so provisioning wizards re-fire on next login');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'iam::system:reset', 'Reset the entire system to pre-bootstrap state (purges all non-system tenants)');

    -- Session permissions
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'iam::sessions:read', 'View active sessions');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'iam::sessions:write', 'Create sessions (login / service-login)');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'iam::sessions:end', 'End another account''s session in the tenant');

    -- Login info permissions (read-only audit data)
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'iam::login_info:read', 'View login history and info');

    -- Authentication event log permissions (read-only audit data)
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'iam::auth_events:read', 'View the authentication event log');

    -- Geolocation permission
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'iam::geo:lookup', 'Resolve an address to the country it came from');

    -- Seed profile permissions. The generated handlers check these two codes:
    -- a read carries no permission check, the same as every other entity's
    -- derived read. The steps and the parameters are what a write to a profile
    -- reaches, so they carry their own pair rather than sharing the profile's.
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'iam::seed_profiles:read',  'View seed profiles');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'iam::seed_profiles:write', 'Create and modify seed profiles');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'iam::seed_profiles:delete', 'Delete seed profiles');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'iam::seed_profile_steps:read',  'View the step kinds a seed profile orders');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'iam::seed_profile_steps:write', 'Create and modify the step kinds a seed profile orders');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'iam::seed_profile_steps:delete', 'Delete a step kind from a seed profile');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'iam::seed_profile_parameters:read',  'View the parameters a seed profile declares');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'iam::seed_profile_parameters:write', 'Create and modify the parameters a seed profile declares');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'iam::seed_profile_parameters:delete', 'Delete a parameter from a seed profile');

    -- Account contact information: personal data. A person reads and writes
    -- their own record through the self operations, which need no code of
    -- these; they guard reading and writing somebody else's.
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'iam::account_contact_informations:read', 'Read the contact information of other accounts');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'iam::account_contact_informations:write', 'Create and modify the contact information of other accounts');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'iam::account_contact_informations:delete', 'Delete the contact information of other accounts');

    -- Role grant requests: the IAM detail of an iam.role_grant approval
    -- request. A person asks through the ask operation, which needs no code of
    -- these; they guard the generated administrator surface.
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'iam::role_grant_requests:read', 'Read role grant requests');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'iam::role_grant_requests:write', 'Create and modify role grant requests');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'iam::role_grant_requests:delete', 'Delete role grant requests');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'iam::role_grant_request_roles:read', 'Read the roles of role grant requests');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'iam::role_grant_request_roles:write', 'Create and modify the roles of role grant requests');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'iam::role_grant_request_roles:delete', 'Delete the roles of role grant requests');

    -- IAM component wildcard
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'iam::*', 'Full access to all IAM operations');

    -- =============================================================================
    -- Reference Data Component Permissions
    -- =============================================================================

    -- Currency permissions
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::trading_account_types:delete', 'Delete Trading account types');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::trading_account_types:read', 'View Trading account types');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::trading_account_types:write', 'Create and modify Trading account types');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::asset_classes:delete', 'Delete asset classs');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::asset_classes:read', 'View asset classs');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::asset_classes:write', 'Create and modify asset classs');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::asset_measures:delete', 'Delete asset measures');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::asset_measures:read', 'View asset measures');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::asset_measures:write', 'Create and modify asset measures');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::benchmark_rates:delete', 'Delete benchmark rates');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::benchmark_rates:read', 'View benchmark rates');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::benchmark_rates:write', 'Create and modify benchmark rates');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::business_processes:delete', 'Delete business processs');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::business_processes:read', 'View business processs');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::business_processes:write', 'Create and modify business processs');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::cashflow_types:delete', 'Delete cashflow types');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::cashflow_types:read', 'View cashflow types');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::cashflow_types:write', 'Create and modify cashflow types');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::currencies:read',   'View currency details');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::currencies:write',  'Create and modify currencies');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::currencies:delete', 'Delete currencies');

    -- Currency market tier permissions
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::currency_market_tiers:read',   'View currency market tiers');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::currency_market_tiers:write',  'Create and modify currency market tiers');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::currency_market_tiers:delete', 'Delete currency market tiers');

    -- Country permissions
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::countries:read',   'View countries');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::countries:write',  'Create and modify countries');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::countries:delete', 'Delete countries');

    -- Monetary nature permissions
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::entity_classifications:delete', 'Delete entity classifications');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::entity_classifications:read', 'View entity classifications');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::entity_classifications:write', 'Create and modify entity classifications');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::local_jurisdictions:delete', 'Delete local jurisdictions');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::local_jurisdictions:read', 'View local jurisdictions');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::local_jurisdictions:write', 'Create and modify local jurisdictions');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::monetary_natures:read',   'View monetary natures');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::monetary_natures:write',  'Create and modify monetary natures');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::monetary_natures:delete', 'Delete monetary natures');

    -- Purpose type permissions
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::party_relationships:delete', 'Delete party relationships');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::party_relationships:read', 'View party relationships');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::party_relationships:write', 'Create and modify party relationships');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::person_roles:delete', 'Delete person roles');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::person_roles:read', 'View person roles');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::person_roles:write', 'Create and modify person roles');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::purpose_types:read',   'View purpose types');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::purpose_types:write',  'Create and modify purpose types');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::purpose_types:delete', 'Delete purpose types');

    -- Rounding type permissions
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::regulatory_corporate_sectors:delete', 'Delete regulatory corporate sectors');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::regulatory_corporate_sectors:read', 'View regulatory corporate sectors');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::regulatory_corporate_sectors:write', 'Create and modify regulatory corporate sectors');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::reporting_regimes:delete', 'Delete reporting regimes');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::reporting_regimes:read', 'View reporting regimes');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::reporting_regimes:write', 'Create and modify reporting regimes');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::rounding_types:read',   'View rounding types');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::rounding_types:write',  'Create and modify rounding types');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::rounding_types:delete', 'Delete rounding types');

    -- Party permissions
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::parties:read',   'View parties');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::parties:write',  'Create and modify parties');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::parties:delete', 'Delete parties');

    -- Party type permissions
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::party_types:read',   'View party types');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::party_types:write',  'Create and modify party types');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::party_types:delete', 'Delete party types');

    -- Party status permissions
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::party_statuses:read',   'View party statuses');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::party_statuses:write',  'Create and modify party statuses');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::party_statuses:delete', 'Delete party statuses');

    -- Party identifier scheme permissions
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::party_id_schemes:read',   'View party identifier schemes');
    -- Party product type deal classes: where a party draws the flow line
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::party_product_type_deal_classes:read',   'View the class a party works a product type as');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::party_product_type_deal_classes:write',  'State the class a party works a product type as');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::party_product_type_deal_classes:delete', 'Drop a party''s class and take the catalogue''s');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::party_id_schemes:write',  'Create and modify party identifier schemes');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::party_id_schemes:delete', 'Delete party identifier schemes');

    -- Party identifier permissions
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::party_identifiers:read',   'View party identifiers');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::party_identifiers:write',  'Create and modify party identifiers');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::party_identifiers:delete', 'Delete party identifiers');

    -- Party contact information permissions
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::party_contact_informations:read',   'View party contact information');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::party_contact_informations:write',  'Create and modify party contact information');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::party_contact_informations:delete', 'Delete party contact information');

    -- Contact type permissions
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::contact_types:read',   'View contact types');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::contact_types:write',  'Create and modify contact types');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::contact_types:delete', 'Delete contact types');

    -- Counterparty permissions
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::counterparties:read',   'View counterparties');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::legal_entities:read',   'View legal entities');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::legal_entities:write',  'Create and modify legal entities');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::legal_entities:delete', 'Delete legal entities');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::counterparties:write',  'Create and modify counterparties');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::counterparties:delete', 'Delete counterparties');

    -- Counterparty identifier permissions
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::counterparty_identifiers:read',   'View counterparty identifiers');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::counterparty_identifiers:write',  'Create and modify counterparty identifiers');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::counterparty_identifiers:delete', 'Delete counterparty identifiers');

    -- Counterparty contact information permissions
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::counterparty_contact_informations:read',   'View counterparty contact information');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::counterparty_contact_informations:write',  'Create and modify counterparty contact information');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::counterparty_contact_informations:delete', 'Delete counterparty contact information');

    -- Book permissions
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::books:read',   'View books');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::books:write',  'Create and modify books');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::books:delete', 'Delete books');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::book_changes:read', 'View proposed changes to books');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::portfolio_changes:read', 'View proposed changes to portfolios');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::counterparty_changes:read', 'View proposed changes to counterparties');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::counterparty_identifier_changes:read', 'View proposed changes to counterparty identifiers');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::party_counterparty_changes:read', 'View proposed changes to party counterparty links');

    -- Book status permissions
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::book_statuses:read',   'View book statuses');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::book_statuses:write',  'Create and modify book statuses');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::book_statuses:delete', 'Delete book statuses');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::fixing_source_kinds:read',   'View fixing source kinds');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::fixing_source_kinds:write',  'Create and modify fixing source kinds');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::fixing_source_kinds:delete', 'Delete fixing source kinds');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::fixing_source_statuses:read',   'View fixing source statuses');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::fixing_source_statuses:write',  'Create and modify fixing source statuses');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::fixing_source_statuses:delete', 'Delete fixing source statuses');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::fixing_sources:read',   'View fixing sources');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::fixing_sources:write',  'Create and modify fixing sources');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::fixing_sources:delete', 'Delete fixing sources');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::cut_codes:read',   'View cut codes');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::cut_codes:write',  'Create and modify cut codes');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::cut_codes:delete', 'Delete cut codes');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::regulatory_book_types:read',   'View regulatory book types');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::regulatory_book_types:write',  'Create and modify regulatory book types');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::regulatory_book_types:delete', 'Delete regulatory book types');

    -- Portfolio permissions
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::portfolios:read',   'View portfolios');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::portfolios:write',  'Create and modify portfolios');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::portfolios:delete', 'Delete portfolios');

    -- Business unit permissions
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::business_units:read',   'View business units');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::business_units:write',  'Create and modify business units');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::business_units:delete', 'Delete business units');

    -- Business unit type permissions
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::business_unit_types:read',   'View business unit types');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::business_unit_types:write',  'Create and modify business unit types');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::business_unit_types:delete', 'Delete business unit types');

    -- Business centre permissions
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::business_centres:read',   'View business centres');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::business_centres:write',  'Create and modify business centres');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::business_centres:delete', 'Delete business centres');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::party_roles:read',   'View party roles');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::party_roles:write',  'Create and modify party roles');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::party_roles:delete', 'Delete party roles');

    -- Asset class code permissions
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::asset_class_codes:read',   'View asset class codes');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::asset_class_codes:write',  'Create and modify asset class codes');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::asset_class_codes:delete', 'Delete asset class codes');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::product_family_codes:read',   'View product family codes');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::product_family_codes:write',  'Create and modify product family codes');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::product_family_codes:delete', 'Delete product family codes');

    -- Series subclass code permissions
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::series_subclass_codes:read',   'View series subclass codes');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::series_subclass_codes:write',  'Create and modify series subclass codes');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::series_subclass_codes:delete', 'Delete series subclass codes');

    -- Instrument code permissions
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::instrument_codes:read',   'View instrument codes');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::instrument_codes:write',  'Create and modify instrument codes');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::instrument_codes:delete', 'Delete instrument codes');

    -- Probability measure code permissions
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::probability_measure_codes:read',   'View probability measure codes');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::probability_measure_codes:write',  'Create and modify probability measure codes');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::probability_measure_codes:delete', 'Delete probability measure codes');

    -- Book purpose types permissions
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::book_purpose_types:read',                  'View book purpose types');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::book_purpose_types:write',                 'Create and modify book purpose types');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::book_purpose_types:delete',                'Delete book purpose types');

    -- Book product types: the product types a book allows, when it states them
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::book_product_types:read',                  'View the product types a book allows');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::book_product_types:write',                 'State the product types a book allows');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::book_product_types:delete',                'Restore a book to allowing every product type');

    -- Party product types: the product types a party permits its books to
    -- trade, which every book of the party narrows rather than extends.
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::party_product_types:read',                 'View the product types a party permits');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::party_product_types:write',                'State the product types a party permits');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::party_product_types:delete',               'Restore a party to permitting every product type');

    -- Business unit product types: the middle level of the approval chain,
    -- which narrows its party's set and is narrowed by its books.
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::business_unit_product_types:read',          'View the product types a desk permits');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::business_unit_product_types:write',         'State the product types a desk permits');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::business_unit_product_types:delete',        'Restore a desk to permitting every product type its party permits');

    -- Business day convention types permissions
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::business_day_convention_types:read',       'View business day convention types');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::business_day_convention_types:write',      'Create and modify business day convention types');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::business_day_convention_types:delete',     'Delete business day convention types');

    -- Calendar events permissions
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::calendar_dates:read',                      'View the materialised business days of calendars');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::calendar_events:read',                     'View calendar events');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::calendar_events:write',                    'Create and modify calendar events');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::calendar_events:delete',                   'Delete calendar events');

    -- Calendar exceptions permissions
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::calendar_exceptions:read',                 'View calendar exceptions');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::calendar_exceptions:write',                'Create and modify calendar exceptions');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::calendar_exceptions:delete',               'Delete calendar exceptions');

    -- Calendar rules permissions
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::calendar_rules:read',                      'View calendar rules');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::calendar_rules:write',                     'Create and modify calendar rules');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::calendar_rules:delete',                    'Delete calendar rules');

    -- Calendar types permissions
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::calendar_types:read',                      'View calendar types');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::calendar_types:write',                     'Create and modify calendar types');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::calendar_types:delete',                    'Delete calendar types');

    -- Calendars permissions
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::calendars:read',                           'View calendars');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::calendars:write',                          'Create and modify calendars');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::calendars:delete',                         'Delete calendars');

    -- Cds conventions permissions
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::cds_conventions:read',                     'View cds conventions');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::cds_conventions:write',                    'Create and modify cds conventions');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::cds_conventions:delete',                   'Delete cds conventions');

    -- Crm driver pairs permissions
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::crm_driver_pairs:read',                    'View crm driver pairs');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::crm_driver_pairs:write',                   'Create and modify crm driver pairs');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::crm_driver_pairs:delete',                  'Delete crm driver pairs');

    -- Crm enabled derived pairs permissions
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::crm_enabled_derived_pairs:read',           'View crm enabled derived pairs');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::crm_enabled_derived_pairs:write',          'Create and modify crm enabled derived pairs');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::crm_enabled_derived_pairs:delete',         'Delete crm enabled derived pairs');

    -- Crm topology configs permissions
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::crm_topology_configs:read',                'View crm topology configs');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::crm_topology_configs:write',               'Create and modify crm topology configs');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::crm_topology_configs:delete',              'Delete crm topology configs');

    -- Currency calendars permissions
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::currency_calendars:read',                  'View currency calendars');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::currency_calendars:write',                 'Create and modify currency calendars');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::currency_calendars:delete',                'Delete currency calendars');

    -- Currency countries permissions
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::currency_countries:read',                  'View currency countries');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::currency_countries:write',                 'Create and modify currency countries');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::currency_countries:delete',                'Delete currency countries');

    -- Currency currency groups permissions
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::currency_currency_groups:read',            'View currency currency groups');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::currency_currency_groups:write',           'Create and modify currency currency groups');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::currency_currency_groups:delete',          'Delete currency currency groups');

    -- Currency groups permissions
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::currency_groups:read',                     'View currency groups');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::currency_groups:write',                    'Create and modify currency groups');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::currency_groups:delete',                   'Delete currency groups');

    -- Currency pair classifications permissions
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::currency_pair_classifications:read',       'View currency pair classifications');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::currency_pair_classifications:write',      'Create and modify currency pair classifications');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::currency_pair_classifications:delete',     'Delete currency pair classifications');

    -- Currency pair convention calendars permissions
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::currency_pair_convention_calendars:read',  'View currency pair convention calendars');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::currency_pair_convention_calendars:write', 'Create and modify currency pair convention calendars');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::currency_pair_convention_calendars:delete', 'Delete currency pair convention calendars');

    -- Currency pair conventions permissions
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::currency_pair_conventions:read',           'View currency pair conventions');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::currency_pair_conventions:write',          'Create and modify currency pair conventions');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::currency_pair_conventions:delete',         'Delete currency pair conventions');

    -- Currency pairs permissions
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::currency_pairs:read',                      'View currency pairs');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::currency_pairs:write',                     'Create and modify currency pairs');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::currency_pairs:delete',                    'Delete currency pairs');

    -- Curve roles permissions
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::curve_roles:read',                         'View curve roles');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::curve_roles:write',                        'Create and modify curve roles');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::curve_roles:delete',                       'Delete curve roles');

    -- Day count fraction types permissions
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::day_count_fraction_types:read',            'View day count fraction types');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::day_count_fraction_types:write',           'Create and modify day count fraction types');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::day_count_fraction_types:delete',          'Delete day count fraction types');

    -- Deposit conventions permissions
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::deposit_conventions:read',                 'View deposit conventions');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::deposit_conventions:write',                'Create and modify deposit conventions');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::deposit_conventions:delete',               'Delete deposit conventions');

    -- Curve quotes permissions
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::curve_quotes:read',                      'View curve quotes');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::curve_quotes:write',                     'Create and modify curve quotes');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::curve_quotes:delete',                    'Delete curve quotes');

    -- Curve segments permissions
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::curve_segments:read',                    'View curve segments');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::curve_segments:write',                   'Create and modify curve segments');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::curve_segments:delete',                  'Delete curve segments');

    -- Curve definitions permissions
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::curve_definitions:read',                 'View curve definitions');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::curve_definitions:write',                'Create and modify curve definitions');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::curve_definitions:delete',               'Delete curve definitions');

    -- Credit limit permissions
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::credit_limits:read',                    'View credit limits');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::credit_limits:write',                   'Create and modify credit limits');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::credit_limits:delete',                  'Delete credit limits');

    -- Netting agreements permissions
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::netting_agreements:read',              'View netting agreements');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::netting_agreements:write',             'Create and modify netting agreements');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::netting_agreements:delete',            'Delete netting agreements');

    -- Netting sets permissions
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::netting_sets:read',                    'View netting sets');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::netting_sets:write',                   'Create and modify netting sets');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::netting_sets:delete',                  'Delete netting sets');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::netting_set_identifiers:read',         'View netting set identifiers');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::netting_set_identifiers:write',        'Create and modify netting set identifiers');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::netting_set_identifiers:delete',       'Delete netting set identifiers');

    -- CSAs permissions
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::csas:read',                            'View CSAs');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::csas:write',                           'Create and modify CSAs');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::csas:delete',                          'Delete CSAs');

    -- CSA eligible currencies permissions
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::csa_eligible_currencies:read',         'View CSA eligible currencies');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::csa_eligible_currencies:write',        'Create and modify CSA eligible currencies');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::csa_eligible_currencies:delete',       'Delete CSA eligible currencies');

    -- Portfolio rights permissions
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::portfolio_rights:read',                'View portfolio rights');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::portfolio_rights:write',               'Create and modify portfolio rights');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::portfolio_rights:delete',              'Delete portfolio rights');

    -- Sandboxes permissions
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::sandboxes:read',                       'View sandboxes');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::sandboxes:write',                      'Create and modify sandboxes');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::sandboxes:delete',                     'Delete sandboxes');

    -- Sandbox members permissions
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::sandbox_members:read',                 'View sandbox members');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::sandbox_members:write',                'Create and modify sandbox members');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::sandbox_members:delete',               'Delete sandbox members');

    -- Curve sections permissions
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::curve_sections:read',                     'View curve sections');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::curve_sections:write',                    'Create and modify curve sections');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::curve_sections:delete',                   'Delete curve sections');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::curve_segment_types:read',               'View curve segment types');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::curve_segment_types:write',              'Create and modify curve segment types');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::curve_segment_types:delete',             'Delete curve segment types');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::day_counters:read',                      'View day counters');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::day_counters:write',                     'Create and modify day counters');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::day_counters:delete',                    'Delete day counters');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::calendar_names:read',                    'View calendar names');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::calendar_names:write',                   'Create and modify calendar names');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::calendar_names:delete',                  'Delete calendar names');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::curve_security_configs:read',                  'View curve securities');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::curve_security_configs:write',                 'Create and modify curve securities');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::curve_security_configs:delete',                'Delete curve securities');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::intraday_power_curve_configs:read',             'View intraday power curves');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::intraday_power_curve_configs:write',            'Create and modify intraday power curves');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::intraday_power_curve_configs:delete',           'Delete intraday power curves');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::equity_underlyings:read',                       'View equity underlyings');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::equity_underlyings:write',                      'Create and modify equity underlyings');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::equity_underlyings:delete',                     'Delete equity underlyings');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::equity_curve_configs:read',                     'View equity curves');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::equity_curve_configs:write',                    'Create and modify equity curves');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::equity_curve_configs:delete',                   'Delete equity curves');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::equity_underlyings:read',                      'View equity underlyings');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::equity_underlyings:write',                     'Create and modify equity underlyings');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::equity_underlyings:delete',                    'Delete equity underlyings');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::inflation_curve_configs:read',                  'View inflation curves');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::inflation_curve_configs:write',                 'Create and modify inflation curves');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::inflation_curve_configs:delete',                'Delete inflation curves');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::inflation_seasonalities:read',   'View inflation seasonalities');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::inflation_seasonalities:write',  'Create and modify inflation seasonalities');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::inflation_seasonalities:delete', 'Delete inflation seasonalities');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::inflation_seasonality_factors:read',     'View inflation seasonality factors');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::inflation_seasonality_factors:write',    'Create and modify inflation seasonality factors');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::inflation_seasonality_factors:delete',   'Delete inflation seasonality factors');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::default_curve_configs:read',                    'View default curves');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::default_curve_configs:write',                   'Create and modify default curves');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::default_curve_configs:delete',                  'Delete default curves');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::default_curve_configurations:read',      'View default curve configurations');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::default_curve_configurations:write',     'Create and modify default curve configurations');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::default_curve_configurations:delete',    'Delete default curve configurations');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::default_curve_market_terms:read',        'View default curve market terms');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::default_curve_market_terms:write',       'Create and modify default curve market terms');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::default_curve_market_terms:delete',      'Delete default curve market terms');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::default_curve_cds_terms:read',           'View default curve cds terms');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::default_curve_cds_terms:write',          'Create and modify default curve cds terms');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::default_curve_cds_terms:delete',         'Delete default curve cds terms');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::default_curve_benchmarks:read',          'View default curve benchmarks');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::default_curve_benchmarks:write',         'Create and modify default curve benchmarks');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::default_curve_benchmarks:delete',        'Delete default curve benchmarks');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::default_curve_transition_matrices:read', 'View default curve transition matrices');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::default_curve_transition_matrices:write', 'Create and modify default curve transition matrices');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::default_curve_transition_matrices:delete', 'Delete default curve transition matrices');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::default_curve_yield_reinterpretations:read', 'View default curve yield reinterpretations');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::default_curve_yield_reinterpretations:write', 'Create and modify default curve yield reinterpretations');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::default_curve_yield_reinterpretations:delete', 'Delete default curve yield reinterpretations');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::commodities:read',                             'View commodities');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::commodities:write',                            'Create and modify commodities');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::commodities:delete',                           'Delete commodities');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::commodity_curve_configs:read',                  'View commodity curves');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::commodity_curve_configs:write',                 'Create and modify commodity curves');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::commodity_curve_configs:delete',                'Delete commodity curves');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::commodity_curve_interpolations:read',    'View commodity curves');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::commodity_curve_interpolations:write',   'Create and modify commodity curves');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::commodity_curve_interpolations:delete',  'Delete commodity curves');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::commodity_curve_directs:read',           'View commodity curves');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::commodity_curve_directs:write',          'Create and modify commodity curves');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::commodity_curve_directs:delete',         'Delete commodity curves');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::commodity_curve_cross_currencies:read',  'View commodity curves');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::commodity_curve_cross_currencies:write', 'Create and modify commodity curves');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::commodity_curve_cross_currencies:delete', 'Delete commodity curves');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::commodity_curve_bases:read',             'View commodity curves');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::commodity_curve_bases:write',            'Create and modify commodity curves');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::commodity_curve_bases:delete',           'Delete commodity curves');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::commodity_price_segments:read',          'View commodity price segments');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::commodity_price_segments:write',         'Create and modify commodity price segments');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::commodity_price_segments:delete',        'Delete commodity price segments');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::curve_report_configurations:read',       'View curve report configurations');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::curve_report_configurations:write',      'Create and modify curve report configurations');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::curve_report_configurations:delete',     'Delete curve report configurations');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::fx_volatility_configs:read',                   'View FX volatilities');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::fx_volatility_configs:write',                  'Create and modify a vendor''s view of a latent FX volatility surface');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::fx_volatility_configs:delete',                 'Delete a vendor''s view of a latent FX volatility surface');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::fx_volatility_smiles:read',   'View the vendors'' views of the latent FX volatility surfaces');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::fx_volatility_smiles:write',  'Create and modify a vendor''s view of a latent FX volatility surface');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::fx_volatility_smiles:delete', 'Delete a vendor''s view of a latent FX volatility surface');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::supervisory_bodies:delete', 'Delete supervisory bodys');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::supervisory_bodies:read', 'View supervisory bodys');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::supervisory_bodies:write', 'Create and modify supervisory bodys');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::yield_volatility_configs:read',                'View yield volatilities');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::yield_volatility_configs:write',               'Create and modify yield volatilities');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::yield_volatility_configs:delete',              'Delete yield volatilities');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::base_correlation_configs:read',                 'View base correlations');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::base_correlation_configs:write',                'Create and modify base correlations');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::base_correlation_configs:delete',               'Delete base correlations');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::curve_correlation_configs:read',                'View curve correlations');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::curve_correlation_configs:write',               'Create and modify curve correlations');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::curve_correlation_configs:delete',              'Delete curve correlations');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::cds_volatility_configs:read',             'View CDS volatilities');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::cds_volatility_configs:write',            'Create and modify CDS volatilities');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::cds_volatility_configs:delete',           'Delete CDS volatilities');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::cds_volatility_terms:read',         'View CDS volatility terms');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::cds_volatility_terms:write',        'Create and modify CDS volatility terms');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::cds_volatility_terms:delete',       'Delete CDS volatility terms');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::curve_volatility_configs:read',     'View curve volatility configs');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::curve_volatility_configs:write',    'Create and modify curve volatility configs');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::curve_volatility_configs:delete',   'Delete curve volatility configs');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::curve_volatility_kinds:read',   'View curve volatility kinds');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::curve_volatility_kinds:write',  'Create and modify curve volatility kinds');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::curve_volatility_kinds:delete', 'Delete curve volatility kinds');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::curve_volatility_constants:read',   'View curve volatility constants');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::curve_volatility_constants:write',  'Create and modify curve volatility constants');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::curve_volatility_constants:delete', 'Delete curve volatility constants');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::curve_volatility_curves:read',   'View curve volatility curves');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::curve_volatility_curves:write',  'Create and modify curve volatility curves');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::curve_volatility_curves:delete', 'Delete curve volatility curves');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::curve_volatility_strike_surfaces:read',   'View curve volatility strike surfaces');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::curve_volatility_strike_surfaces:write',  'Create and modify curve volatility strike surfaces');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::curve_volatility_strike_surfaces:delete', 'Delete curve volatility strike surfaces');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::curve_volatility_delta_surfaces:read',   'View curve volatility delta surfaces');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::curve_volatility_delta_surfaces:write',  'Create and modify curve volatility delta surfaces');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::curve_volatility_delta_surfaces:delete', 'Delete curve volatility delta surfaces');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::curve_volatility_moneyness_surfaces:read',   'View curve volatility moneyness surfaces');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::curve_volatility_moneyness_surfaces:write',  'Create and modify curve volatility moneyness surfaces');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::curve_volatility_moneyness_surfaces:delete', 'Delete curve volatility moneyness surfaces');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::curve_volatility_proxy_surfaces:read',   'View curve volatility proxy surfaces');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::curve_volatility_proxy_surfaces:write',  'Create and modify curve volatility proxy surfaces');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::curve_volatility_proxy_surfaces:delete', 'Delete curve volatility proxy surfaces');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::curve_volatility_smiles:read',   'View curve volatility parametric smiles');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::curve_volatility_smiles:write',  'Create and modify curve volatility parametric smiles');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::curve_volatility_smiles:delete', 'Delete curve volatility parametric smiles');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::curve_volatility_smile_parameters:read',   'View curve volatility parametric smile parameters');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::curve_volatility_smile_parameters:write',  'Create and modify curve volatility parametric smile parameters');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::curve_volatility_smile_parameters:delete', 'Delete curve volatility parametric smile parameters');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::inflation_cap_floor_volatility_configs:read', 'View inflation cap floor volatilities');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::inflation_cap_floor_volatility_configs:write', 'Create and modify inflation cap floor volatilities');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::inflation_cap_floor_volatility_configs:delete', 'Delete inflation cap floor volatilities');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::inflation_cap_floor_volatility_strikes:read',   'View inflation cap floor volatility strikes');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::inflation_cap_floor_volatility_strikes:write',  'Create and modify inflation cap floor volatility strikes');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::inflation_cap_floor_volatility_strikes:delete', 'Delete inflation cap floor volatility strikes');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::curve_parametric_smiles:read',      'View curve parametric smiles');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::curve_parametric_smiles:write',     'Create and modify curve parametric smiles');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::curve_parametric_smiles:delete',    'Delete curve parametric smiles');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::curve_parametric_smile_parameters:read', 'View curve parametric smile parameters');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::curve_parametric_smile_parameters:write', 'Create and modify curve parametric smile parameters');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::curve_parametric_smile_parameters:delete', 'Delete curve parametric smile parameters');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::swaption_volatility_configs:read',        'View swaption volatilities');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::swaption_volatility_configs:write',       'Create and modify swaption volatilities');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::swaption_volatility_configs:delete',      'Delete swaption volatilities');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::swaption_proxy_configs:read',   'View swaption proxy configs');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::swaption_proxy_configs:write',  'Create and modify swaption proxy configs');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::swaption_proxy_configs:delete', 'Delete swaption proxy configs');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::swaption_volatility_smiles:read',   'View swaption volatility smiles');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::swaption_volatility_smiles:write',  'Create and modify swaption volatility smiles');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::swaption_volatility_smiles:delete', 'Delete swaption volatility smiles');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::cap_floor_volatility_configs:read',       'View cap floor volatilities');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::cap_floor_volatility_configs:write',      'Create and modify cap floor volatilities');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::cap_floor_volatility_configs:delete',     'Delete cap floor volatilities');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::cap_floor_proxy_configs:read',   'View cap floor proxy configs');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::cap_floor_proxy_configs:write',  'Create and modify cap floor proxy configs');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::cap_floor_proxy_configs:delete', 'Delete cap floor proxy configs');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::equity_volatility_configs:read',          'View equity volatilities');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::equity_volatility_configs:write',         'Create and modify equity volatilities');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::equity_volatility_configs:delete',        'Delete equity volatilities');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::commodity_volatility_configs:read',       'View commodity volatilities');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::commodity_volatility_configs:write',      'Create and modify commodity volatilities');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::commodity_volatility_configs:delete',     'Delete commodity volatilities');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::bond_future_volatility_configs:read',     'View bond future volatilities');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::bond_future_volatility_configs:write',    'Create and modify bond future volatilities');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::bond_future_volatility_configs:delete',   'Delete bond future volatilities');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::curve_global_reports:read',         'View curve global reports');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::curve_global_reports:write',        'Create and modify curve global reports');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::curve_global_reports:delete',       'Delete curve global reports');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::curve_configurations:read',              'View curve configurations');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::curve_configurations:write',             'Create and modify curve configurations');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::curve_configurations:delete',            'Delete curve configurations');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::bundle_imports:read',  'View bundle import batches');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::bundle_imports:write',  'Create and modify bundle import batches');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::bundle_imports:delete',  'Delete bundle import batches');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::bundle_import_items:read',  'View bundle import items');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::bundle_import_items:write',  'Create and modify bundle import items');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::bundle_import_items:delete',  'Delete bundle import items');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::conventions:read',                       'View a conventions document');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::conventions:write',                      'Store a conventions document');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::conventions:delete',                     'Delete a conventions document');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::conventions_imports:read',              'View conventions import batches');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::conventions_imports:write',             'Create and modify conventions import batches');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::conventions_imports:delete',            'Delete conventions import batches');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::conventions_import_items:read',         'View conventions import items');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::conventions_import_items:write',        'Create and modify conventions import items');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::conventions_import_items:delete',       'Delete conventions import items');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::convention_kinds:read',                  'View convention kinds');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::convention_kinds:write',                 'Create and modify convention kinds');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::convention_kinds:delete',                'Delete convention kinds');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::convention_kind_terms:read',             'View the terms of a convention kind');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::convention_kind_terms:write',            'Create and modify the terms of a convention kind');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::convention_kind_terms:delete',           'Delete the terms of a convention kind');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::curve_configuration_sections:read',      'View curve configuration sections');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::curve_configuration_sections:write',     'Create and modify curve configuration sections');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::curve_configuration_sections:delete',    'Delete curve configuration sections');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::yield_curve_configs:read',                      'View yield curves');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::yield_curve_configs:write',                     'Create and modify yield curves');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::yield_curve_configs:delete',                    'Delete yield curves');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::curve_bootstrap_configs:read',           'View curve bootstrap configs');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::curve_bootstrap_configs:write',          'Create and modify curve bootstrap configs');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::curve_bootstrap_configs:delete',         'Delete curve bootstrap configs');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::curve_segment_curves:read',              'View curve segment curves');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::curve_segment_curves:write',             'Create and modify curve segment curves');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::curve_segment_curves:delete',            'Delete curve segment curves');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::curve_segment_conventions:read',         'View curve segment conventions');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::curve_segment_conventions:write',        'Create and modify curve segment conventions');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::curve_segment_conventions:delete',       'Delete curve segment conventions');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::curve_segment_pillar_rules:read',        'View curve segment pillar rules');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::curve_segment_pillar_rules:write',       'Create and modify curve segment pillar rules');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::curve_segment_pillar_rules:delete',      'Delete curve segment pillar rules');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::curve_segment_projections:read',         'View curve segment projections');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::curve_segment_projections:write',        'Create and modify curve segment projections');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::curve_segment_projections:delete',       'Delete curve segment projections');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::curve_segment_tenor_basis_curves:read',  'View curve segment tenor basis curves');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::curve_segment_tenor_basis_curves:write', 'Create and modify curve segment tenor basis curves');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::curve_segment_tenor_basis_curves:delete', 'Delete curve segment tenor basis curves');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::curve_segment_cross_currency_terms:read', 'View curve segment cross currency terms');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::curve_segment_cross_currency_terms:write', 'Create and modify curve segment cross currency terms');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::curve_segment_cross_currency_terms:delete', 'Delete curve segment cross currency terms');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::curve_segment_references:read',          'View curve segment references');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::curve_segment_references:write',         'Create and modify curve segment references');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::curve_segment_references:delete',        'Delete curve segment references');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::curve_segment_weighted_averages:read',   'View curve segment weighted averages');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::curve_segment_weighted_averages:write',  'Create and modify curve segment weighted averages');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::curve_segment_weighted_averages:delete', 'Delete curve segment weighted averages');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::curve_segment_discount_ratios:read',     'View curve segment discount ratios');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::curve_segment_discount_ratios:write',    'Create and modify curve segment discount ratios');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::curve_segment_discount_ratios:delete',   'Delete curve segment discount ratios');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::curve_segment_extrapolations:read',      'View curve segment extrapolations');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::curve_segment_extrapolations:write',     'Create and modify curve segment extrapolations');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::curve_segment_extrapolations:delete',    'Delete curve segment extrapolations');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::curve_segment_ibor_fallbacks:read',      'View curve segment ibor fallbacks');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::curve_segment_ibor_fallbacks:write',     'Create and modify curve segment ibor fallbacks');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::curve_segment_ibor_fallbacks:delete',    'Delete curve segment ibor fallbacks');

    -- Derivation kinds permissions
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::derivation_kinds:read',                    'View derivation kinds');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::derivation_kinds:write',                   'Create and modify derivation kinds');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::derivation_kinds:delete',                  'Delete derivation kinds');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::derivation_method_notes:read',           'View derivation method notes');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::derivation_method_notes:write',          'Create and modify derivation method notes');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::derivation_method_notes:delete',         'Delete derivation method notes');

    -- Producer kinds permissions
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::producer_kinds:read',                      'View producer kinds');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::source_kinds:read',                      'View source kinds');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::producer_kinds:write',                     'Create and modify producer kinds');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::source_kinds:write',                     'Create and modify source kinds');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::producer_kinds:delete',                    'Delete producer kinds');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::source_kinds:delete',                    'Delete source kinds');

    -- Diary entry types permissions
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::diary_entry_types:read',                   'View diary entry types');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::diary_entry_types:write',                  'Create and modify diary entry types');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::diary_entry_types:delete',                 'Delete diary entry types');

    -- Floating index types permissions
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::floating_index_types:read',                'View floating index types');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::floating_index_types:write',               'Create and modify floating index types');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::floating_index_types:delete',              'Delete floating index types');

    -- Fra conventions permissions
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::fra_conventions:read',                     'View fra conventions');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::fra_conventions:write',                    'Create and modify fra conventions');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::fra_conventions:delete',                   'Delete fra conventions');

    -- Ibor index conventions permissions
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::ibor_index_conventions:read',              'View ibor index conventions');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::ibor_index_conventions:write',             'Create and modify ibor index conventions');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::ibor_index_conventions:delete',            'Delete ibor index conventions');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::ibor_index_convention_fixing_calendars:read', 'View the fixing calendar members of an IBOR index convention');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::ibor_index_convention_fixing_calendars:write', 'Create and modify the fixing calendar members of an IBOR index convention');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::ibor_index_convention_fixing_calendars:delete', 'Delete the fixing calendar members of an IBOR index convention');

    -- Ir curve bootstrap configs permissions
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::ir_curve_bootstrap_configs:read',          'View ir curve bootstrap configs');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::ir_curve_bootstrap_configs:write',         'Create and modify ir curve bootstrap configs');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::ir_curve_bootstrap_configs:delete',        'Delete ir curve bootstrap configs');

    -- Ir curve bootstrap pillars permissions
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::ir_curve_bootstrap_pillars:read',          'View ir curve bootstrap pillars');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::ir_curve_bootstrap_pillars:write',         'Create and modify ir curve bootstrap pillars');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::ir_curve_bootstrap_pillars:delete',        'Delete ir curve bootstrap pillars');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::fx_forward_blueprints:read', 'View the FX forward blueprints');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::fx_forward_blueprints:write', 'Create and modify an FX forward blueprint');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::fx_forward_blueprints:delete', 'Delete an FX forward blueprint');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::fx_vol_surface_blueprints:read', 'View the vendors'' views of the latent FX volatility surfaces');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::fx_vol_surface_blueprints:write', 'Create and modify a vendor''s view of a latent FX volatility surface');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::fx_vol_surface_blueprints:delete', 'Delete a vendor''s view of a latent FX volatility surface');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::fx_vol_surface_pillars:read', 'View the vendors'' views of the latent FX volatility surfaces');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::fx_vol_surface_pillars:write', 'Create and modify a vendor''s view of a latent FX volatility surface');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::fx_vol_surface_pillars:delete', 'Delete a vendor''s view of a latent FX volatility surface');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::fx_vol_surface_pillar_sources:read', 'View the vendors'' views of the latent FX volatility surfaces');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::fx_vol_surface_pillar_sources:write', 'Create and modify a vendor''s view of a latent FX volatility surface');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::fx_vol_surface_pillar_sources:delete', 'Delete a vendor''s view of a latent FX volatility surface');

    -- Interest rate volatility surface blueprints permissions
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::ir_vol_surface_blueprints:read', 'View the interest rate volatility surface blueprints');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::ir_vol_surface_blueprints:write', 'Create and modify an interest rate volatility surface blueprint');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::ir_vol_surface_blueprints:delete', 'Delete an interest rate volatility surface blueprint');

    -- Ledger feed types permissions
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::ledger_feed_types:read',                   'View ledger feed types');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::ledger_feed_types:write',                  'Create and modify ledger feed types');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::ledger_feed_types:delete',                 'Delete ledger feed types');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::valuation_routes:read',                'View valuation routes');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::valuation_routes:write',               'Create and modify valuation routes');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::valuation_routes:delete',              'Delete valuation routes');

    -- Sub-periods coupon type permissions
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::sub_periods_coupon_types:read',            'View sub-periods coupon types');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::sub_periods_coupon_types:write',           'Create and modify sub-periods coupon types');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::sub_periods_coupon_types:delete',          'Delete sub-periods coupon types');

    -- Leg types permissions
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::leg_types:read',                           'View leg types');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::leg_types:write',                          'Create and modify leg types');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::leg_types:delete',                         'Delete leg types');

    -- Legal entities permissions
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::legal_entities:read',                      'View legal entities');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::legal_entities:write',                     'Create and modify legal entities');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::legal_entities:delete',                    'Delete legal entities');


    -- Ois conventions permissions
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::ois_conventions:read',                     'View ois conventions');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::ois_conventions:write',                    'Create and modify ois conventions');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::ois_conventions:delete',                   'Delete ois conventions');

    -- Overnight index conventions permissions
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::overnight_index_conventions:read',         'View overnight index conventions');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::overnight_index_conventions:write',        'Create and modify overnight index conventions');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::overnight_index_conventions:delete',       'Delete overnight index conventions');

    -- Counterparty business centres permissions
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::counterparty_business_centres:read',   'View the business centres a counterparty deals through');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::counterparty_business_centres:write',  'Create and modify the business centres a counterparty deals through');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::counterparty_business_centres:delete', 'Delete the business centres a counterparty deals through');

    -- Party counterparties permissions
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::party_counterparties:read',                'View party counterparties');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::party_counterparties:write',               'Create and modify party counterparties');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::party_counterparties:delete',              'Delete party counterparties');

    -- Party countries permissions
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::party_countries:read',                     'View party countries');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::party_countries:write',                    'Create and modify party countries');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::party_countries:delete',                   'Delete party countries');

    -- Party currencies permissions
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::party_currencies:read',                    'View party currencies');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::party_currencies:write',                   'Create and modify party currencies');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::party_currencies:delete',                  'Delete party currencies');

    -- Payment frequencies permissions
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::payment_frequencies:read',                 'View payment frequencies');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::payment_frequencies:write',                'Create and modify payment frequencies');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::payment_frequencies:delete',               'Delete payment frequencies');

    -- Swap conventions permissions
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::swap_conventions:read',                    'View swap conventions');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::swap_conventions:write',                   'Create and modify swap conventions');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::swap_conventions:delete',                  'Delete swap conventions');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::swap_convention_fixed_calendars:read', 'View the fixed calendar members of a swap convention');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::swap_convention_fixed_calendars:write', 'Create and modify the fixed calendar members of a swap convention');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::swap_convention_fixed_calendars:delete', 'Delete the fixed calendar members of a swap convention');

    -- Swap index conventions permissions
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::swap_index_conventions:read',              'View swap index conventions');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::swap_index_conventions:write',             'Create and modify swap index conventions');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::swap_index_conventions:delete',            'Delete swap index conventions');

    -- Future conventions permissions
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::future_conventions:read',                  'View future conventions');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::future_conventions:write',                 'Create and modify future conventions');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::future_conventions:delete',                'Delete future conventions');

    -- FX option conventions permissions
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::fx_option_conventions:read',               'View FX option conventions');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::fx_option_conventions:write',              'Create and modify a vendor''s view of a latent FX volatility surface');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::fx_option_conventions:delete',             'Delete FX option conventions');

    -- Averaging OIS conventions permissions
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::average_ois_conventions:read',             'View averaging OIS conventions');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::average_ois_conventions:write',            'Create and modify averaging OIS conventions');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::average_ois_conventions:delete',           'Delete averaging OIS conventions');

    -- Cross-currency basis conventions permissions
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::cross_currency_basis_flat_legs:read', 'View cross-currency basis flat legs');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::cross_currency_basis_flat_legs:write', 'Create and modify cross-currency basis flat legs');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::cross_currency_basis_flat_legs:delete', 'Delete cross-currency basis flat legs');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::cross_currency_basis_spread_legs:read', 'View cross-currency basis spread legs');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::cross_currency_basis_spread_legs:write', 'Create and modify cross-currency basis spread legs');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::cross_currency_basis_spread_legs:delete', 'Delete cross-currency basis spread legs');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::cross_currency_basis_swap_terms:read', 'View cross-currency basis swap terms');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::cross_currency_basis_calendars:read', 'View the settlement calendar members of a cross-currency basis convention');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::cross_currency_basis_swap_terms:write', 'Create and modify cross-currency basis swap terms');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::cross_currency_basis_calendars:write', 'Create and modify the settlement calendar members of a cross-currency basis convention');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::cross_currency_basis_swap_terms:delete', 'Delete cross-currency basis swap terms');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::cross_currency_basis_calendars:delete', 'Delete the settlement calendar members of a cross-currency basis convention');

    -- Two-tenor basis swap conventions permissions
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::tenor_basis_two_swap_conventions:read',     'View two-tenor basis swap conventions');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::tenor_basis_two_swap_conventions:write',    'Create and modify two-tenor basis swap conventions');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::tenor_basis_two_swap_conventions:delete',   'Delete two-tenor basis swap conventions');

    -- Atomised tenor basis swap convention parts (the parts the family handler serves)
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::tenor_basis_swap_pay_receives:read',       'View the pay/receive part of a tenor basis swap convention');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::tenor_basis_swap_pay_receives:write',      'Create and modify the pay/receive part of a tenor basis swap convention');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::tenor_basis_swap_pay_receives:delete',     'Delete the pay/receive part of a tenor basis swap convention');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::tenor_basis_swap_long_shorts:read',        'View the long/short part of a tenor basis swap convention');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::tenor_basis_swap_long_shorts:write',       'Create and modify the long/short part of a tenor basis swap convention');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::tenor_basis_swap_long_shorts:delete',      'Delete the long/short part of a tenor basis swap convention');

    -- Zero inflation index conventions permissions
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::zero_inflation_index_conventions:read',     'View zero inflation index conventions');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::zero_inflation_index_conventions:write',    'Create and modify zero inflation index conventions');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::zero_inflation_index_conventions:delete',   'Delete zero inflation index conventions');

    -- BMA basis swap conventions permissions
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::bma_basis_swap_conventions:read',           'View BMA basis swap conventions');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::bma_basis_swap_conventions:write',          'Create and modify BMA basis swap conventions');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::bma_basis_swap_conventions:delete',         'Delete BMA basis swap conventions');

    -- Inflation swap conventions permissions
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::inflation_swap_conventions:read',           'View inflation swap conventions');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::inflation_swap_conventions:write',          'Create and modify inflation swap conventions');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::inflation_swap_conventions:delete',         'Delete inflation swap conventions');

    -- Cross-currency fix-float conventions permissions
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::cross_currency_fix_float_fixed_legs:read', 'View cross-currency fix-float fixed legs');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::cross_currency_fix_float_fixed_legs:write', 'Create and modify cross-currency fix-float fixed legs');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::cross_currency_fix_float_fixed_legs:delete', 'Delete cross-currency fix-float fixed legs');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::cross_currency_fix_float_float_legs:read', 'View cross-currency fix-float float legs');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::cross_currency_fix_float_float_legs:write', 'Create and modify cross-currency fix-float float legs');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::cross_currency_fix_float_float_legs:delete', 'Delete cross-currency fix-float float legs');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::cross_currency_fix_float_swap_terms:read', 'View cross-currency fix-float swap terms');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::cross_currency_fix_float_calendars:read', 'View the settlement calendar members of a cross-currency fix-float convention');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::cross_currency_fix_float_swap_terms:write', 'Create and modify cross-currency fix-float swap terms');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::cross_currency_fix_float_calendars:write', 'Create and modify the settlement calendar members of a cross-currency fix-float convention');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::cross_currency_fix_float_swap_terms:delete', 'Delete cross-currency fix-float swap terms');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::cross_currency_fix_float_calendars:delete', 'Delete the settlement calendar members of a cross-currency fix-float convention');

    -- CMS spread option conventions permissions
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::cms_spread_option_conventions:read',        'View CMS spread option conventions');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::cms_spread_option_conventions:write',       'Create and modify CMS spread option conventions');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::cms_spread_option_conventions:delete',      'Delete CMS spread option conventions');

    -- Commodity future conventions permissions
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::commodity_future_averaging_terms:read', 'View commodity future averaging terms');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::commodity_future_averaging_terms:write', 'Create and modify commodity future averaging terms');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::commodity_future_averaging_terms:delete', 'Delete commodity future averaging terms');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::commodity_future_contract_terms:read', 'View commodity future contract terms');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::commodity_future_contract_terms:write', 'Create and modify commodity future contract terms');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::commodity_future_contract_terms:delete', 'Delete commodity future contract terms');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::commodity_future_expiry_anchors:read', 'View commodity future expiry anchors');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::commodity_future_expiry_anchors:write', 'Create and modify commodity future expiry anchors');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::commodity_future_expiry_anchors:delete', 'Delete commodity future expiry anchors');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::commodity_future_off_peak_indexes:read', 'View commodity future off-peak indexes');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::commodity_future_off_peak_indexes:write', 'Create and modify commodity future off-peak indexes');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::commodity_future_off_peak_indexes:delete', 'Delete commodity future off-peak indexes');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::commodity_future_option_expiries:read', 'View commodity future option expiries');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::commodity_future_option_expiries:write', 'Create and modify commodity future option expiries');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::commodity_future_option_expiries:delete', 'Delete commodity future option expiries');

    -- Commodity forward conventions permissions
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::commodity_forward_conventions:read',        'View commodity forward conventions');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::commodity_forward_conventions:write',       'Create and modify commodity forward conventions');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::commodity_forward_conventions:delete',      'Delete commodity forward conventions');

    -- Bond yield conventions permissions
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::bond_yield_conventions:read',               'View bond yield conventions');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::bond_yield_conventions:write',              'Create and modify bond yield conventions');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::bond_yield_conventions:delete',             'Delete bond yield conventions');

    -- Intraday power load conventions permissions
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::intraday_power_load_conventions:read',      'View intraday power load conventions');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::intraday_power_load_conventions:write',     'Create and modify intraday power load conventions');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::intraday_power_load_conventions:delete',    'Delete intraday power load conventions');

    -- Tenor anchors permissions
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::tenor_anchors:read',                       'View tenor anchors');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::tenor_anchors:write',                      'Create and modify tenor anchors');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::tenor_anchors:delete',                     'Delete tenor anchors');

    -- Tenor conventions permissions
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::tenor_conventions:read',                   'View tenor conventions');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::tenor_conventions:write',                  'Create and modify tenor conventions');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::tenor_conventions:delete',                 'Delete tenor conventions');

    -- Tenor kinds permissions
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::tenor_kinds:read',                         'View tenor kinds');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::tenor_kinds:write',                        'Create and modify tenor kinds');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::tenor_kinds:delete',                       'Delete tenor kinds');

    -- Tenor resolution algorithms permissions
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::tenor_resolution_algorithms:read',         'View tenor resolution algorithms');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::tenor_resolution_algorithms:write',        'Create and modify tenor resolution algorithms');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::tenor_resolution_algorithms:delete',       'Delete tenor resolution algorithms');

    -- Tenor schedules permissions
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::tenor_schedules:read',                     'View tenor schedules');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::tenor_schedules:write',                    'Create and modify tenor schedules');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::tenor_schedules:delete',                   'Delete tenor schedules');

    -- Tenor units permissions
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::tenor_units:read',                         'View tenor units');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::tenor_units:write',                        'Create and modify tenor units');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::tenor_units:delete',                       'Delete tenor units');

    -- Tenors permissions
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::tenors:read',                              'View tenors');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::tenors:write',                             'Create and modify tenors');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::tenors:delete',                            'Delete tenors');

    -- Zero conventions permissions
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::zero_conventions:read',                    'View zero conventions');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::zero_conventions:write',                   'Create and modify zero conventions');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::zero_conventions:delete',                  'Delete zero conventions');

    -- Refdata component wildcard
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::*', 'Full access to all reference data operations');

    -- =============================================================================
    -- Variability Component Permissions
    -- =============================================================================

    -- System settings permissions
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'variability::flags:create', 'Create new system settings');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'variability::flags:read', 'View system setting values');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'variability::flags:update', 'Modify system setting values');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'variability::flags:delete', 'Delete system settings');

    -- Variability component wildcard
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'variability::*', 'Full access to all variability operations');

    -- =============================================================================
    -- Data Quality Component Permissions
    -- =============================================================================

    -- Change reasons
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'dq::change_reasons:read', 'View change reasons');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'dq::change_reasons:write', 'Create and modify change reasons');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'dq::change_reasons:delete', 'Delete change reasons');

    -- Change reason categories
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'dq::change_reason_categories:read', 'View change reason categories');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'dq::change_reason_categories:write', 'Create and modify change reason categories');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'dq::change_reason_categories:delete', 'Delete change reason categories');

    -- Catalogs
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'dq::catalogs:read', 'View catalogs');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'dq::catalogs:write', 'Create and modify catalogs');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'dq::catalogs:delete', 'Delete catalogs');

    -- Data domains
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'dq::data_domains:read', 'View data domains');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'dq::data_domains:write', 'Create and modify data domains');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'dq::data_domains:delete', 'Delete data domains');

    -- Risk report configs

    -- Subject areas
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'dq::subject_areas:read', 'View subject areas');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'dq::subject_areas:write', 'Create and modify subject areas');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'dq::subject_areas:delete', 'Delete subject areas');

    -- Datasets
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'dq::datasets:read', 'View datasets');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'dq::datasets:write', 'Create and modify datasets');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'dq::datasets:delete', 'Delete datasets');

    -- Methodologies
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'dq::methodologies:read', 'View methodologies');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'dq::methodologies:write', 'Create and modify methodologies');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'dq::methodologies:delete', 'Delete methodologies');

    -- Coding schemes
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'dq::coding_schemes:read', 'View coding schemes');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'dq::coding_schemes:write', 'Create and modify coding schemes');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'dq::coding_schemes:delete', 'Delete coding schemes');

    -- Coding scheme authority types
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'dq::coding_scheme_authority_types:read', 'View coding scheme authority types');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'dq::coding_scheme_authority_types:write', 'Create and modify coding scheme authority types');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'dq::coding_scheme_authority_types:delete', 'Delete coding scheme authority types');

    -- Nature dimensions
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'dq::nature_dimensions:read', 'View nature dimensions');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'dq::nature_dimensions:write', 'Create and modify nature dimensions');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'dq::nature_dimensions:delete', 'Delete nature dimensions');

    -- Origin dimensions
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'dq::origin_dimensions:read', 'View origin dimensions');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'dq::origin_dimensions:write', 'Create and modify origin dimensions');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'dq::origin_dimensions:delete', 'Delete origin dimensions');

    -- Treatment dimensions
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'dq::treatment_dimensions:read', 'View treatment dimensions');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'dq::treatment_dimensions:write', 'Create and modify treatment dimensions');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'dq::treatment_dimensions:delete', 'Delete treatment dimensions');

    -- Dataset bundles
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'dq::dataset_bundles:read', 'View dataset bundles');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'dq::dataset_bundles:write', 'Create and modify dataset bundles');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'dq::dataset_bundles:delete', 'Delete dataset bundles');

    -- Dataset bundle members
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'dq::dataset_bundle_members:read', 'View dataset bundle members');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'dq::dataset_bundle_members:write', 'Create and modify dataset bundle members');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'dq::dataset_bundle_members:delete', 'Delete dataset bundle members');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'dq::licences:read', 'View licences');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'dq::licences:write', 'Create and modify licences');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'dq::licences:delete', 'Delete licences');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'dq::dataset_licences:read', 'View dataset licences');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'dq::dataset_licences:write', 'Create and modify dataset licences');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'dq::dataset_licences:delete', 'Delete dataset licences');

    -- Artefact types
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'dq::artefact_types:read', 'View artefact types');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'dq::artefact_types:write', 'Create and modify artefact types');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'dq::artefact_types:delete', 'Delete artefact types');

    -- Badge definitions
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'dq::badge_definitions:read', 'View badge definitions');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'dq::badge_definitions:write', 'Create and modify badge definitions');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'dq::badge_definitions:delete', 'Delete badge definitions');

    -- Badge mappings
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'dq::badge_mappings:read', 'View badge mappings');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'dq::badge_mappings:write', 'Create and modify badge mappings');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'dq::badge_mappings:delete', 'Delete badge mappings');

    -- Badge severities
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'dq::badge_severities:read', 'View badge severities');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'dq::badge_severities:write', 'Create and modify badge severities');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'dq::badge_severities:delete', 'Delete badge severities');

    -- Code domains
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'dq::code_domains:read', 'View code domains');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'dq::code_domains:write', 'Create and modify code domains');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'dq::code_domains:delete', 'Delete code domains');

    -- FSM states
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'dq::fsm_states:read', 'View FSM states');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'dq::fsm_states:write', 'Create and modify a vendor''s view of a latent FX volatility surface');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'dq::fsm_states:delete', 'Delete FSM states');

    -- FSM transitions
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'dq::fsm_transitions:read', 'View FSM transitions');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'dq::fsm_transitions:write', 'Create and modify a vendor''s view of a latent FX volatility surface');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'dq::fsm_transitions:delete', 'Delete FSM transitions');

    -- Publications
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'dq::publications:read', 'View publications');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'dq::publications:write', 'Create and modify publications');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'dq::publications:delete', 'Delete publications');

    -- Badge permissions (badge severities, code domains, definitions)
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'dq::badges:read',   'View badge definitions and severities');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'dq::badges:write',  'Create and modify badge definitions and severities');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'dq::badges:delete', 'Delete badge definitions and severities');

    -- Data Quality component wildcard
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'dq::*', 'Full access to all data quality operations');

    -- =============================================================================
    -- Assets Component Permissions
    -- =============================================================================

    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'assets::images:read',   'View asset images');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'assets::images:write',  'Upload and modify asset images');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'assets::images:delete', 'Delete asset images');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'assets::tags:read',   'View asset tags');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'assets::tags:write',  'Create and modify asset tags');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'assets::tags:delete', 'Delete asset tags');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'assets::image_tags:read',   'View image tag associations');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'assets::image_tags:write',  'Attach and modify image tag associations');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'assets::image_tags:delete', 'Remove image tag associations');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'assets::*', 'Full access to all assets operations');

    -- =============================================================================
    -- Scheduler Component Permissions
    -- =============================================================================

    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'scheduler::job_definitions:read',   'View scheduled jobs');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'scheduler::job_definitions:write',  'Schedule and update jobs');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'scheduler::job_definitions:delete', 'Unschedule jobs');
    -- The retention policy entity's own codes. The handler and the screen have
    -- asked for them since the story built them, and a code no seed holds is one
    -- only a wildcard can grant, so the housekeeping editor was reachable by the
    -- platform's superuser and by nobody else by accident.
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'scheduler::retention_policies:read',  'View how long a store is kept');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'scheduler::retention_policies:write', 'Change how long a store is kept');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'scheduler::retention_policies:delete', 'Remove a retention policy');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'scheduler::retention_runs:read',       'View what each housekeeping sweep removed');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'scheduler::*', 'Full access to all scheduler operations');

    -- =============================================================================
    -- Reporting Component Permissions
    -- =============================================================================

    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'reporting::report_definitions:read',   'View report definitions');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'reporting::report_definitions:write',  'Create and modify report definitions');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'reporting::report_definitions:delete', 'Delete report definitions');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'reporting::report_instances:read',     'View report run history');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'reporting::report_instances:write',    'Trigger report runs');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'reporting::report_instances:delete',   'Delete report run records');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'reporting::cuts:read', 'View the cuts a party has taken and the cut a run priced from');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'reporting::cuts:take', 'Assemble and take a cut by hand, raising its authorisation where the kind requires one');
    -- The four cut lookups: the kinds, the families, the rules a kind resolves
    -- by, and the gaps a body could not fill. A cut itself has no client write
    -- verb, because the take is the write, so no cuts write or delete code is
    -- seeded.
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'reporting::cut_families:read', 'View the families a cut kind belongs to');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'reporting::cut_families:write', 'Create and modify cut families');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'reporting::cut_families:delete', 'Delete cut families');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'reporting::cut_kinds:read', 'View the kinds of cut a report may select');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'reporting::cut_kinds:write', 'Create and modify cut kinds');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'reporting::cut_kinds:delete', 'Delete cut kinds');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'reporting::cut_resolution_rules:read', 'View the rules by which a report resolves a cut selection');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'reporting::cut_resolution_rules:write', 'Create and modify cut resolution rules');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'reporting::cut_resolution_rules:delete', 'Delete cut resolution rules');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'reporting::cut_gaps:read', 'View the parts of a cut body the assembly could not fill');
    -- The subject a cut's approval request names. The take writes it and the
    -- apply stamps it, so the read is the only code a client may hold.
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'reporting::cut_approval_details:read', 'View the cut an approval request names, and the counts of its body');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'reporting::comparison_signoffs:read', 'View the comparison an engine sign-off request names, with its counts');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'reporting::comparison_signoffs:raise', 'Ask for the comparison of a diff composite one started to be signed off');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'reporting::cut_gaps:write', 'Record the parts of a cut body the assembly could not fill');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'reporting::cut_gaps:delete', 'Delete the recorded gaps of a cut body');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'reporting::report_metrics:read', 'View the metrics a run produced');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'reporting::report_metrics:write', 'Write report metrics');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'reporting::report_metrics:delete', 'Delete report metrics');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'reporting::report_text_values:read', 'View the text values a run stated');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'reporting::report_text_values:write', 'Write report text values');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'reporting::report_text_values:delete', 'Delete report text values');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'reporting::report_cashflows:read', 'View the cashflows a run produced');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'reporting::report_cashflows:write', 'Write report cashflows');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'reporting::report_cashflows:delete', 'Delete report cashflows');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'reporting::report_run_market_readinesses:read', 'View how much of a run''s population the market answered');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'reporting::report_run_market_readinesses:write', 'Write a run''s market readiness');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'reporting::report_run_market_readinesses:delete', 'Delete a run''s market readiness');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'reporting::report_trade_market_readinesses:read', 'View whether a run''s market answered each of its trades');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'reporting::report_trade_market_readinesses:write', 'Write the readiness of a run''s trades');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'reporting::report_trade_market_readinesses:delete', 'Delete the readiness of a run''s trades');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'reporting::report_address_market_readinesses:read', 'View which addresses a run needed and which the market answered');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'reporting::report_address_market_readinesses:write', 'Write the readiness of a run''s addresses');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'reporting::report_address_market_readinesses:delete', 'Delete the readiness of a run''s addresses');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'reporting::report_trade_market_gaps:read', 'View the addresses an incomplete trade named that the market did not answer');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'reporting::report_trade_market_gaps:write', 'Write the gaps of a run''s trades');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'reporting::report_trade_market_gaps:delete', 'Delete the gaps of a run''s trades');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'reporting::run_results:read', 'View the figures of a run as the result screen shows them');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'reporting::report_errors:read', 'View report errors');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'reporting::report_errors:write', 'Create and modify report errors');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'reporting::report_errors:delete', 'Delete report errors');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'reporting::report_error_scopes:read', 'View report error scopes');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'reporting::report_error_scopes:write', 'Create and modify report error scopes');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'reporting::report_error_scopes:delete', 'Delete report error scopes');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'reporting::configuration_types:read', 'View configuration types');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'reporting::configuration_types:write', 'Create and modify configuration types');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'reporting::configuration_types:delete', 'Delete configuration types');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'reporting::report_type_configuration_types:read', 'View the configuration types report types require');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'reporting::report_type_configuration_types:write', 'Create and modify the configuration types report types require');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'reporting::report_type_configuration_types:delete', 'Delete the configuration types report types require');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'reporting::report_members:read', 'View the members of composite reports');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'reporting::report_members:write', 'Create and modify the members of composite reports');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'reporting::report_members:delete', 'Delete the members of composite reports');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'reporting::analytic_types:read', 'View analytic types');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'reporting::analytic_types:write', 'Create and modify analytic types');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'reporting::analytic_types:delete', 'Delete analytic types');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'reporting::file_types:read', 'View file types');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'reporting::file_types:write', 'Create and modify file types');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'reporting::file_types:delete', 'Delete file types');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'ore::ore_file_categories:read', 'View ORE file categories');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'ore::ore_file_categories:write', 'Create and modify ORE file categories');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'ore::ore_file_categories:delete', 'Delete ORE file categories');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'ore::ore_files:read', 'View ORE files');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'ore::ore_files:write', 'Create and modify ORE files');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'ore::ore_files:delete', 'Delete ORE files');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'ore::ore_file_versions:read', 'View the contents of ORE files');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'ore::ore_file_versions:write', 'Create and modify the contents of ORE files');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'ore::ore_file_versions:delete', 'Delete the contents of ORE files');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'reporting::report_instance_kinds:read', 'View report instance kinds');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'reporting::report_instance_kinds:write', 'Create and modify report instance kinds');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'reporting::report_instance_kinds:delete', 'Delete report instance kinds');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'reporting::report_trigger_types:read', 'View report trigger types');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'reporting::report_trigger_types:write', 'Create and modify report trigger types');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'reporting::report_trigger_types:delete', 'Delete report trigger types');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'reporting::report_error_events:read', 'View the errors a report run produced');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'reporting::report_error_scopes:read', 'View the scopes a report error can name');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'reporting::report_error_scopes:write', 'Create and modify the scopes a report error can name');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'reporting::report_error_scopes:delete', 'Delete the scopes a report error can name');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'reporting::run_documents:read', 'View run documents');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'reporting::run_documents:write', 'Create and modify run documents');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'reporting::run_documents:delete', 'Delete run documents');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'reporting::configuration_analytics:read', 'View configuration analytics');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'reporting::configuration_analytics:write', 'Create and modify configuration analytics');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'reporting::configuration_analytics:delete', 'Delete configuration analytics');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'reporting::configuration_analytic_parameters:read', 'View configuration analytic parameters');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'reporting::configuration_analytic_parameters:write', 'Create and modify configuration analytic parameters');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'reporting::configuration_analytic_parameters:delete', 'Delete configuration analytic parameters');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'reporting::configuration_market_bindings:read', 'View configuration market bindings');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'reporting::configuration_market_bindings:write', 'Create and modify configuration market bindings');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'reporting::configuration_market_bindings:delete', 'Delete configuration market bindings');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'reporting::configurations:read', 'View configurations');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'reporting::configurations:write', 'Create and modify configurations');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'reporting::configurations:delete', 'Delete configurations');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'reporting::report_configurations:read', 'View report configurations');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'reporting::report_configurations:write', 'Create and modify report configurations');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'reporting::report_configurations:delete', 'Delete report configurations');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'ore::ore_parameter_value_domains:read', 'View ore parameter value domains');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'ore::ore_parameter_value_domains:write', 'Create and modify ore parameter value domains');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'ore::ore_parameter_value_domains:delete', 'Delete ore parameter value domains');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'ore::ore_parameters:read', 'View ore parameters');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'ore::ore_parameters:write', 'Create and modify ore parameters');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'ore::ore_parameters:delete', 'Delete ore parameters');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'reporting::engine_settings:read', 'View engine settings');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'reporting::engine_settings:write', 'Create and modify engine settings');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'reporting::engine_settings:delete', 'Delete engine settings');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'reporting::engine_settings_fixings:read', 'View engine settings fixings');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'reporting::engine_settings_fixings:write', 'Create and modify engine settings fixings');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'reporting::engine_settings_fixings:delete', 'Delete engine settings fixings');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'reporting::engine_settings_building:read', 'View engine settings building');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'reporting::engine_settings_building:write', 'Create and modify engine settings building');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'reporting::engine_settings_building:delete', 'Delete engine settings building');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'reporting::engine_settings_execution:read', 'View engine settings execution');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'reporting::engine_settings_execution:write', 'Create and modify engine settings execution');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'reporting::engine_settings_execution:delete', 'Delete engine settings execution');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'reporting::engine_settings_changes:read', 'View engine settings changes');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'reporting::configuration_parameters:read', 'View configuration parameters');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'reporting::configuration_parameters:write', 'Create and modify configuration parameters');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'reporting::configuration_parameters:delete', 'Delete configuration parameters');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'analytics::credit_simulation_configs:delete', 'Delete credit simulation configs');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'analytics::credit_simulation_configs:read',  'View credit simulation configs');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'analytics::credit_simulation_configs:write', 'Create and modify credit simulation configs');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'analytics::stress_test_libraries:read', 'View stress test libraries');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'analytics::stress_test_libraries:write', 'Create and modify stress test libraries');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'analytics::stress_test_libraries:delete', 'Delete stress test libraries');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'analytics::stress_test_scenarios:read', 'View stress test scenarios');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'analytics::stress_test_scenarios:write', 'Create and modify stress test scenarios');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'analytics::stress_test_scenarios:delete', 'Delete stress test scenarios');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'analytics::stress_test_shifts:read', 'View stress test shifts');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'analytics::stress_test_shifts:write', 'Create and modify stress test shifts');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'analytics::stress_test_shifts:delete', 'Delete stress test shifts');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'analytics::todays_market_configs:read', 'View todays market configs');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'analytics::todays_market_configs:write', 'Create and modify todays market configs');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'analytics::todays_market_configs:delete', 'Delete todays market configs');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'analytics::todays_market_collections:read', 'View todays market collections');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'analytics::todays_market_collections:write', 'Create and modify todays market collections');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'analytics::todays_market_collections:delete', 'Delete todays market collections');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'analytics::todays_market_entries:read', 'View todays market entries');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'analytics::todays_market_entries:write', 'Create and modify todays market entries');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'analytics::todays_market_entries:delete', 'Delete todays market entries');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'analytics::todays_market_configurations:read', 'View todays market configurations');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'analytics::todays_market_configurations:write', 'Create and modify todays market configurations');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'analytics::todays_market_configurations:delete', 'Delete todays market configurations');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'analytics::todays_market_configuration_bindings:read', 'View todays market configuration bindings');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'analytics::todays_market_configuration_bindings:write', 'Create and modify todays market configuration bindings');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'analytics::todays_market_configuration_bindings:delete', 'Delete todays market configuration bindings');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'analytics::credit_simulation_entity_configs:delete', 'Delete credit simulation entity configs');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'analytics::credit_simulation_entity_configs:read',  'View credit simulation entity configs');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'analytics::credit_simulation_entity_configs:write', 'Create and modify credit simulation entity configs');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'analytics::credit_simulation_matrix_configs:delete', 'Delete credit simulation matrix configs');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'analytics::credit_simulation_matrix_configs:read',  'View credit simulation matrix configs');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'analytics::credit_simulation_matrix_configs:write', 'Create and modify credit simulation matrix configs');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'analytics::credit_simulation_matrix_row_configs:delete', 'Delete credit simulation matrix row configs');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'analytics::credit_simulation_matrix_row_configs:read',  'View credit simulation matrix row configs');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'analytics::credit_simulation_matrix_row_configs:write', 'Create and modify credit simulation matrix row configs');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'analytics::credit_simulation_netting_set_configs:delete', 'Delete credit simulation netting set configs');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'analytics::credit_simulation_netting_set_configs:read',  'View credit simulation netting set configs');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'analytics::credit_simulation_netting_set_configs:write', 'Create and modify credit simulation netting set configs');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'reporting::report_types:read',         'View report types');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'reporting::report_types:write',        'Create and modify report types');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'reporting::report_types:delete',       'Delete report types');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'reporting::concurrency_policies:write',  'Create and modify concurrency policies');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'reporting::concurrency_policies:delete', 'Delete concurrency policies');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'reporting::concurrency_policies:read', 'View concurrency policies');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'reporting::*', 'Full access to all reporting operations');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'ore::ore_parameter_value_sets:read', 'View parameter value sets');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'ore::ore_parameter_value_sets:write', 'Create and modify parameter value sets');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'ore::ore_parameter_value_sets:delete', 'Delete parameter value sets');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'ore::ore_parameter_value_set_values:read', 'View the values a parameter value set offers');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'ore::ore_parameter_value_set_values:write', 'Create and modify the values a parameter value set offers');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'ore::ore_parameter_value_set_values:delete', 'Delete the values a parameter value set offers');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'ore::ore_parameter_value_set_catalogues:read', 'View the catalogues a value set may draw on');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'ore::ore_parameter_value_set_catalogues:write', 'Create and modify the catalogues a value set may draw on');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'ore::ore_parameter_value_set_catalogues:delete', 'Delete the catalogues a value set may draw on');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'ore::ore_parameter_setting_value_sets:read', 'View the value set each parameter setting names');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'ore::ore_parameter_setting_value_sets:write', 'Create and modify the value set each parameter setting names');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'ore::ore_parameter_setting_value_sets:delete', 'Delete the value set each parameter setting names');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'reporting::engine_settings_groups:read', 'View engine settings groups');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'reporting::engine_settings_groups:write', 'Create and modify engine settings groups');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'reporting::engine_settings_groups:delete', 'Delete engine settings groups');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'reporting::engine_settings_group_settings:read', 'View the settings of an engine settings group');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'reporting::engine_settings_group_settings:write', 'Create and modify the settings of an engine settings group');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'reporting::engine_settings_group_settings:delete', 'Delete the settings of an engine settings group');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::origin_types:read', 'View origin types');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::origin_types:write', 'Create and modify origin types');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::origin_types:delete', 'Delete origin types');

    -- =============================================================================
    -- Trading Component Permissions
    -- =============================================================================
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::activity_categories:read',                   'View activity categories');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::activity_categories:write',                  'Create and modify activity categories');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::activity_categories:delete',                 'Delete activity categories');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::activity_types:read',                        'View activity types');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::activity_types:write',                       'Create and modify activity types');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::activity_types:delete',                      'Delete activity types');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::amortization_types:read',                    'View amortization types');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::amortization_types:write',                   'Create and modify amortization types');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::amortization_types:delete',                  'Delete amortization types');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::ascots:read',                                'View ascots');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::ascots:write',                               'Create and modify ascots');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::ascots:delete',                              'Delete ascots');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::average_types:read',                         'View average types');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::average_types:write',                        'Create and modify average types');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::average_types:delete',                       'Delete average types');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::balance_guaranteed_swap_instruments:read',   'View balance guaranteed swap instruments');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::balance_guaranteed_swap_instruments:write',  'Create and modify balance guaranteed swap instruments');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::balance_guaranteed_swap_instruments:delete', 'Delete balance guaranteed swap instruments');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::balance_guaranteed_swap_tranches:read', 'View balance guaranteed swap tranches');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::balance_guaranteed_swap_tranches:write','Create and modify balance guaranteed swap tranches');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::balance_guaranteed_swap_tranches:delete','Delete balance guaranteed swap tranches');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::balance_guaranteed_swap_tranche_notionals:read','View balance guaranteed swap tranche notionals');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::balance_guaranteed_swap_tranche_notionals:write','Create and modify balance guaranteed swap tranche notionals');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::balance_guaranteed_swap_tranche_notionals:delete','Delete balance guaranteed swap tranche notionals');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::barrier_types:read',                         'View barrier types');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::barrier_types:write',                        'Create and modify barrier types');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::barrier_types:delete',                       'Delete barrier types');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::bond_forwards:read',                         'View bond forwards');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::bond_forwards:write',                        'Create and modify bond forwards');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::bond_forwards:delete',                       'Delete bond forwards');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::bond_futures:read',                          'View bond futures');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::bond_futures:write',                         'Create and modify bond futures');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::bond_futures:delete',                        'Delete bond futures');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::bond_instruments:read',                      'View bond instruments');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::bond_instruments:write',                     'Create and modify bond instruments');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::bond_instruments:delete',                    'Delete bond instruments');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::bond_issue_call_dates:read',                 'View bond issue call dates');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::bond_issue_call_dates:write',                'Create and modify bond issue call dates');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::bond_issue_call_dates:delete',               'Delete bond issue call dates');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::bond_issue_conversion_targets:read',         'View bond issue conversion targets');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::bond_issue_conversion_targets:write',        'Create and modify bond issue conversion targets');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::bond_issue_conversion_targets:delete',       'Delete bond issue conversion targets');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::bond_issue_leg_amortizations:read',          'View bond issue leg amortizations');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::bond_issue_leg_amortizations:write',         'Create and modify bond issue leg amortizations');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::bond_issue_leg_amortizations:delete',        'Delete bond issue leg amortizations');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::bond_issue_leg_amounts:read',                'View bond issue leg amounts');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::bond_issue_leg_amounts:write',               'Create and modify bond issue leg amounts');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::bond_issue_leg_amounts:delete',              'Delete bond issue leg amounts');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::bond_issue_leg_rates:read',                  'View bond issue leg rates');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::bond_issue_leg_rates:write',                 'Create and modify bond issue leg rates');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::bond_issue_leg_rates:delete',                'Delete bond issue leg rates');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::bond_issue_leg_schedule_dates:read',         'View bond issue leg schedule dates');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::bond_issue_leg_schedule_dates:write',        'Create and modify bond issue leg schedule dates');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::bond_issue_leg_schedule_dates:delete',       'Delete bond issue leg schedule dates');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::bond_issue_leg_schedules:read',              'View bond issue leg schedules');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::bond_issue_leg_schedules:write',             'Create and modify bond issue leg schedules');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::bond_issue_leg_schedules:delete',            'Delete bond issue leg schedules');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::bond_issue_legs:read',                       'View bond issue legs');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::bond_issue_legs:write',                      'Create and modify bond issue legs');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::bond_issue_legs:delete',                     'Delete bond issue legs');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::bond_issues:read',                           'View bond issues');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::bond_issues:write',                          'Create and modify bond issues');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::bond_issues:delete',                         'Delete bond issues');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::bond_leg_amortizations:read',                'View bond leg amortizations');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::bond_leg_amortizations:write',               'Create and modify bond leg amortizations');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::bond_leg_amortizations:delete',              'Delete bond leg amortizations');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::bond_leg_amounts:read',                      'View bond leg amounts');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::bond_leg_amounts:write',                     'Create and modify bond leg amounts');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::bond_leg_amounts:delete',                    'Delete bond leg amounts');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::bond_leg_rates:read',                        'View bond leg rates');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::bond_leg_rates:write',                       'Create and modify bond leg rates');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::bond_leg_rates:delete',                      'Delete bond leg rates');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::bond_legs:read',                             'View bond legs');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::bond_legs:write',                            'Create and modify bond legs');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::bond_legs:delete',                           'Delete bond legs');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::bond_options:read',                          'View bond options');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::bond_options:write',                         'Create and modify bond options');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::bond_options:delete',                        'Delete bond options');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::bond_repos:read',                            'View bond repos');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::bond_repos:write',                           'Create and modify bond repos');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::bond_repos:delete',                          'Delete bond repos');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::bond_trs:read',                              'View bond trs');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::bond_trs:write',                             'Create and modify bond trs');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::bond_trs:delete',                            'Delete bond trs');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::callable_swap_call_dates:read',              'View callable swap call dates');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::callable_swap_call_dates:write',             'Create and modify callable swap call dates');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::callable_swap_call_dates:delete',            'Delete callable swap call dates');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::callable_swap_instruments:read',             'View callable swap instruments');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::callable_swap_instruments:write',            'Create and modify callable swap instruments');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::callable_swap_instruments:delete',           'Delete callable swap instruments');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::cap_floor_instruments:read',                 'View cap floor instruments');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::cap_floor_instruments:write',                'Create and modify cap floor instruments');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::cap_floor_instruments:delete',               'Delete cap floor instruments');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::cash_position_instruments:read',             'View cash position instruments');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::cash_position_instruments:write',            'Create and modify cash position instruments');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::cash_position_instruments:delete',           'Delete cash position instruments');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::commodity_basket_constituents:read',         'View commodity basket constituents');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::commodity_basket_constituents:write',        'Create and modify commodity basket constituents');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::commodity_basket_constituents:delete',       'Delete commodity basket constituents');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::commodity_instruments:read',                 'View commodity instruments');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::commodity_instruments:write',                'Create and modify commodity instruments');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::commodity_instruments:delete',               'Delete commodity instruments');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::composite_instruments:read',                 'View composite instruments');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::composite_instruments:write',                'Create and modify composite instruments');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::composite_instruments:delete',               'Delete composite instruments');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::credit_instruments:read',                    'View credit instruments');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::credit_instruments:write',                   'Create and modify credit instruments');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::credit_instruments:delete',                  'Delete credit instruments');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::credit_basket_constituents:read',            'View credit basket constituents');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::credit_basket_constituents:write',           'Create and modify credit basket constituents');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::credit_basket_constituents:delete',          'Delete credit basket constituents');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::credit_default_swap_instruments:read',          'View credit default swap instruments');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::credit_default_swap_instruments:write',         'Create and modify credit default swap instruments');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::credit_default_swap_instruments:delete',        'Delete credit default swap instruments');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::index_credit_default_swap_instruments:read',    'View index credit default swap instruments');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::index_credit_default_swap_instruments:write',   'Create and modify index credit default swap instruments');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::index_credit_default_swap_instruments:delete',  'Delete index credit default swap instruments');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::index_credit_default_swap_option_instruments:read','View index credit default swap option instruments');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::index_credit_default_swap_option_instruments:write','Create and modify index credit default swap option instruments');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::index_credit_default_swap_option_instruments:delete','Delete index credit default swap option instruments');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::synthetic_cdo_instruments:read',                'View synthetic CDO instruments');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::synthetic_cdo_instruments:write',               'Create and modify synthetic CDO instruments');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::synthetic_cdo_instruments:delete',              'Delete synthetic CDO instruments');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::credit_linked_swap_instruments:read',           'View credit linked swap instruments');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::credit_linked_swap_instruments:write',          'Create and modify credit linked swap instruments');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::credit_linked_swap_instruments:delete',         'Delete credit linked swap instruments');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::risk_participation_agreement_instruments:read', 'View risk participation agreement instruments');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::risk_participation_agreement_instruments:write','Create and modify risk participation agreement instruments');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::risk_participation_agreement_instruments:delete','Delete risk participation agreement instruments');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::draft_reasons:read',                         'View draft reasons');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::draft_reasons:write',                        'Create and modify draft reasons');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::draft_reasons:delete',                       'Delete draft reasons');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::equity_accumulator_instruments:read',        'View equity accumulator instruments');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::equity_accumulator_instruments:write',       'Create and modify equity accumulator instruments');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::equity_accumulator_instruments:delete',      'Delete equity accumulator instruments');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::equity_basket_constituents:read',        'View equity basket constituents');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::equity_basket_constituents:write',        'Create and modify equity basket constituents');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::equity_basket_constituents:delete',        'Delete equity basket constituents');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::equity_asian_option_instruments:read',       'View equity asian option instruments');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::equity_asian_option_instruments:write',      'Create and modify equity asian option instruments');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::equity_asian_option_instruments:delete',     'Delete equity asian option instruments');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::equity_barrier_option_instruments:read',     'View equity barrier option instruments');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::equity_barrier_option_instruments:write',    'Create and modify equity barrier option instruments');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::equity_barrier_option_instruments:delete',   'Delete equity barrier option instruments');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::equity_cliquet_option_instruments:read',  'View equity cliquet option instruments');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::equity_cliquet_option_instruments:write',  'Create and modify equity cliquet option instruments');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::equity_cliquet_option_instruments:delete',  'Delete equity cliquet option instruments');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::equity_digital_option_instruments:read',     'View equity digital option instruments');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::equity_digital_option_instruments:write',    'Create and modify equity digital option instruments');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::equity_digital_option_instruments:delete',   'Delete equity digital option instruments');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::equity_forward_instruments:read',            'View equity forward instruments');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::equity_forward_instruments:write',           'Create and modify equity forward instruments');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::equity_forward_instruments:delete',          'Delete equity forward instruments');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::equity_instruments:read',                'View equity instruments');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::equity_instruments:write',                'Create and modify equity instruments');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::equity_instruments:delete',                'Delete equity instruments');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::equity_option_instruments:read',             'View equity option instruments');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::equity_option_instruments:write',            'Create and modify equity option instruments');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::equity_option_instruments:delete',           'Delete equity option instruments');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::equity_position_instruments:read',           'View equity position instruments');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::equity_position_instruments:write',          'Create and modify equity position instruments');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::equity_position_instruments:delete',         'Delete equity position instruments');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::equity_position_option_underlyings:read',    'View equity position option underlyings');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::equity_position_option_underlyings:write',   'Create and modify equity position option underlyings');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::equity_position_option_underlyings:delete',  'Delete equity position option underlyings');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::equity_swap_instruments:read',               'View equity swap instruments');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::equity_swap_instruments:write',              'Create and modify equity swap instruments');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::equity_swap_instruments:delete',             'Delete equity swap instruments');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::equity_outperformance_option_instruments:read',  'View equity outperformance option instruments');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::equity_outperformance_option_instruments:write',  'Create and modify equity outperformance option instruments');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::equity_outperformance_option_instruments:delete',  'Delete equity outperformance option instruments');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::equity_pairwise_variance_swap_instruments:read',  'View equity pairwise variance swap instruments');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::equity_pairwise_variance_swap_instruments:write',  'Create and modify equity pairwise variance swap instruments');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::equity_pairwise_variance_swap_instruments:delete',  'Delete equity pairwise variance swap instruments');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::equity_tarf_instruments:read',  'View equity target redemption instruments');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::equity_tarf_instruments:write',  'Create and modify equity target redemption instruments');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::equity_tarf_instruments:delete',  'Delete equity target redemption instruments');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::equity_variance_swap_instruments:read',      'View equity variance swap instruments');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::equity_variance_swap_instruments:write',     'Create and modify equity variance swap instruments');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::equity_variance_swap_instruments:delete',    'Delete equity variance swap instruments');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::exercise_types:read',                        'View exercise types');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::exercise_types:write',                       'Create and modify exercise types');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::exercise_types:delete',                      'Delete exercise types');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::fpml_event_types:read',                      'View fpml event types');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::fpml_event_types:write',                     'Create and modify fpml event types');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::fpml_event_types:delete',                    'Delete fpml event types');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::flexi_swap_instruments:read',           'View flexi swap instruments');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::flexi_swap_instruments:write',          'Create and modify flexi swap instruments');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::flexi_swap_instruments:delete',         'Delete flexi swap instruments');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::flexi_swap_lower_notionals:read',       'View flexi swap lower notionals');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::flexi_swap_lower_notionals:write',      'Create and modify flexi swap lower notionals');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::flexi_swap_lower_notionals:delete',     'Delete flexi swap lower notionals');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::fra_instruments:read',                       'View fra instruments');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::fra_instruments:write',                      'Create and modify fra instruments');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::fra_instruments:delete',                     'Delete fra instruments');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::fx_accumulator_instruments:read',            'View fx accumulator instruments');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::fx_accumulator_instruments:write',           'Create and modify fx accumulator instruments');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::fx_accumulator_instruments:delete',          'Delete fx accumulator instruments');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::fx_asian_forward_instruments:read',          'View fx asian forward instruments');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::fx_asian_forward_instruments:write',         'Create and modify fx asian forward instruments');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::fx_asian_forward_instruments:delete',        'Delete fx asian forward instruments');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::fx_asian_option_instruments:read',           'View fx asian option instruments');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::fx_asian_option_instruments:write',          'Create and modify fx asian option instruments');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::fx_asian_option_instruments:delete',         'Delete fx asian option instruments');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::equity_basket_option_instruments:read', 'View equity basket option instruments');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::equity_basket_option_instruments:write', 'Create and modify equity basket option instruments');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::equity_basket_option_instruments:delete', 'Delete equity basket option instruments');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::fx_basket_option_instruments:read', 'View FX basket option instruments');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::equity_basket_variance_swap_instruments:read', 'View equity basket variance swap instruments');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::equity_forward_volatility_agreement_instruments:read', 'View equity forward volatility agreement instruments');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::fx_basket_variance_swap_instruments:read', 'View FX basket variance swap instruments');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::fx_forward_volatility_agreement_instruments:read', 'View FX forward volatility agreement instruments');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::fx_basket_option_instruments:write', 'Create and modify a vendor''s view of a latent FX volatility surface');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::equity_basket_variance_swap_instruments:write', 'Create and modify equity basket variance swap instruments');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::equity_forward_volatility_agreement_instruments:write', 'Create and modify equity forward volatility agreement instruments');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::fx_basket_variance_swap_instruments:write', 'Create and modify a vendor''s view of a latent FX volatility surface');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::fx_forward_volatility_agreement_instruments:write', 'Create and modify a vendor''s view of a latent FX volatility surface');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::fx_basket_option_instruments:delete', 'Delete FX basket option instruments');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::equity_basket_variance_swap_instruments:delete', 'Delete equity basket variance swap instruments');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::equity_forward_volatility_agreement_instruments:delete', 'Delete equity forward volatility agreement instruments');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::fx_basket_variance_swap_instruments:delete', 'Delete FX basket variance swap instruments');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::fx_forward_volatility_agreement_instruments:delete', 'Delete FX forward volatility agreement instruments');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::equity_best_entry_option_instruments:read', 'View equity best entry option instruments');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::fx_best_entry_option_instruments:read', 'View FX best entry option instruments');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::equity_best_entry_option_instruments:write', 'Create and modify equity best entry option instruments');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::fx_best_entry_option_instruments:write', 'Create and modify a vendor''s view of a latent FX volatility surface');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::equity_best_entry_option_instruments:delete', 'Delete equity best entry option instruments');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::fx_best_entry_option_instruments:delete', 'Delete FX best entry option instruments');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::equity_strike_resettable_option_instruments:read', 'View equity strike resettable option instruments');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::fx_strike_resettable_option_instruments:read', 'View FX strike resettable option instruments');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::equity_strike_resettable_option_instruments:write', 'Create and modify equity strike resettable option instruments');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::fx_strike_resettable_option_instruments:write', 'Create and modify a vendor''s view of a latent FX volatility surface');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::equity_strike_resettable_option_instruments:delete', 'Delete equity strike resettable option instruments');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::fx_strike_resettable_option_instruments:delete', 'Delete FX strike resettable option instruments');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::equity_window_barrier_option_instruments:read', 'View equity window barrier option instruments');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::fx_window_barrier_option_instruments:read', 'View FX window barrier option instruments');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::equity_window_barrier_option_instruments:write', 'Create and modify equity window barrier option instruments');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::fx_window_barrier_option_instruments:write', 'Create and modify a vendor''s view of a latent FX volatility surface');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::equity_window_barrier_option_instruments:delete', 'Delete equity window barrier option instruments');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::fx_window_barrier_option_instruments:delete', 'Delete FX window barrier option instruments');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::fx_worst_of_basket_swap_instruments:read', 'View FX worst-of basket swap instruments');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::fx_worst_of_basket_swap_instruments:write', 'Create and modify a vendor''s view of a latent FX volatility surface');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::fx_worst_of_basket_swap_instruments:delete', 'Delete FX worst-of basket swap instruments');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::autocallable_instruments:read', 'View autocallable instruments');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::autocallable_instruments:write', 'Create and modify autocallable instruments');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::autocallable_instruments:delete', 'Delete autocallable instruments');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::double_digital_option_instruments:read', 'View double digital option instruments');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::double_digital_option_instruments:write', 'Create and modify double digital option instruments');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::double_digital_option_instruments:delete', 'Delete double digital option instruments');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::european_option_barrier_instruments:read', 'View European option barrier instruments');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::european_option_barrier_instruments:write', 'Create and modify European option barrier instruments');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::european_option_barrier_instruments:delete', 'Delete European option barrier instruments');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::performance_option_instruments:read', 'View performance option instruments');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::performance_option_instruments:write', 'Create and modify performance option instruments');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::performance_option_instruments:delete', 'Delete performance option instruments');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::equity_generic_barrier_option_instruments:read', 'View equity generic barrier option instruments');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::equity_generic_barrier_option_instruments:write', 'Create and modify equity generic barrier option instruments');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::equity_generic_barrier_option_instruments:delete', 'Delete equity generic barrier option instruments');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::fx_barrier_option_instruments:read',         'View fx barrier option instruments');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::fx_barrier_option_instruments:write',        'Create and modify fx barrier option instruments');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::fx_barrier_option_instruments:delete',       'Delete fx barrier option instruments');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::fx_digital_option_instruments:read',         'View fx digital option instruments');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::fx_digital_option_instruments:write',        'Create and modify fx digital option instruments');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::fx_digital_option_instruments:delete',       'Delete fx digital option instruments');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::fx_forward_instruments:read',                'View fx forward instruments');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::fx_forward_instruments:write',               'Create and modify fx forward instruments');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::fx_forward_instruments:delete',              'Delete fx forward instruments');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::fx_pairwise_variance_swap_instruments:read',  'View fx pairwise variance swap instruments');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::fx_pairwise_variance_swap_instruments:write', 'Create and modify fx pairwise variance swap instruments');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::fx_pairwise_variance_swap_instruments:delete','Delete fx pairwise variance swap instruments');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::fx_vanilla_option_instruments:read',         'View fx vanilla option instruments');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::fx_vanilla_option_instruments:write',        'Create and modify fx vanilla option instruments');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::fx_vanilla_option_instruments:delete',       'Delete fx vanilla option instruments');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::fx_variance_swap_instruments:read',          'View fx variance swap instruments');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::fx_variance_swap_instruments:write',         'Create and modify fx variance swap instruments');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::fx_variance_swap_instruments:delete',        'Delete fx variance swap instruments');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::inflation_swap_instruments:read',            'View inflation swap instruments');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::inflation_swap_instruments:write',           'Create and modify inflation swap instruments');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::inflation_swap_instruments:delete',          'Delete inflation swap instruments');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::instrument_barriers:read',                         'View instrument barriers');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::instrument_barriers:write',                        'Create and modify instrument barriers');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::instrument_barriers:delete',                       'Delete instrument barriers');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::instrument_barrier_levels:read',                         'View instrument barrier levels');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::instrument_barrier_levels:write',                        'Create and modify instrument barrier levels');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::instrument_barrier_levels:delete',                       'Delete instrument barrier levels');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::instrument_values:read',                         'View instrument values');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::instrument_values:write',                        'Create and modify instrument values');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::instrument_values:delete',                       'Delete instrument values');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::cbo_structures:read',                         'View CBO structures');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::cbo_structures:write',                        'Create and modify CBO structures');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::cbo_structures:delete',                       'Delete CBO structures');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::cbo_tranches:read',                         'View CBO tranches');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::cbo_tranches:write',                        'Create and modify CBO tranches');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::cbo_tranches:delete',                       'Delete CBO tranches');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::cbo_basket_members:read',                         'View CBO basket members');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::cbo_basket_members:write',                        'Create and modify CBO basket members');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::cbo_basket_members:delete',                       'Delete CBO basket members');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::instrument_underlyings:read',                         'View instrument underlyings');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::instrument_underlyings:write',                        'Create and modify instrument underlyings');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::instrument_underlyings:delete',                       'Delete instrument underlyings');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::instrument_option_exercise_fees:read',       'View instrument option exercise fees');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::instrument_option_exercise_fees:write',      'Create and modify instrument option exercise fees');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::instrument_option_exercise_fees:delete',     'Delete instrument option exercise fees');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::instrument_option_exercise_prices:read',     'View instrument option exercise prices');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::instrument_option_exercise_prices:write',    'Create and modify instrument option exercise prices');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::instrument_option_exercise_prices:delete',   'Delete instrument option exercise prices');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::instrument_option_payment_dates:read',       'View instrument option payment dates');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::instrument_option_payment_dates:write',      'Create and modify instrument option payment dates');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::instrument_option_payment_dates:delete',     'Delete instrument option payment dates');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::generated_schedule_dates:read',             'View generated schedule dates');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::generated_schedule_dates:write',            'Create and modify generated schedule dates');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::generated_schedule_dates:delete',           'Delete generated schedule dates');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::generated_schedules:read',                  'View generated schedules');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::generated_schedules:write',                 'Create and modify generated schedules');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::generated_schedules:delete',                'Delete generated schedules');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::instrument_option_premiums:read',            'View instrument option premiums');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::instrument_option_premiums:write',           'Create and modify instrument option premiums');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::instrument_option_premiums:delete',          'Delete instrument option premiums');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::instrument_options:read',                    'View instrument options');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::instrument_options:write',                   'Create and modify instrument options');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::instrument_options:delete',                  'Delete instrument options');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::instrument_schedule_dates:read',             'View instrument schedule dates');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::instrument_schedule_dates:write',            'Create and modify instrument schedule dates');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::instrument_schedule_dates:delete',           'Delete instrument schedule dates');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::instrument_schedules:read',                  'View instrument schedules');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::instrument_schedules:write',                 'Create and modify instrument schedules');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::instrument_schedules:delete',                'Delete instrument schedules');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::instrument_strikes:read',                    'View instrument strikes');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::instrument_strikes:write',                   'Create and modify instrument strikes');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::instrument_strikes:delete',                  'Delete instrument strikes');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::instruments:read',                           'View trading instruments');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::instruments:write',                          'Create and modify trading instruments');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::instruments:delete',                         'Delete trading instruments');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::knock_out_swap_instruments:read',            'View knock out swap instruments');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::knock_out_swap_instruments:write',           'Create and modify knock out swap instruments');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::knock_out_swap_instruments:delete',          'Delete knock out swap instruments');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::lifecycle_events:read',                      'View lifecycle events');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::lifecycle_events:write',                     'Create and modify lifecycle events');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::lifecycle_events:delete',                    'Delete lifecycle events');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::long_short_types:read',                      'View long short types');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::long_short_types:write',                     'Create and modify long short types');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::long_short_types:delete',                    'Delete long short types');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::moment_types:read',                          'View moment types');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::moment_types:write',                         'Create and modify moment types');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::moment_types:delete',                        'Delete moment types');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::option_types:read',                          'View option types');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::option_types:write',                         'Create and modify option types');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::option_types:delete',                        'Delete option types');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::scripts:read',                             'View scripts');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::scripts:write',                            'Create and modify scripts');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::scripts:delete',                           'Delete scripts');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::script_variants:read',                     'View script variants');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::script_variants:write',                    'Create and modify script variants');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::script_variants:delete',                   'Delete script variants');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::script_results:read',                      'View script results');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::script_results:write',                     'Create and modify script results');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::script_results:delete',                    'Delete script results');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::script_calibrations:read',                 'View script calibrations');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::script_calibrations:write',                'Create and modify script calibrations');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::script_calibrations:delete',               'Delete script calibrations');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::script_calibration_strikes:read',          'View script calibration strikes');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::script_calibration_strikes:write',         'Create and modify script calibration strikes');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::script_calibration_strikes:delete',        'Delete script calibration strikes');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::script_coarsenings:read',                  'View script coarsenings');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::script_coarsenings:write',                 'Create and modify script coarsenings');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::script_coarsenings:delete',                'Delete script coarsenings');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::script_inputs:read',                       'View script inputs');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::script_inputs:write',                      'Create and modify script inputs');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::script_inputs:delete',                     'Delete script inputs');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::script_input_codes:read',                  'View script input codes');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::script_input_codes:write',                 'Create and modify script input codes');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::script_input_codes:delete',                'Delete script input codes');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::script_twin_inputs:read',                       'View script twin inputs');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::script_twin_inputs:write',                      'Create and modify script twin inputs');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::script_twin_inputs:delete',                     'Delete script twin inputs');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::party_role_types:read',                      'View party role types');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::party_role_types:write',                     'Create and modify party role types');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::party_role_types:delete',                    'Delete party role types');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::payoff_types:read',                          'View payoff types');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::payoff_types:write',                         'Create and modify payoff types');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::payoff_types:delete',                        'Delete payoff types');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::price_types:read',                           'View price types');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::price_types:write',                          'Create and modify price types');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::price_types:delete',                         'Delete price types');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::rate_instruments:read',                      'View rate instruments');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::rate_instruments:write',                     'Create and modify rate instruments');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::rate_instruments:delete',                    'Delete rate instruments');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::range_bounds:read',                         'View range bounds');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::range_bounds:write',                        'Create and modify range bounds');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::range_bounds:delete',                       'Delete range bounds');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::return_types:read',                          'View return types');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::return_types:write',                         'Create and modify return types');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::return_types:delete',                        'Delete return types');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::scripted_instruments:read',                  'View scripted instruments');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::scripted_instruments:write',                 'Create and modify scripted instruments');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::scripted_instruments:delete',                'Delete scripted instruments');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::settlement_types:read',                      'View settlement types');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::settlement_types:write',                     'Create and modify settlement types');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::settlement_types:delete',                    'Delete settlement types');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::structure_kinds:read',                       'View structure kinds');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::structure_kinds:write',                      'Create and modify structure kinds');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::structure_kinds:delete',                     'Delete structure kinds');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::structure_templates:read',                   'View structure templates');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::structure_templates:write',                  'Create and modify structure templates');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::structure_templates:delete',                 'Delete structure templates');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::structure_template_roles:read',              'View structure template roles');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::structure_template_roles:write',             'Create and modify structure template roles');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::structure_template_roles:delete',            'Delete structure template roles');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::scripted_parameters:read',                         'View scripted parameters');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::scripted_parameters:write',                        'Create and modify scripted parameters');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::scripted_parameters:delete',                       'Delete scripted parameters');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::scripted_parameter_values:read',                         'View scripted parameter values');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::scripted_parameter_values:write',                        'Create and modify scripted parameter values');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::scripted_parameter_values:delete',                       'Delete scripted parameter values');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::structure_members:read',                       'View structure members');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::structure_members:write',                      'Link a trade into a structure');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::structure_members:delete',                     'Unlink a trade from a structure');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::structures:read',                            'View structures');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::structures:write',                           'Create structures');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::structures:delete',                          'Delete structures');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::swap_leg_amounts:read',                           'View swap leg amounts');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::swap_leg_amounts:write',                          'Create and modify swap leg amounts');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::swap_leg_amortizations:read',                     'View swap leg amortizations');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::swap_leg_amortizations:write',                    'Create and modify swap leg amortizations');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::swap_leg_amortizations:delete',                   'Delete swap leg amortizations');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::swap_leg_amounts:delete',                         'Delete swap leg amounts');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::swap_leg_indexings:read',                        'View swap leg indexings');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::swap_leg_indexings:write',                       'Create and modify swap leg indexings');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::swap_leg_indexings:delete',                      'Delete swap leg indexings');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::swap_leg_rates:read',                             'View swap leg rates');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::swap_leg_rates:write',                            'Create and modify swap leg rates');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::swap_leg_rates:delete',                           'Delete swap leg rates');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::swap_legs:read',                             'View swap legs');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::swap_legs:write',                            'Create and modify swap legs');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::swap_legs:delete',                           'Delete swap legs');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::swaption_instruments:read',                  'View swaption instruments');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::swaption_instruments:write',                 'Create and modify swaption instruments');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::swaption_instruments:delete',                'Delete swaption instruments');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::trade_id_types:read',                        'View trade id types');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::trade_id_types:write',                       'Create and modify trade id types');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::trade_id_types:delete',                      'Delete trade id types');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::trade_identifiers:read',                     'View trade identifiers');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::trade_identifiers:write',                    'Create and modify trade identifiers');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::trade_identifiers:delete',                   'Delete trade identifiers');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::trade_products:read',                        'View the products trades were booked as');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::trade_products:write',                       'Record the products trades were booked as');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::trade_products:delete',                      'Delete the products trades were booked as');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::basket_swap_periods:read',                      'View basket swap periods');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::basket_swap_periods:write',                     'Create and modify basket swap periods');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::basket_swap_periods:delete',                    'Delete basket swap periods');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::structure_identifiers:read',                   'View structure identifiers');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::structure_identifiers:write',                  'Create and modify structure identifiers');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::structure_identifiers:delete',                 'Delete structure identifiers');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::trade_link_types:read',                      'View trade link types');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::trade_link_types:write',                     'Create and modify trade link types');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::trade_link_types:delete',                    'Delete trade link types');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::trade_links:read',                           'View trade links');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::trade_links:write',                          'Create and modify trade links');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::trade_links:delete',                         'Delete trade links');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::trade_party_roles:read',                     'View trade party roles');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::trade_party_roles:write',                    'Create and modify trade party roles');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::trade_party_roles:delete',                   'Delete trade party roles');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::trade_bookings:read',                        'View trade bookings');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::trade_bookings:write',                       'Create and modify trade bookings');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::trade_bookings:delete',                      'Delete trade bookings');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::trade_states:read',                          'View trade states');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::trade_states:write',                         'Create and modify trade states');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::trade_states:delete',                        'Delete trade states');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::trade_authorisation_requests:read',         'View trade authorisation requests');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::trade_authorisation_requests:write',        'Create and modify trade authorisation requests');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::trade_authorisation_requests:delete',       'Delete trade authorisation requests');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::trade_summaries:read',                       'View the trade summary');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::trade_additional_fields:read',               'View trade additional fields');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::trade_additional_fields:write',              'Create and modify trade additional fields');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::trade_additional_fields:delete',             'Delete trade additional fields');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::trade_portfolios:read',                      'View trade portfolios');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::trade_portfolios:write',                     'Create and modify trade portfolios');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::trade_portfolios:delete',                    'Delete trade portfolios');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::product_types:read',                          'View product types');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::product_types:write',                         'Create and modify product types');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::product_types:delete',                        'Delete product types');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::product_type_asset_classes:read',   'View product type markets');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::product_type_asset_classes:write',  'Create and modify product type markets');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::product_type_asset_classes:delete', 'Delete product type markets');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::draft_reasons:read',   'View draft reasons');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::draft_reasons:write',  'Create and modify draft reasons');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::draft_reasons:delete', 'Delete draft reasons');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::trades:read',                                'View trades');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::trades:write',                               'Create and modify trades');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::trades:write_service_origin', 'Write a trade that states a service origin, such as the synthetic population or the ORE import');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::trades:delete',                              'Delete trades');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::vanilla_swap_instruments:read',              'View vanilla swap instruments');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::vanilla_swap_instruments:write',             'Create and modify vanilla swap instruments');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::vanilla_swap_instruments:delete',            'Delete vanilla swap instruments');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::*', 'Full access to all trading operations');

    -- =============================================================================
    -- Compute Component Permissions
    -- =============================================================================

    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'compute::apps:read',     'View compute applications');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'compute::apps:write',    'Register and update compute applications');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'compute::apps:delete',   'Remove compute applications');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'compute::app_versions:read',   'View Register and update compute application versions');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'compute::app_versions:write',  'Register and update compute application versions');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'compute::app_versions:delete', 'Remove compute application versions');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'compute::app_defaults:read',   'View the app version a tenant runs for each compute application');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'compute::app_defaults:write',  'Set the app version a tenant runs for each compute application');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'compute::app_defaults:delete', 'Remove a tenant default app version');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'compute::app_version_expected_changes:read',   'View the changes an app version is expected to make to a run''s figures');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'compute::app_version_expected_changes:write',  'State a change an app version is expected to make');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'compute::app_version_expected_changes:delete', 'Remove an expected change of an app version');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'compute::app_version_platforms:read',   'View Bind compute application versions to platforms');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'compute::app_version_platforms:write',  'Bind compute application versions to platforms');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'compute::app_version_platforms:delete', 'Unbind compute application versions from platforms');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'compute::platforms:read',   'View Register and update compute platforms');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'compute::platforms:write',  'Register and update compute platforms');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'compute::platforms:delete', 'Remove compute platforms');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'compute::batches:read',  'View compute batch jobs');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'compute::batches:write', 'Submit and manage compute batch jobs');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'compute::batches:delete', 'Remove compute batch jobs');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'compute::results:read',   'View Record compute job outcomes');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'compute::results:write',  'Record compute job outcomes');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'compute::results:delete', 'Remove compute job results');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'compute::workunits:read',   'View and update compute workunits');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'compute::workunits:write',  'Create and update compute workunits');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'compute::workunits:delete', 'Remove compute workunits');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'compute::hosts:read',    'View compute hosts');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'compute::hosts:write',   'Register and update compute hosts');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'compute::hosts:delete',  'Remove compute hosts');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'compute::*', 'Full access to all compute operations');

    -- =============================================================================
    -- Telemetry Component Permissions
    -- =============================================================================

    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'telemetry::logs:write',    'Write telemetry log entries');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'telemetry::logs:read',     'Read telemetry log entries');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'telemetry::samples:write', 'Write service/NATS health samples');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'telemetry::samples:read',  'Read service/NATS health samples');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'telemetry::*', 'Full access to all telemetry operations');

    -- =============================================================================
    -- Synthetic Component Permissions
    -- =============================================================================

    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'synthetic::*', 'Full access to all synthetic data operations');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'synthetic::market_data_generation_configs:read',   'View market data generation configs');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'synthetic::market_data_generation_configs:write',  'Create and modify market data generation configs');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'synthetic::market_data_generation_configs:delete', 'Delete market data generation configs');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'synthetic::feeds:run',   'Start and stop synthetic feeds');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'synthetic::fx_spot_generation_configs:read',   'View FX spot generation configs');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'synthetic::fx_spot_generation_configs:write',  'Create and modify a vendor''s view of a latent FX volatility surface');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'synthetic::fx_spot_generation_configs:delete', 'Delete FX spot generation configs');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'synthetic::gmm_components:read',   'View GMM components');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'synthetic::gmm_components:write',  'Create and modify GMM components');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'synthetic::gmm_components:delete', 'Delete GMM components');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'synthetic::fx_spot_fixing_items:read',   'View the FX fixings a feed may start from');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'synthetic::fx_spot_fixing_items:write',  'Create and modify the FX fixings a feed may start from');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'synthetic::fx_spot_fixing_items:delete', 'Delete the FX fixings a feed may start from');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'synthetic::variance_calibration_inputs:read',   'View variance calibration inputs');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'synthetic::variance_calibration_inputs:write',  'Create and modify variance calibration inputs');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'synthetic::variance_calibration_inputs:delete', 'Delete variance calibration inputs');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'synthetic::variance_calibration_input_points:read',   'View variance calibration input points');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'synthetic::variance_calibration_input_points:write',  'Create and modify variance calibration input points');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'synthetic::variance_calibration_input_points:delete', 'Delete variance calibration input points');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'synthetic::vol_contributors:read',   'View the vendors'' noise profiles over the latent volatility surfaces');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'synthetic::vol_contributors:write',  'Create and modify a vendor''s noise profile over a kind of latent volatility surface');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'synthetic::vol_contributors:delete', 'Delete a vendor''s noise profile over a kind of latent volatility surface');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'synthetic::stopped_feed_nodes:read',   'View the feed nodes an operator stopped');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'synthetic::stopped_feed_nodes:write',  'Record a stopped feed node');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'synthetic::stopped_feed_nodes:delete', 'Remove a stopped feed node');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'synthetic::fx_vol_surface_feeds:read',   'View the vendors'' views of the latent FX volatility surfaces');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'synthetic::fx_vol_surface_feeds:write',  'Create and modify a vendor''s view of a latent FX volatility surface');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'synthetic::fx_vol_surface_feeds:delete', 'Delete a vendor''s view of a latent FX volatility surface');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'synthetic::fx_vol_surface_feed_expiries:read',   'View the vendors'' views of the latent FX volatility surfaces');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'synthetic::fx_vol_surface_feed_expiries:write',  'Create and modify a vendor''s view of a latent FX volatility surface');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'synthetic::fx_vol_surface_feed_expiries:delete', 'Delete a vendor''s view of a latent FX volatility surface');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'synthetic::fx_vol_views:read',   'View the vendors'' views of the latent FX volatility surfaces');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'synthetic::fx_vol_views:write',  'Create and modify a vendor''s view of a latent FX volatility surface');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'synthetic::fx_vol_views:delete', 'Delete a vendor''s view of a latent FX volatility surface');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'synthetic::cap_floor_vol_surface_feeds:read', 'View the latent cap and floor volatility surfaces');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'synthetic::cap_floor_vol_surface_feeds:write', 'Create and modify a latent cap and floor volatility surface');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'synthetic::cap_floor_vol_surface_feeds:delete', 'Delete a latent cap and floor volatility surface');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'synthetic::cap_floor_vol_views:read', 'View the vendors'' views of the latent cap and floor volatility surfaces');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'synthetic::cap_floor_vol_views:write', 'Create and modify a vendor''s view of a latent cap and floor volatility surface');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'synthetic::cap_floor_vol_views:delete', 'Delete a vendor''s view of a latent cap and floor volatility surface');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'synthetic::swaption_vol_surface_feeds:read', 'View the latent swaption volatility surfaces');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'synthetic::swaption_vol_surface_feeds:write', 'Create and modify a latent swaption volatility surface');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'synthetic::swaption_vol_surface_feeds:delete', 'Delete a latent swaption volatility surface');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'synthetic::swaption_vol_views:read', 'View the vendors'' views of the latent swaption volatility surfaces');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'synthetic::swaption_vol_views:write', 'Create and modify a vendor''s view of a latent swaption volatility surface');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'synthetic::swaption_vol_views:delete', 'Delete a vendor''s view of a latent swaption volatility surface');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'synthetic::variance_calibrations:read',   'View variance calibrations');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'synthetic::variance_calibrations:write',  'Create and modify variance calibrations');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'synthetic::variance_calibrations:delete', 'Delete variance calibrations');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'synthetic::variance_calibrations:review', 'Approve or reject proposed variance calibrations');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'synthetic::ir_curve_generation_configs:read',   'View IR curve generation configs');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'synthetic::ir_curve_generation_configs:write',  'Create and modify IR curve generation configs');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'synthetic::ir_curve_generation_configs:delete', 'Delete IR curve generation configs');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'synthetic::ir_curve_template_entries:read',   'View IR curve template entries');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'synthetic::ir_curve_template_entries:write',  'Create and modify IR curve template entries');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'synthetic::ir_curve_template_entries:delete', 'Delete IR curve template entries');

    -- =============================================================================
    -- Workflow Component Permissions
    -- =============================================================================
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'workflow::workflow_instances:read',   'View workflow instances');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'workflow::workflow_instances:write',  'Create and modify workflow instances');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'workflow::workflow_instances:delete', 'Delete workflow instances');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'workflow::workflow_steps:read',       'View workflow steps');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'workflow::workflow_steps:write',      'Create and modify workflow steps');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'workflow::workflow_steps:delete',     'Delete workflow steps');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'workflow::*', 'Full access to all workflow operations');

    -- =============================================================================
    -- ORE Component Permissions
    -- =============================================================================
    -- The ORE import service's own wildcard. Its role holds it as every service
    -- holds its component's wildcard.
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'ore::*', 'Full access to all ORE import operations');

    -- =============================================================================
    -- Market Data Component Permissions
    -- =============================================================================
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'marketdata::market_series:read',                 'View market data series');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'marketdata::publications:read',                  'View the acts of publishing and the sets they moved');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'marketdata::build_messages:read',                'View the messages of the builds of produced objects');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'marketdata::market_series:write',                'Create and modify market data series');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'marketdata::market_series:delete',               'Delete market data series');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'marketdata::market_observations:read',           'View market data observations');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'marketdata::market_observations:write',          'Create and modify market data observations');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'marketdata::market_observations:delete',         'Delete market data observations');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'marketdata::market_scenario_values:read',      'View the scenarios a run generated');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'marketdata::market_scenario_values:write',     'Store the scenarios a run generated');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'marketdata::market_scenario_values:delete',    'Delete stored scenarios');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'marketdata::market_calibration_values:read',   'View the calibration of the market a run built');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'marketdata::market_calibration_values:write',  'Store the calibration of the market a run built');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'marketdata::market_calibration_values:delete', 'Delete stored calibrations');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'marketdata::market_input_values:read',         'View the market data a run read');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'marketdata::market_input_values:write',        'Store the market data a run read');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'marketdata::market_input_values:delete',       'Delete stored run market data');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'marketdata::market_fixings:read',                'View market data fixings');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'marketdata::market_fixings:write',               'Create and modify market data fixings');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'marketdata::market_fixings:delete',              'Delete market data fixings');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'marketdata::party_fixings:read',                 'View the fixings a party stated, with their reasons and explanations');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'marketdata::party_fixings:state',                'State a fixing for a party, for a second person to authorise');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'marketdata::party_fixing_withdrawals:read',      'View the withdrawals of a party''s fixings, with their reasons and explanations');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'marketdata::providers:read',  'View providers');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'marketdata::providers:write', 'Create and modify providers');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'marketdata::providers:delete', 'Delete providers');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'marketdata::providers:accept_terms', 'Accept the terms of a provider, so its data may be fetched');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'marketdata::adapters:read',  'View adapters');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'marketdata::suppliers:read',  'View suppliers');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'marketdata::sessions:read',  'View market data sessions');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'marketdata::sessions:write', 'Create and modify market data sessions');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'marketdata::sessions:delete', 'Delete market data sessions');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'marketdata::feeds:read',  'View market data feeds');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'marketdata::feeds:write', 'Create and modify market data feeds');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'marketdata::feeds:delete', 'Delete market data feeds');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'marketdata::feed_scopes:read',  'View feed scopes');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'marketdata::feed_scopes:write', 'Create and modify feed scopes');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'marketdata::feed_scopes:delete', 'Delete feed scopes');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'marketdata::market_data_vendor_instruments:read',  'View market data vendor instruments');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'marketdata::market_data_vendor_instruments:write', 'Create and modify market data vendor instruments');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'marketdata::market_data_vendor_instruments:delete', 'Delete market data vendor instruments');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'marketdata::market_data_mappings:read',  'View market data mappings');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'marketdata::market_data_mappings:write', 'Create and modify market data mappings');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'marketdata::market_data_mappings:delete', 'Delete market data mappings');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'marketdata::subscriptions:read',  'View market data subscriptions');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'marketdata::subscriptions:write', 'Create and modify market data subscriptions');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'marketdata::subscriptions:delete', 'Delete market data subscriptions');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'marketdata::routes:read',  'View market data routes');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'marketdata::routes:write', 'Create and modify market data routes');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'marketdata::routes:delete', 'Delete market data routes');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'marketdata::composite_inputs:read',  'View composite inputs');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'marketdata::composite_inputs:write', 'Create and modify composite inputs');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'marketdata::composite_inputs:delete', 'Delete composite inputs');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'marketdata::composites:read',  'View composites');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'marketdata::composites:write', 'Create and modify composites');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'marketdata::composites:delete', 'Delete composites');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'marketdata::bills:read', 'View market data bills');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'marketdata::rate_card_components:read',  'View rate card components');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'marketdata::rate_card_components:write', 'Create and modify rate card components');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'marketdata::rate_card_components:delete', 'Delete rate card components');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'marketdata::delivery_counts:read',  'View delivery counts');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'marketdata::delivery_counts:write', 'Create and modify delivery counts');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'marketdata::delivery_counts:delete', 'Delete delivery counts');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'marketdata::demand_intervals:read',  'View demand intervals');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'marketdata::demand_intervals:write', 'Create and modify demand intervals');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'marketdata::demand_intervals:delete', 'Delete demand intervals');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'marketdata::subscription_intervals:read',  'View subscription intervals');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'marketdata::subscription_intervals:write', 'Create and modify subscription intervals');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'marketdata::subscription_intervals:delete', 'Delete subscription intervals');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'marketdata::market_series_asset_classes:read',   'View Assign asset classes to market data series');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'marketdata::market_series_asset_classes:write',  'Assign asset classes to market data series');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'marketdata::market_series_asset_classes:delete', 'Remove asset classes from market data series');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'marketdata::observation_lineages:read',          'View observation lineages');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'marketdata::observation_lineages:write',         'Create and modify observation lineages');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'marketdata::observation_lineages:delete',        'Delete observation lineages');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'marketdata::series_classification_rules:read',   'View series classification rules');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'marketdata::series_classification_rules:write',  'Create and modify series classification rules');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'marketdata::series_classification_rules:delete', 'Delete series classification rules');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'marketdata::series_identity_shapes:read',        'View the identity shape of each market series family');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'marketdata::series_identity_shapes:write',       'Create and modify the identity shape of a market series family');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'marketdata::series_identity_shapes:delete',      'Delete the identity shape of a market series family');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'marketdata::series_identity_shape_entries:read',  'View the fields each identity shape requires and forbids');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'marketdata::series_identity_shape_entries:write', 'Create and modify the fields an identity shape requires and forbids');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'marketdata::series_identity_shape_entries:delete','Delete a field an identity shape requires or forbids');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'marketdata::observations:read',                  'Export every market data series, observation and fixing as ORE files');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'marketdata::import:write',                       'Import ORE market data and fixings files');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'marketdata::crm:read',                           'Read cross rates derived from live market data');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'marketdata::curve_bootstrap:compute',            'Bootstrap a curve and return it without storing it');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'marketdata::curve_bootstrap:republish',          'Bootstrap a curve and store its output series');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'marketdata::curve_bootstrap:publish',            'Ask for a curve publish, and publish an approved one');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'marketdata::curve_publishes:read',                'View the subject a curve publish request names, and the record of its publication');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'marketdata::fx_forward_publishes:read',           'View the subject an FX forward publish request names, and the record of its publication');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'marketdata::fx_forward_publish_points:read',      'View the tenors of a published FX forward set: dates, discount factors, forwards and points');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'marketdata::fx_forward_publish_spots:read',       'View the spot observations a published FX forward set read');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'marketdata::fx_vol_surface:calibrate',           'Calibrate an FX volatility surface blueprint and store its candidate');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'marketdata::fx_vol_surface:publish',             'Ask for a calibrated FX volatility surface to be published, and publish an approved one');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'marketdata::fx_vol_surface_publishes:read',       'View the subject an FX volatility surface publish request names, and the record of its publication');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'marketdata::fx_vol_surface_calibrations:read',     'View the candidate an FX volatility surface calibration wrote and its checks');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'marketdata::ir_curve_candidates:read',     'View the candidate an interest rate curve bootstrap wrote and its checks');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'marketdata::ir_vol_surface:calibrate',            'Calibrate an interest rate volatility surface blueprint and store its candidate');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'marketdata::ir_vol_surface_calibrations:read',     'View the candidate an interest rate volatility surface calibration wrote and its checks');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'marketdata::ir_vol_surface:publish',             'Ask for a calibrated interest rate volatility surface to be published, and publish an approved one');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'marketdata::ir_vol_surface_publishes:read',       'View the subject an interest rate volatility surface publish request names, and the record of its publication');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'marketdata::surface_resolution:record',          'Record and withdraw how a party resolves a finding of a volatility surface');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'marketdata::surface_resolutions:read',           'View the resolutions of the findings of a volatility surface, and who recorded each one and why');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'marketdata::*', 'Full access to all market data operations');

    -- =============================================================================
    -- Analytics Permissions
    -- =============================================================================
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'analytics::pricing_engine_types:read',   'View pricing engine types');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'analytics::pricing_engine_types:write',  'Create and modify pricing engine types');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'analytics::pricing_engine_types:delete', 'Delete pricing engine types');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'analytics::pricing_model_engine_pairs:read',   'View pricing model engine pairs');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'analytics::pricing_model_engine_pairs:write',  'Create and modify pricing model engine pairs');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'analytics::pricing_model_engine_pairs:delete', 'Delete pricing model engine pairs');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'analytics::pricing_pair_settings:read',   'View pricing pair settings');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'analytics::pricing_models:read',   'View pricing models');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'analytics::pricing_methods:read',   'View pricing methods');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'analytics::sensitivity_templates:read',   'View sensitivity templates');
    -- The two lookups a sensitivity template names. Their screens are not built,
    -- so nobody is granted the writes; the handlers check the codes, so the codes
    -- are seeded for the roles that will hold them.
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'analytics::sensitivity_methods:read',   'View sensitivity methods');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'analytics::sensitivity_methods:write',  'Create and modify sensitivity methods');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'analytics::sensitivity_methods:delete', 'Delete sensitivity methods');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'analytics::sensitivity_asset_classes:read',   'View sensitivity asset classes');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'analytics::sensitivity_asset_classes:write',  'Create and modify sensitivity asset classes');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'analytics::sensitivity_asset_classes:delete', 'Delete sensitivity asset classes');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'analytics::pricing_pair_settings:write',  'Create and modify pricing pair settings');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'analytics::pricing_models:write',  'Create and modify pricing models');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'analytics::pricing_methods:write',  'Create and modify pricing methods');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'analytics::sensitivity_templates:write',  'Create and modify sensitivity templates');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'analytics::pricing_pair_settings:delete', 'Delete pricing pair settings');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'analytics::pricing_models:delete', 'Delete pricing models');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'analytics::pricing_methods:delete', 'Delete pricing methods');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'analytics::sensitivity_templates:delete', 'Delete sensitivity templates');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'analytics::stress_shift_families:read', 'View stress shift families');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'analytics::stress_shift_families:write', 'Create and modify stress shift families');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'analytics::stress_shift_families:delete', 'Delete stress shift families');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'analytics::shift_types:read', 'View shift types');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'analytics::shift_types:write', 'Create and modify shift types');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'analytics::shift_types:delete', 'Delete shift types');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'analytics::todays_market_collection_kinds:read', 'View today''s market collection kinds');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'analytics::todays_market_collection_kinds:write', 'Create and modify today''s market collection kinds');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'analytics::todays_market_collection_kinds:delete', 'Delete today''s market collection kinds');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'analytics::pricing_model_configs:read',   'View pricing model configurations');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'analytics::pricing_model_configs:write',  'Create and modify pricing model configurations');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'analytics::pricing_model_configs:delete', 'Delete pricing model configurations');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'analytics::pricing_model_products:read',   'View pricing model products');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'analytics::pricing_model_products:write',  'Create and modify pricing model products');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'analytics::pricing_model_products:delete', 'Delete pricing model products');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'analytics::pricing_model_product_parameters:read',   'View pricing model product parameters');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'analytics::pricing_model_product_parameters:write',  'Create and modify pricing model product parameters');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'analytics::pricing_model_product_parameters:delete', 'Delete pricing model product parameters');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'analytics::*', 'Full access to all analytics operations');

    -- =============================================================================
    -- Storage Component Permissions
    -- =============================================================================

    -- Object storage. One code per operation, and a read is never the same code
    -- as a write. Buckets are the caller's concern: there is no per-bucket code
    -- and no bucket name in this file, so the server holds no list to fall
    -- behind.
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'storage::objects:read',   'Read and list stored objects');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'storage::objects:write',  'Create and replace stored objects');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'storage::objects:delete', 'Delete stored objects');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'storage::*', 'Full access to all storage operations');

    -- =============================================================================
    -- Inbox Component Permissions
    -- =============================================================================

    -- Approval requests and their lookups. Deciding a request of a kind needs
    -- the permission the kind names, not one of these.
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'inbox::approval_kinds:read',            'Read and list approval kinds');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'inbox::approval_kinds:write',           'Create and update approval kinds');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'inbox::approval_kinds:delete',          'Delete approval kinds');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'inbox::approval_kind_parts:read',       'Read and list the parts of approval kinds');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'inbox::approval_kind_parts:write',      'Create and update the parts of approval kinds');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'inbox::approval_kind_parts:delete',     'Delete the parts of approval kinds');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'inbox::approval_request_states:read',   'Read and list approval request states');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'inbox::approval_request_states:write',  'Create and update approval request states');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'inbox::approval_request_states:delete', 'Delete approval request states');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'inbox::approval_decision_types:read',   'Read and list approval decision types');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'inbox::approval_decision_types:write',  'Create and update approval decision types');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'inbox::approval_decision_types:delete', 'Delete approval decision types');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'inbox::approval_parts:read',        'Read and list approval parts');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'inbox::approval_parts:write',       'Create and update approval parts');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'inbox::approval_parts:delete',      'Delete approval parts');
    -- The reasons a decider parks a request with. The read is the decision
    -- panel's, so Member holds it; the writes are the tenant administrator's.
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'inbox::hold_reasons:read',            'Read and list hold reasons');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'inbox::hold_reasons:write',           'Create and update hold reasons');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'inbox::hold_reasons:delete',          'Delete hold reasons');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'inbox::approval_policies:read',     'Read and list approval policies');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'inbox::approval_policies:write',    'Create and update approval policies');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'inbox::approval_policies:delete',   'Delete approval policies');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'inbox::approval_request_parts:read', 'Read and list approval request parts');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'inbox::approval_request_parts:write', 'Create and update approval request parts');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'inbox::approval_request_parts:delete', 'Delete approval request parts');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'inbox::approvals:decide_controller', 'Decide approval requests as Controller');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'inbox::approvals:decide_finance', 'Decide approval requests as Finance');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'inbox::approvals:decide_market_risk', 'Decide approval requests as Market Risk');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'inbox::approvals:set_mode', 'Turn auto-approval on or off for the tenant');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'inbox::approvals:decide_operations', 'Decide approval requests as Operations');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'inbox::approval_requests:read',         'Read and list approval requests');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'inbox::approval_requests:write',        'Create and update approval requests');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'inbox::approval_requests:delete',       'Delete approval requests');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'inbox::approval_decisions:read',        'Read and list approval decisions');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'inbox::approval_decisions:write',       'Create and update approval decisions');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'inbox::approval_decisions:delete',      'Delete approval decisions');

    -- Notifications and their lookups. A person reads their own notifications
    -- through the service, which scopes them to the person, not through these.
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'inbox::notification_kinds:read',         'Read and list notification kinds');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'inbox::notification_kinds:write',        'Create and update notification kinds');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'inbox::notification_kinds:delete',       'Delete notification kinds');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'inbox::notification_channels:read',      'Read and list notification channels');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'inbox::notification_channels:write',     'Create and update notification channels');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'inbox::notification_channels:delete',    'Delete notification channels');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'inbox::notifications:read',              'Read and list notifications');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'inbox::notifications:write',             'Create and update notifications');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'inbox::notifications:delete',            'Delete notifications');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'inbox::notification_arguments:read',     'Read and list notification arguments');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'inbox::notification_arguments:write',    'Create and update notification arguments');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'inbox::notification_arguments:delete',   'Delete notification arguments');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'inbox::notification_recipients:read',    'Read and list notification recipients');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'inbox::notification_recipients:write',   'Create and update notification recipients');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'inbox::notification_recipients:delete',  'Delete notification recipients');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'inbox::notification_deliveries:read',    'Read and list notification deliveries');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'inbox::notification_deliveries:write',   'Create and update notification deliveries');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'inbox::notification_deliveries:delete',  'Delete notification deliveries');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'inbox::notification_preferences:read',   'Read and list notification preferences');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'inbox::notification_preferences:write',  'Create and update notification preferences');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'inbox::notification_preferences:delete', 'Delete notification preferences');

    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'inbox::*', 'Full access to all inbox operations');

    -- =============================================================================
    -- Global Wildcard Permission
    -- =============================================================================

    -- Wildcard permission (superuser)
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), '*', 'Full access to all operations');

    -- Read codes of resources that have no write code. Every generated read
    -- checks its resource's read code, so each needs one to be grantable.
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'dq::lei_bic:read', 'View lei BIC mappings');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'dq::lei_entities:read', 'View lei entities');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'dq::lei_relationships:read', 'View lei relationships');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'dq::report_definitions:read', 'View report definitions');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'iam::account_statuses:read', 'View account statuses');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'iam::account_types:read', 'View Trading account types');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'iam::tenant_statuses:read', 'View tenant statuses');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'iam::tenant_types:read', 'View tenant types');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'inbox::delivery_outcome_types:read', 'View delivery outcome types');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::tenor_convention_resolutions:read', 'View tenor convention resolutions');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::tenor_convention_resolutions:write', 'Add and change tenor convention resolutions');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'refdata::tenor_convention_resolutions:delete', 'Remove tenor convention resolutions');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'synthetic::folders:read', 'View folders');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'synthetic::market_data_providers:read', 'View market data providers');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'synthetic::ir_curve_generation_config_process_parameter_values:read', 'View ir curve generation config process parameter values');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'synthetic::yield_curve_process_parameter_definitions:read', 'View yield curve process parameter definitions');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'synthetic::yield_curve_process_types:read', 'View yield curve process types');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'synthetic::ir_curve_index_families:read', 'View IR curve index families');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::booking_nature_types:read', 'View booking nature types');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::booking_nature_types:write', 'Create and modify booking nature types');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::booking_nature_types:delete', 'Delete booking nature types');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::counterparty_scope_types:read', 'View counterparty scope types');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::counterparty_scope_types:write', 'Create and modify counterparty scope types');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::counterparty_scope_types:delete', 'Delete counterparty scope types');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::entry_channel_types:read', 'View entry channel types');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::entry_channel_types:write', 'Create and modify entry channel types');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::entry_channel_types:delete', 'Delete entry channel types');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::trade_activities:read', 'View trade activities');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::trade_activities:write', 'Create and modify trade activities');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::trade_activities:delete', 'Delete trade activities');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::cash_position_instruments:read', 'View cash position instruments');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::cash_position_instruments:write', 'Create and modify cash position instruments');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::cash_position_instruments:delete', 'Delete cash position instruments');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::cbo_instruments:read', 'View CBO instruments');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::cbo_instruments:write', 'Create and modify CBO instruments');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::cbo_instruments:delete', 'Delete CBO instruments');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::equity_pairwise_variance_swap_instruments:read', 'View equity pairwise variance swap instruments');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::equity_pairwise_variance_swap_instruments:write', 'Create and modify equity pairwise variance swap instruments');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::equity_pairwise_variance_swap_instruments:delete', 'Delete equity pairwise variance swap instruments');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::fx_asian_option_instruments:read', 'View FX asian option instruments');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::fx_asian_option_instruments:write', 'Create and modify a vendor''s view of a latent FX volatility surface');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::fx_asian_option_instruments:delete', 'Delete FX asian option instruments');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::fx_pairwise_variance_swap_instruments:read', 'View FX pairwise variance swap instruments');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::fx_pairwise_variance_swap_instruments:write', 'Create and modify a vendor''s view of a latent FX volatility surface');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::fx_pairwise_variance_swap_instruments:delete', 'Delete FX pairwise variance swap instruments');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::rate_digital_option_instruments:read', 'View rate digital option instruments');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::rate_digital_option_instruments:write', 'Create and modify rate digital option instruments');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'trading::rate_digital_option_instruments:delete', 'Delete rate digital option instruments');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'variability::system_settings:read', 'View system settings');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'compute::grid_samples:read', 'View the compute grid statistics');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'marketdata::curve_snapshots:read', 'View curve snapshots and their buckets');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'scheduler::job_instances:read', 'View job instances and the scheduler status');

    -- =============================================================================
    -- Installation Permissions
    -- =============================================================================
    -- A session that acts on the deployment as a whole, across every tenant. The
    -- wildcard '*' does not cover an installation code, so a tenant's
    -- administrator, who holds '*', does not hold this. Only the code itself or
    -- 'installation::*' grants it.
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'installation::deployment:read', 'View the deployment as a whole: its tenants, services, grid, message bus and logs');
    -- Decides the approval part none, which exempts an act from approval, so it
    -- is held by nobody: a request naming only that part is never raised.
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'installation::approvals:none', 'Decide the part that exempts an act from approval; held by nobody');
    -- The vault's own operations. The service role holds the wildcard, and the
    -- handlers check the concrete codes beneath it.
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'vault::*', 'Full access to all vault operations');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'vault::secrets:read', 'Read and list secrets');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'vault::secrets:write', 'Write and rotate secrets');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'vault::secrets:resolve', 'Resolve a secret sealed to the caller');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'vault::secrets:delete', 'Delete secrets');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'vault::consumers:read', 'Read and list consumers');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'vault::consumers:write', 'Register and update consumers');
    PERFORM ores_iam_permissions_upsert_fn(ores_utility_system_tenant_id_fn(), 'vault::consumers:delete', 'Delete consumers');

END $$;


-- Show summary
select count(*) as total_permissions from ores_iam_permissions_tbl
where valid_to = ores_utility_infinity_timestamp_fn();
