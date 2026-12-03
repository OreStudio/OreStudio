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

/**
 * Identity Providers Population Script
 *
 * The door a deployment can open, seeded for every tenant that exists when the
 * database is created. A provider is a tenant's data, so each tenant states its
 * own; what a seed can state is everything but the credential, which is the one
 * thing only the deployment holds.
 *
 * The row is seeded disabled and with no client id. An enabled door with no
 * client id is a sign-in that fails at the provider with a sentence nobody can
 * act on, so the seed states the shape and the deployment states the secret and
 * turns it on. The recipe for the Google client is
 * doc/recipes/ops/how_do_i_create_the_google_client.org, and the secret lives in
 * the vault under the name the row carries.
 *
 * This script is idempotent: a tenant that already states the provider keeps the
 * row it has, because a seed must never overwrite a deployment's credential.
 *
 * It runs at the end of the populate, so every tenant the seed creates is here
 * to receive one. A tenant created after the database is built -- the demo
 * tenant is provisioned at run time, not here -- receives nothing from this
 * script, so whatever provisions a tenant has to state its own door.
 */

\echo '--- Identity Providers ---'

insert into ores_iam_identity_providers_tbl (
    id, tenant_id, version, code, display_name, issuer, client_id,
    client_secret_ref, scopes, allowed_email_domains, is_enabled,
    modified_by, performed_by, change_reason_code, change_commentary,
    valid_from, valid_to
)
select
    gen_random_uuid(),
    t.id,
    0,
    'google',
    'Google',
    'https://accounts.google.com',
    '',
    'identity_providers/google',
    'openid email profile',
    null,
    false,
    current_user,
    current_user,
    'system.initial_load',
    'Initial population of identity providers',
    current_timestamp,
    ores_utility_infinity_timestamp_fn()
from ores_iam_tenants_tbl t
where t.valid_to = ores_utility_infinity_timestamp_fn()
on conflict do nothing;

\echo '--- Identity Providers (done) ---'
