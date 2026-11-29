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
 * FOR A PARTICULAR PURPOSE. See the GNU General Public License for more details.
 *
 * You should have received a copy of the GNU General Public License along with
 * this program; if not, write to the Free Software Foundation, Inc., 51
 * Franklin Street, Fifth Floor, Boston, MA 02110-1301, USA.
 *
 */
/**
 * The Publisher of the Platform's Own Arithmetic
 *
 * orestudio is the publisher a value is stored under when the platform computed it from data it
 * already holds, rather than one a vendor published. Two values are of that kind today: the
 * interest rate volatility quotes, derived from the swap rate histories the store holds, and the
 * FX volatility quotes, inferred from a pair's stored reference fixings. The series that carries
 * one states the method and the version that computed it, so the publisher names who and the
 * derivation kind names how.
 *
 * The provider's kind is reference, not system, because a party is entitled to these values. A
 * party subscribes to the derived source and receives the FX volatility quotes its subscription
 * delivers. Provisioning then gives the party its own copy of the surface blueprints, and each
 * pillar of that copy reads the party's series of the same item from this provider. A system
 * provider is one no tenant may name, so it cannot hold a value a party calibrates from. A value
 * that no party ever sees belongs to the provider latent instead.
 *
 * The provider publishes one feed, the derived source's, and no fixing: a computed fixing belongs
 * to the administrator that sets it, and its series says the run computed it.
 *
 * This script is idempotent.
 */

\echo '--- The Publisher of the Platform''s Own Arithmetic ---'

insert into ores_marketdata_providers_tbl (
    tenant_id, code, version, name, kind, description, display_order, precedence,
    terms_url, terms_credit, allows_storage, credential_ref,
    modified_by, performed_by, change_reason_code, change_commentary
)
values
    (ores_utility_system_tenant_id_fn(), 'orestudio', 0, 'ORE Studio', 'reference',
     'The arithmetic the platform does itself. A series under this publisher is computed from data the platform already holds, and its derivation kind, method and version say how: it is plausible and not observed. A party subscribes to it and calibrates its own surfaces from the quotes it delivers.',
     40, 40, '', '', true, '',
     current_user, current_user, 'system.initial_load',
     'Initial population of the publisher of the platform''s own arithmetic')
on conflict (tenant_id, code)
where valid_to = ores_utility_infinity_timestamp_fn()
do nothing;
