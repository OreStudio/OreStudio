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
 * The Producer of the Platform's Own Arithmetic
 *
 * orestudio is the producer a value is stored under when the platform computed it from data it
 * already holds, rather than one a vendor published. The interest rate volatility quotes are the
 * first of them: they are derived from the swap rate histories the store holds, and the series
 * that carries them states the method and the version that computed it.
 *
 * The provider's kind is system, which is the standing an internal quote needs and the reason it
 * needs no table of its own: a system provider is one no tenant is entitled to, so a quote stored
 * under it is visible to the system and to nobody else, and no delivery meter counts a feed that
 * does not exist. That is what the story's "internal" means, stated in the catalogue rather than
 * implied by the party that wrote the row.
 *
 * The provider publishes no feed and no fixing: the source that writes under it is a job of the
 * synthetic service, not a catalogue source, so this file seeds one row and nothing else.
 *
 * This script is idempotent.
 */

\echo '--- The Producer of the Platform''s Own Arithmetic ---'

insert into ores_marketdata_providers_tbl (
    tenant_id, code, version, name, kind, description, display_order, precedence,
    terms_url, terms_credit, allows_storage, credential_ref,
    modified_by, performed_by, change_reason_code, change_commentary
)
values
    (ores_utility_system_tenant_id_fn(), 'orestudio', 0, 'ORE Studio', 'system',
     'The arithmetic the platform does itself. A series under this producer is computed from data the platform already holds, and its derivation kind, method and version say how: it is plausible and not observed, and it is held internal, because no vendor published it and no party is entitled to it.',
     40, 40, '', '', true, '',
     current_user, current_user, 'system.initial_load',
     'Initial population of the producer of the platform''s own arithmetic')
on conflict (tenant_id, code)
where valid_to = ores_utility_infinity_timestamp_fn()
do nothing;
