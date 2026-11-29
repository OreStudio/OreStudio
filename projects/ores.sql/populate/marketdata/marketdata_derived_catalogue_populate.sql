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
 * The Derived Source of the FX Volatility Quotes
 *
 * The derived source is our own computation over data the platform already holds:
 * the FX volatility quotes of a pair, inferred from the pair's daily reference
 * fixings, once a day, after the day's fixings.
 *
 * The quotes are published under the provider orestudio, the publisher of the
 * platform's own arithmetic, so a vendor of the same items ranked above it
 * replaces it. The quotes carry no credit of the publishers whose fixings fed
 * them, and the publisher carries no terms of its own.
 *
 * The source states no fixing: a computed fixing belongs to the administrator
 * that owns its index, and the series' derivation_kind says the run computed it.
 * See doc/knowledge/architecture/synthetic_generation_of_fixings.org.
 *
 * The supplier and the adapter keep the name derived, because they state how the
 * platform computes the quotes and where it connects for them. The provider
 * states who owns them, and it is never named for a derivation.
 *
 * The rows: the session and its source, and the system party's subscription and
 * route. The quotes it serves are in marketdata_derived_inventory_populate.sql,
 * which reads the blueprints.
 *
 * This script is idempotent.
 */

\echo '--- Derived Source: Session and Feed ---'

insert into ores_marketdata_sessions_tbl (
    code, tenant_id, version, name, supplier_code, adapter_code, environment,
    endpoint, credential_ref, settings, enabled, description,
    modified_by, performed_by, change_reason_code, change_commentary
)
values
    ('derived-local', ores_utility_system_tenant_id_fn(), 0, 'Derived local',
     'derived', 'derived', 'production', '', '', '{}', true,
     'The session the synthetic service serves the derived source through.',
     current_user, current_user, 'system.initial_load', 'Initial population of the derived source')
on conflict (tenant_id, code)
where valid_to = ores_utility_infinity_timestamp_fn()
do nothing;

insert into ores_marketdata_feeds_tbl (
    id, tenant_id, version, name, publisher_code, session_code, service, provider_key,
    is_default, description, modified_by, performed_by, change_reason_code, change_commentary
)
values
    ('afd34349-1c6c-56b2-a686-97b623ee051a', ores_utility_system_tenant_id_fn(), 0,
     'derived-fx-vol', 'orestudio', 'derived-local', 'end_of_day', '', true,
     'The FX volatility quotes the derived source infers once a day, after the day''s fixings.',
     current_user, current_user, 'system.initial_load', 'Initial population of the derived source'),
    -- The interest rate volatility quotes: the swaption ladder of a currency, from the same
    -- source and session as the FX ones. A party takes them under a route of its own, and the
    -- interest rate surface is calibrated from them.
    ('4a0c84bd-16c9-4e0e-bfcf-ede67bc9c345', ores_utility_system_tenant_id_fn(), 0,
     'derived-ir-vol', 'orestudio', 'derived-local', 'end_of_day', '', false,
     'The interest rate volatility quotes the derived source infers once a day, after the day''s fixings.',
     current_user, current_user, 'system.initial_load', 'Initial population of the derived source')
on conflict (tenant_id, id)
where valid_to = ores_utility_infinity_timestamp_fn()
do nothing;

\echo '--- Derived Source: Subscription and Route of the System Party ---'

do $$
declare
    v_party uuid := ores_iam_account_parties_system_party_id_fn(ores_utility_system_tenant_id_fn());
begin
    if v_party is null then
        raise notice 'No system party yet: the derived source subscription waits for it';
        return;
    end if;

    insert into ores_marketdata_subscriptions_tbl (
        id, tenant_id, version, party_id, provider_code, display, non_display, derived,
        modified_by, performed_by, change_reason_code, change_commentary
    ) values (
        'aa096fb1-5d92-5b63-a1e7-e1d83ac4a242', ores_utility_system_tenant_id_fn(), 0, v_party,
        'orestudio', true, true, true, current_user, current_user, 'system.initial_load',
        'The system party takes the derived FX volatility quotes'
    ) on conflict do nothing;
    insert into ores_marketdata_routes_tbl (
        id, tenant_id, version, party_id, publisher_code, asset_class, feed_id,
        modified_by, performed_by, change_reason_code, change_commentary
    ) values (
        '0ab9581e-a2c2-5be1-969e-7964b1352a55', ores_utility_system_tenant_id_fn(), 0, v_party,
        'orestudio', 'fx', 'afd34349-1c6c-56b2-a686-97b623ee051a',
        current_user, current_user, 'system.initial_load',
        'The system party reads the derived FX volatility quotes through the derived source'
    ) on conflict do nothing;
    insert into ores_marketdata_routes_tbl (
        id, tenant_id, version, party_id, publisher_code, asset_class, feed_id,
        modified_by, performed_by, change_reason_code, change_commentary
    ) values (
        'a5fd4b84-c945-420a-8914-dc43f5413dbd', ores_utility_system_tenant_id_fn(), 0, v_party,
        'orestudio', 'ir', '4a0c84bd-16c9-4e0e-bfcf-ede67bc9c345',
        current_user, current_user, 'system.initial_load',
        'The system party reads the derived interest rate volatility quotes through the derived source'
    ) on conflict do nothing;
end $$;
