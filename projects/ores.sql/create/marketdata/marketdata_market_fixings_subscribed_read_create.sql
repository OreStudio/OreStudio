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
-- The fixings a party reads: those of a source it subscribes to
-- =============================================================================

-- A published fixing is stored once, under the system tenant, and a party reads
-- it only from a source it subscribes to. The check is the table's read policy
-- rather than a step each reader takes, so every reader of the table is bound by
-- it, the ones written later included. See
-- doc/knowledge/domain/system_level_fixing_observations_and_party_level_fixings.org.

-- The providers that a party the session sees holds a current subscription to.
-- A session that works in parties sees the parties app.visible_party_ids names;
-- a session bound to no party, a tenant function or a service, sees every party
-- of its tenant. The tenant is named, because the marketdata service's role
-- reads the subscriptions of every tenant.
create or replace function ores_marketdata_subscribed_providers_fn()
returns text[] as $$
    select coalesce(array_agg(distinct sub.provider_code), '{}')
    from ores_marketdata_subscriptions_tbl sub
    where sub.tenant_id = ores_iam_current_tenant_id_fn()
      and sub.valid_to = ores_utility_infinity_timestamp_fn()
      and (ores_iam_visible_party_ids_fn() is null
           or sub.party_id = any(ores_iam_visible_party_ids_fn()));
$$ language sql stable;

-- The tenant isolation policy admits the session's own rows. This one adds the
-- system tenant's rows of a series whose provider the session subscribes to,
-- for reading alone: every write stays bound to the session's own tenant. The
-- set of providers is a subquery so that it is read once for a statement and
-- not once for each row.
drop policy if exists market_fixings_tbl_subscribed_read_policy
    on ores_marketdata_market_fixings_tbl;

create policy market_fixings_tbl_subscribed_read_policy
on ores_marketdata_market_fixings_tbl
for select using (
    tenant_id = ores_utility_system_tenant_id_fn()
    and series_id in (
        select s.id
        from ores_marketdata_market_series_tbl s
        where s.tenant_id = ores_utility_system_tenant_id_fn()
          and s.valid_to = ores_utility_infinity_timestamp_fn()
          and s.provider_code in (select unnest(ores_marketdata_subscribed_providers_fn())))
);

-- Why the session reads no fixing of an address, or null when nothing stands
-- in its way. The reason is not_subscribed when the installation holds a series
-- of the address and no party the session sees subscribes to the provider of
-- any series of it that the session could read: the party subscribes, or states
-- the day itself.
create or replace function ores_marketdata_fixing_unread_reason_fn(p_oresmd_uri text)
returns text as $$
    select case
        when exists (
            select 1 from ores_marketdata_market_series_tbl s
            where s.tenant_id = ores_utility_system_tenant_id_fn()
              and s.oresmd_uri = p_oresmd_uri
              and s.valid_to = ores_utility_infinity_timestamp_fn())
         and not exists (
            select 1 from ores_marketdata_market_series_tbl s
            where s.oresmd_uri = p_oresmd_uri
              and s.valid_to = ores_utility_infinity_timestamp_fn()
              and (s.tenant_id = ores_iam_current_tenant_id_fn()
                   or s.provider_code = any(ores_marketdata_subscribed_providers_fn())))
        then 'not_subscribed'
    end;
$$ language sql stable;
