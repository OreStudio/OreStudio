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

-- Whether a provider grants a subscriber the values it stored before the
-- subscription started. The rate card of its sources says so: a current history
-- component grants them, at its charge; a card with current components and no
-- history one refuses them; a provider with no card has no terms to enforce and
-- refuses none. The cards are the system tenant's and no tenant reads them, so
-- the function reads them as its owner and answers yes or no, naming no charge.
create or replace function ores_marketdata_provider_grants_history_fn(p_provider_code text)
returns boolean as $$
    with card as (
        select c.driver
        from ores_marketdata_rate_card_components_tbl c
        join ores_marketdata_feeds_tbl f
          on f.tenant_id = c.tenant_id
         and f.id = c.feed_id
         and f.publisher_code = p_provider_code
         and f.valid_to = ores_utility_infinity_timestamp_fn()
        where c.tenant_id = ores_utility_system_tenant_id_fn()
          and c.valid_to = ores_utility_infinity_timestamp_fn()
          and c.effective_from <= now()
          and (c.effective_to is null or c.effective_to > now()))
    select not exists (select 1 from card)
        or exists (select 1 from card where driver = 'history');
$$ language sql stable security definer set search_path = public, pg_temp;

-- The providers that a party the session sees holds a current subscription to,
-- each with the first day of its stored values the session reads: null when the
-- provider grants the values from before the subscription started, else the day
-- the earliest of those subscriptions started. A subscription starts with its
-- open interval, or with its current row where no interval is recorded yet.
--
-- A session that works in parties sees the parties app.visible_party_ids names;
-- a session bound to no party, a tenant function or a service, sees every party
-- of its tenant. The tenant is named, because the marketdata service's role
-- reads the subscriptions of every tenant.
create or replace function ores_marketdata_fixing_reads_fn()
returns table (provider_code text, readable_from date) as $$
    select sub.provider_code,
           case when ores_marketdata_provider_grants_history_fn(sub.provider_code) then null
                else (min(coalesce(
                    (select min(i.interval_from)
                     from ores_marketdata_subscription_intervals_tbl i
                     where i.tenant_id = sub.tenant_id
                       and i.party_id = sub.party_id
                       and i.provider_code = sub.provider_code
                       and i.interval_to is null
                       and i.valid_to = ores_utility_infinity_timestamp_fn()),
                    sub.valid_from)) at time zone 'UTC')::date
           end
    from ores_marketdata_subscriptions_tbl sub
    where sub.tenant_id = ores_iam_current_tenant_id_fn()
      and sub.valid_to = ores_utility_infinity_timestamp_fn()
      and (ores_iam_visible_party_ids_fn() is null
           or sub.party_id = any(ores_iam_visible_party_ids_fn()))
    group by sub.provider_code;
$$ language sql stable;

-- The providers that a party the session sees holds a current subscription to.
create or replace function ores_marketdata_subscribed_providers_fn()
returns text[] as $$
    select coalesce(array_agg(r.provider_code), '{}')
    from ores_marketdata_fixing_reads_fn() r;
$$ language sql stable;

-- The first day of a system series the session reads, by the reads above.
create or replace function ores_marketdata_series_readable_from_fn(p_series_id uuid)
returns date as $$
    select r.readable_from
    from ores_marketdata_market_series_tbl s
    join ores_marketdata_fixing_reads_fn() r on r.provider_code = s.provider_code
    where s.tenant_id = ores_utility_system_tenant_id_fn()
      and s.id = p_series_id
      and s.valid_to = ores_utility_infinity_timestamp_fn()
    limit 1;
$$ language sql stable;

-- The tenant isolation policy admits the session's own rows. This one adds the
-- system tenant's rows of a series whose provider the session subscribes to,
-- for reading alone: every write stays bound to the session's own tenant. A
-- provider that grants its history admits every day of its series; one that
-- refuses it admits the days from the subscription's start. Each set of series
-- is a subquery, read once for a statement and not once for each row, and the
-- day is looked up only for a row of a series whose history is refused.
drop policy if exists market_fixings_tbl_subscribed_read_policy
    on ores_marketdata_market_fixings_tbl;

create policy market_fixings_tbl_subscribed_read_policy
on ores_marketdata_market_fixings_tbl
for select using (
    tenant_id = ores_utility_system_tenant_id_fn()
    and (
        series_id in (
            select s.id
            from ores_marketdata_market_series_tbl s
            where s.tenant_id = ores_utility_system_tenant_id_fn()
              and s.valid_to = ores_utility_infinity_timestamp_fn()
              and s.provider_code in (select r.provider_code
                                      from ores_marketdata_fixing_reads_fn() r
                                      where r.readable_from is null))
        or (series_id in (
                select s.id
                from ores_marketdata_market_series_tbl s
                where s.tenant_id = ores_utility_system_tenant_id_fn()
                  and s.valid_to = ores_utility_infinity_timestamp_fn()
                  and s.provider_code in (select r.provider_code
                                          from ores_marketdata_fixing_reads_fn() r
                                          where r.readable_from is not null))
            and fixing_date >= ores_marketdata_series_readable_from_fn(series_id)))
);

-- Why the session reads no fixing of an address, or null when nothing stands
-- in its way:
--
--   not_subscribed       the installation holds a series of the address and no
--                        party the session sees subscribes to the provider of
--                        any series of it the session could read;
--   before_subscription  the day is given, and every provider of the address
--                        the session subscribes to refuses the values from
--                        before the subscription started, which it started
--                        after the day.
--
-- Either way the party subscribes, or states the day itself.
create or replace function ores_marketdata_fixing_unread_reason_fn(
    p_oresmd_uri  text,
    p_fixing_date date default null
)
returns text as $$
    with reads as (select * from ores_marketdata_fixing_reads_fn()),
    own as (
        select 1 from ores_marketdata_market_series_tbl s
        where s.tenant_id = ores_iam_current_tenant_id_fn()
          and s.oresmd_uri = p_oresmd_uri
          and s.valid_to = ores_utility_infinity_timestamp_fn()),
    platform as (
        select s.provider_code, r.provider_code is not null as subscribed, r.readable_from
        from ores_marketdata_market_series_tbl s
        left join reads r on r.provider_code = s.provider_code
        where s.tenant_id = ores_utility_system_tenant_id_fn()
          and s.oresmd_uri = p_oresmd_uri
          and s.valid_to = ores_utility_infinity_timestamp_fn())
    select case
        when exists (select 1 from own) then null
        when not exists (select 1 from platform) then null
        when not exists (select 1 from platform where subscribed) then 'not_subscribed'
        when p_fixing_date is not null
         and not exists (select 1 from platform
                         where subscribed
                           and (readable_from is null or p_fixing_date >= readable_from))
        then 'before_subscription'
    end;
$$ language sql stable;
