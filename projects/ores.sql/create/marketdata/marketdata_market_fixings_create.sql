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
 * AUTO-GENERATED FILE - DO NOT EDIT MANUALLY
 * Template: sql_schema_domain_entity_create.mustache
 * To modify, update the template and regenerate.
 *
 * Market Fixing Table
 *
 * A historical index fixing: the official value of a fixing index (identified via
 * series_id) on a given fixing_date. Separate from observations: fixings are
 * historical facts (e.g. EUR-EURIBOR-3M fixed at X on date Y) rather than
 * forward-looking curve points.
 *
 * TimescaleDB hypertable partitioned by fixing_date with 30-day chunks.
 * Corrections use the soft-update/soft-delete pattern (no GIST, no DELETE RULEs).
 * No audit trail columns — volume makes them impractical.
 */

create table if not exists "ores_marketdata_market_fixings_tbl" (
    "id" uuid not null,
    "tenant_id" uuid not null,
    "party_id" uuid not null,
    "series_id" uuid not null,
    "fixing_date" date not null,
    "value" text not null,
    "source" text null,
    "valid_from" timestamp with time zone not null,
    "valid_to" timestamp with time zone not null,
    primary key (id, fixing_date),
    check ("valid_from" < "valid_to"),
    check ("id" <> ores_utility_nil_uuid_fn()),
    check ("value" <> '')
);



create unique index if not exists market_fixings_fixings_current_uniq_idx
on "ores_marketdata_market_fixings_tbl" (tenant_id, party_id, series_id, fixing_date)
where valid_to = ores_utility_infinity_timestamp_fn();

create index if not exists market_fixings_fixings_series_date_idx
on "ores_marketdata_market_fixings_tbl" (tenant_id, party_id, series_id, fixing_date desc);

create index if not exists market_fixings_fixings_tenant_date_idx
on "ores_marketdata_market_fixings_tbl" (tenant_id, party_id, fixing_date desc);

create index if not exists market_fixings_fixings_source_idx
on "ores_marketdata_market_fixings_tbl" (tenant_id, party_id, source, fixing_date desc)
where source is not null;

create or replace function ores_marketdata_market_fixings_insert_fn()
returns trigger as $$
begin
    new.tenant_id := ores_iam_validate_tenant_fn(new.tenant_id);

    update "ores_marketdata_market_fixings_tbl"
    set valid_to = current_timestamp
    where tenant_id = new.tenant_id
      and party_id = new.party_id
      and series_id = new.series_id
      and fixing_date = new.fixing_date
      and valid_to = ores_utility_infinity_timestamp_fn()
      and valid_from < current_timestamp;

    new.valid_from := current_timestamp;
    new.valid_to   := ores_utility_infinity_timestamp_fn();
    return new;
end;
$$ language plpgsql security definer set search_path = public, pg_temp;

create or replace trigger ores_marketdata_market_fixings_insert_trg
before insert on "ores_marketdata_market_fixings_tbl"
for each row execute function ores_marketdata_market_fixings_insert_fn();

create or replace function ores_marketdata_market_fixings_delete_fn()
returns trigger as $$
begin
    update "ores_marketdata_market_fixings_tbl"
    set valid_to = current_timestamp
    where tenant_id = old.tenant_id
      and party_id = old.party_id
      and series_id = old.series_id
      and fixing_date = old.fixing_date
      and valid_to = ores_utility_infinity_timestamp_fn();
    return null;
end;
$$ language plpgsql security definer set search_path = public, pg_temp;

create or replace trigger ores_marketdata_market_fixings_delete_trg
before delete on "ores_marketdata_market_fixings_tbl"
for each row execute function ores_marketdata_market_fixings_delete_fn();

create or replace function ores_marketdata_market_fixings_write_fn(
    p_id uuid[],
    p_tenant_id uuid[],
    p_party_id uuid[],
    p_series_id uuid[],
    p_fixing_date date[],
    p_value text[],
    p_source text[]
)
returns table (action text, row_count bigint) as $$
#variable_conflict use_column
declare
    v_now constant timestamptz := current_timestamp;
    v_rows constant integer := coalesce(cardinality(p_id), 0);
    v_skipped bigint;
    v_updated bigint;
    v_written bigint;
    v_first "ores_marketdata_market_fixings_tbl".fixing_date%type;
    v_last "ores_marketdata_market_fixings_tbl".fixing_date%type;
begin
    if v_rows > 100000 then
        raise exception 'ores_marketdata_market_fixings_write_fn: % rows exceed the bound of 100000', v_rows
            using errcode = '54000';
    end if;
    if coalesce(cardinality(p_tenant_id), 0) <> v_rows
       or coalesce(cardinality(p_party_id), 0) <> v_rows
       or coalesce(cardinality(p_series_id), 0) <> v_rows
       or coalesce(cardinality(p_fixing_date), 0) <> v_rows
       or coalesce(cardinality(p_value), 0) <> v_rows
       or coalesce(cardinality(p_source), 0) <> v_rows
    then
        raise exception 'ores_marketdata_market_fixings_write_fn: the column arrays differ in length'
            using errcode = '22023';
    end if;
    if v_rows = 0 then
        return;
    end if;

    if to_regclass('pg_temp.ores_marketdata_market_fixings_write_set') is not null then
        drop table pg_temp.ores_marketdata_market_fixings_write_set;
    end if;
    create temporary table ores_marketdata_market_fixings_write_set on commit drop as
    select u.*, null::uuid as prior_id, 'created'::text as change
    from unnest(p_id, p_tenant_id, p_party_id, p_series_id, p_fixing_date, p_value, p_source)
        as u(id, tenant_id, party_id, series_id, fixing_date, value, source);
    analyze pg_temp.ores_marketdata_market_fixings_write_set;

    -- The bounds are constants when each statement is planned, so the planner
    -- leaves out every chunk the set does not reach.
    select min(fixing_date), max(fixing_date) into v_first, v_last
    from pg_temp.ores_marketdata_market_fixings_write_set;

    update pg_temp.ores_marketdata_market_fixings_write_set s
    set tenant_id = r.resolved
    from (select d.tenant_id, ores_iam_validate_tenant_fn(d.tenant_id) as resolved
          from (select distinct tenant_id from pg_temp.ores_marketdata_market_fixings_write_set) d) r
    where s.tenant_id is not distinct from r.tenant_id
      and s.tenant_id is distinct from r.resolved;

    if exists (select 1 from pg_temp.ores_marketdata_market_fixings_write_set
               where tenant_id is distinct from ores_iam_current_tenant_id_fn()) then
        raise exception 'new row violates row-level security policy for table "ores_marketdata_market_fixings_tbl"'
            using errcode = '42501';
    end if;

    if exists (select 1 from pg_temp.ores_marketdata_market_fixings_write_set
               group by tenant_id, party_id, series_id, fixing_date
               having count(*) > 1) then
        raise exception 'ores_marketdata_market_fixings_write_fn: the set holds a key more than once'
            using errcode = '23505';
    end if;

    update pg_temp.ores_marketdata_market_fixings_write_set s
    set prior_id = c.id,
        change = case when true
                           and c.value is not distinct from s.value
                           and c.source is not distinct from s.source
                      then 'unchanged' else 'updated' end
    from "ores_marketdata_market_fixings_tbl" c
    where c.tenant_id = s.tenant_id
      and c.party_id = s.party_id
      and c.series_id = s.series_id
      and c.fixing_date = s.fixing_date
      and c.valid_to = ores_utility_infinity_timestamp_fn()
      and c.fixing_date between v_first and v_last;

    delete from pg_temp.ores_marketdata_market_fixings_write_set where change = 'unchanged';
    get diagnostics v_skipped = row_count;
    -- The statistics taken at the start say no row is replaced, so without a
    -- second look the planner sizes the close for none and probes every chunk
    -- once per row.
    analyze pg_temp.ores_marketdata_market_fixings_write_set;

    update "ores_marketdata_market_fixings_tbl" t
    set valid_to = v_now
    from pg_temp.ores_marketdata_market_fixings_write_set s
    where s.change = 'updated'
      and t.tenant_id = s.tenant_id
      and t.party_id = s.party_id
      and t.series_id = s.series_id
      and t.fixing_date = s.fixing_date
      and t.valid_to = ores_utility_infinity_timestamp_fn()
      and t.fixing_date between v_first and v_last
      and t.valid_from < v_now;
    get diagnostics v_updated = row_count;

    insert into "ores_marketdata_market_fixings_tbl" (
        id, tenant_id, party_id, series_id, fixing_date, value, source, valid_from, valid_to)
    select id, tenant_id, party_id, series_id, fixing_date, value, source, v_now,
           ores_utility_infinity_timestamp_fn()
    from pg_temp.ores_marketdata_market_fixings_write_set;
    get diagnostics v_written = row_count;

    -- A set of at most 20 rows is announced row by row, as the notify trigger
    -- would; a larger one once per tenant and party, with the empty key
    -- the entity protocol defines for a change to records it does not name.
    perform pg_notify('ores_marketdata_market_fixings', jsonb_build_object(
        'event_id', gen_random_uuid()::text,
        'entity', 'ores.marketdata.market_fixing',
        'key', n.key,
        'action', n.change,
        'version', 0,
        'occurred_at', ores_utility_iso8601_timestamp_fn(clock_timestamp()),
        'correlation_id', nullif(current_setting('ores.request.correlation_id', true), ''),
        'tenant_id', n.tenant_id::text,
        'party_id', n.party_id::text
    )::text)
    from (
        select jsonb_build_object('id', s.prior_id)::text as key,
               'updated' as change, s.tenant_id, s.party_id
        from pg_temp.ores_marketdata_market_fixings_write_set s
        where v_written <= 20 and s.prior_id is not null
        union all
        select jsonb_build_object('id', s.id)::text,
               'created', s.tenant_id, s.party_id
        from pg_temp.ores_marketdata_market_fixings_write_set s
        where v_written <= 20
        union all
        select distinct '', 'updated', s.tenant_id, s.party_id
        from pg_temp.ores_marketdata_market_fixings_write_set s
        where v_written > 20
    ) n;

    return query values ('created', v_written - v_updated),
                        ('updated', v_updated),
                        ('skipped', v_skipped);
end;
$$ language plpgsql security definer
set search_path = public, pg_temp
set session_replication_role = replica
-- Every join here matches the set on its whole natural key, so a hash join is
-- the plan. Rows written moments before have no statistics yet, and the planner
-- then takes a merge join on the leading tenant and party columns alone, which
-- compares every pair of a set that shares them.
set enable_mergejoin = off;

revoke execute on function ores_marketdata_market_fixings_write_fn from public;
do $$
declare
    tsdb_installed boolean;
begin
    select exists (
        select 1 from pg_extension where extname = 'timescaledb'
    ) into tsdb_installed;

    if tsdb_installed then
        raise notice 'TimescaleDB detected - creating hypertable (30 days chunks)';

        perform public.create_hypertable(
            '"ores_marketdata_market_fixings_tbl"',
            'fixing_date',
            chunk_time_interval => interval '30 days',
            if_not_exists => true
        );
    else
        raise notice 'TimescaleDB not available - using regular table (manual cleanup required)';
    end if;
end $$;

-- =============================================================================
-- Row-level security: tenant isolation for Market Fixing
-- Every session reads its own rows and the system tenant's rows; writes
-- stay the current tenant's.
-- =============================================================================
alter table ores_marketdata_market_fixings_tbl enable row level security;

drop policy if exists market_fixings_tbl_tenant_isolation_policy
    on ores_marketdata_market_fixings_tbl;

create policy market_fixings_tbl_tenant_isolation_policy
on ores_marketdata_market_fixings_tbl
for all using (
    tenant_id = ores_iam_current_tenant_id_fn()
)
with check (
    tenant_id = ores_iam_current_tenant_id_fn()
);

-- The read admits the system tenant's rows beside the caller's; the policy
-- above still binds every write to the caller's own rows. It must: a single
-- for-all policy that admitted them would let a tenant change or remove a
-- shared row. See doc/knowledge/security/data_read_across_tenants.org.
drop policy if exists market_fixings_tbl_shared_reference_read_policy
    on ores_marketdata_market_fixings_tbl;

create policy market_fixings_tbl_shared_reference_read_policy
on ores_marketdata_market_fixings_tbl
for select using (
    tenant_id = ores_iam_current_tenant_id_fn()
    or tenant_id = ores_utility_system_tenant_id_fn()
);
