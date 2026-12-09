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
 * Generated Schedule Date Table
 *
 * One row per date of a generated schedule, owned by the
 * generated_schedule row that holds it.
 *
 * The key of the owning row reaches this table whole, and the ordinal of the
 * date follows it. The dates of one schedule ascend with the ordinal.
 */

create table if not exists "ores_trading_generated_schedule_dates_tbl" (
    "id" uuid not null,
    "tenant_id" uuid not null,
    "trade_id" uuid not null,
    "owner_role" text not null,
    "owner_number" integer not null,
    "generated_kind" text not null,
    "sequence_number" integer not null,
    "schedule_date" date not null,
    "is_regular" boolean null,
    "valid_from" timestamp with time zone not null,
    "valid_to" timestamp with time zone not null,
    primary key (tenant_id, id, valid_from, valid_to),
    exclude using gist (
        tenant_id WITH =,
        id WITH =,
        tstzrange(valid_from, valid_to) WITH &&
    ),
    check ("valid_from" < "valid_to"),
    check ("id" <> ores_utility_nil_uuid_fn()),
    check ("owner_role" in ('trs_funding', 'repo', 'ascot_swap', 'option', 'trs', 'swap', 'tranches', 'scripted')),
    check ("owner_number" > 0),
    check ("generated_kind" in ('period_dates', 'fixing_dates')),
    check ("sequence_number" > 0)
);


create unique index if not exists generated_schedule_dates_id_uniq_idx
on "ores_trading_generated_schedule_dates_tbl" (tenant_id, id)
where valid_to = ores_utility_infinity_timestamp_fn();

create index if not exists generated_schedule_dates_tenant_idx
on "ores_trading_generated_schedule_dates_tbl" (tenant_id)
where valid_to = ores_utility_infinity_timestamp_fn();

create unique index if not exists generated_schedule_dates_generated_dates_current_uniq_idx
on "ores_trading_generated_schedule_dates_tbl" (tenant_id, trade_id, owner_role, owner_number, generated_kind, sequence_number)
where valid_to = ores_utility_infinity_timestamp_fn();

create or replace function ores_trading_generated_schedule_dates_insert_fn()
returns trigger as $$
begin
    new.tenant_id := ores_iam_validate_tenant_fn(new.tenant_id);

    update "ores_trading_generated_schedule_dates_tbl"
    set valid_to = current_timestamp
    where tenant_id = new.tenant_id
      and trade_id = new.trade_id
      and owner_role = new.owner_role
      and owner_number = new.owner_number
      and generated_kind = new.generated_kind
      and sequence_number = new.sequence_number
      and valid_to = ores_utility_infinity_timestamp_fn()
      and valid_from < current_timestamp;

    new.valid_from := current_timestamp;
    new.valid_to   := ores_utility_infinity_timestamp_fn();
    return new;
end;
$$ language plpgsql security definer set search_path = public, pg_temp;

create or replace trigger ores_trading_generated_schedule_dates_insert_trg
before insert on "ores_trading_generated_schedule_dates_tbl"
for each row execute function ores_trading_generated_schedule_dates_insert_fn();

create or replace function ores_trading_generated_schedule_dates_delete_fn()
returns trigger as $$
begin
    update "ores_trading_generated_schedule_dates_tbl"
    set valid_to = current_timestamp
    where tenant_id = old.tenant_id
      and trade_id = old.trade_id
      and owner_role = old.owner_role
      and owner_number = old.owner_number
      and generated_kind = old.generated_kind
      and sequence_number = old.sequence_number
      and valid_to = ores_utility_infinity_timestamp_fn();
    return null;
end;
$$ language plpgsql security definer set search_path = public, pg_temp;

create or replace trigger ores_trading_generated_schedule_dates_delete_trg
before delete on "ores_trading_generated_schedule_dates_tbl"
for each row execute function ores_trading_generated_schedule_dates_delete_fn();

create or replace function ores_trading_generated_schedule_dates_write_fn(
    p_id uuid[],
    p_tenant_id uuid[],
    p_trade_id uuid[],
    p_owner_role text[],
    p_owner_number integer[],
    p_generated_kind text[],
    p_sequence_number integer[],
    p_schedule_date date[],
    p_is_regular boolean[]
)
returns table (action text, row_count bigint) as $$
#variable_conflict use_column
declare
    v_now constant timestamptz := current_timestamp;
    v_rows constant integer := coalesce(cardinality(p_id), 0);
    v_skipped bigint;
    v_updated bigint;
    v_written bigint;
begin
    if v_rows > 100000 then
        raise exception 'ores_trading_generated_schedule_dates_write_fn: % rows exceed the bound of 100000', v_rows
            using errcode = '54000';
    end if;
    if coalesce(cardinality(p_tenant_id), 0) <> v_rows
       or coalesce(cardinality(p_trade_id), 0) <> v_rows
       or coalesce(cardinality(p_owner_role), 0) <> v_rows
       or coalesce(cardinality(p_owner_number), 0) <> v_rows
       or coalesce(cardinality(p_generated_kind), 0) <> v_rows
       or coalesce(cardinality(p_sequence_number), 0) <> v_rows
       or coalesce(cardinality(p_schedule_date), 0) <> v_rows
       or coalesce(cardinality(p_is_regular), 0) <> v_rows
    then
        raise exception 'ores_trading_generated_schedule_dates_write_fn: the column arrays differ in length'
            using errcode = '22023';
    end if;
    if v_rows = 0 then
        return;
    end if;

    if to_regclass('pg_temp.ores_trading_generated_schedule_dates_write_set') is not null then
        drop table pg_temp.ores_trading_generated_schedule_dates_write_set;
    end if;
    create temporary table ores_trading_generated_schedule_dates_write_set on commit drop as
    select u.*, null::uuid as prior_id, 'created'::text as change
    from unnest(p_id, p_tenant_id, p_trade_id, p_owner_role, p_owner_number, p_generated_kind, p_sequence_number, p_schedule_date, p_is_regular)
        as u(id, tenant_id, trade_id, owner_role, owner_number, generated_kind, sequence_number, schedule_date, is_regular);
    analyze pg_temp.ores_trading_generated_schedule_dates_write_set;

    update pg_temp.ores_trading_generated_schedule_dates_write_set s
    set tenant_id = r.resolved
    from (select d.tenant_id, ores_iam_validate_tenant_fn(d.tenant_id) as resolved
          from (select distinct tenant_id from pg_temp.ores_trading_generated_schedule_dates_write_set) d) r
    where s.tenant_id is not distinct from r.tenant_id
      and s.tenant_id is distinct from r.resolved;

    if exists (select 1 from pg_temp.ores_trading_generated_schedule_dates_write_set
               where tenant_id is distinct from ores_iam_current_tenant_id_fn()) then
        raise exception 'new row violates row-level security policy for table "ores_trading_generated_schedule_dates_tbl"'
            using errcode = '42501';
    end if;

    if exists (select 1 from pg_temp.ores_trading_generated_schedule_dates_write_set
               group by tenant_id, trade_id, owner_role, owner_number, generated_kind, sequence_number
               having count(*) > 1) then
        raise exception 'ores_trading_generated_schedule_dates_write_fn: the set holds a key more than once'
            using errcode = '23505';
    end if;

    update pg_temp.ores_trading_generated_schedule_dates_write_set s
    set prior_id = c.id,
        change = case when true
                           and c.schedule_date is not distinct from s.schedule_date
                           and c.is_regular is not distinct from s.is_regular
                      then 'unchanged' else 'updated' end
    from "ores_trading_generated_schedule_dates_tbl" c
    where c.tenant_id = s.tenant_id
      and c.trade_id = s.trade_id
      and c.owner_role = s.owner_role
      and c.owner_number = s.owner_number
      and c.generated_kind = s.generated_kind
      and c.sequence_number = s.sequence_number
      and c.valid_to = ores_utility_infinity_timestamp_fn();

    delete from pg_temp.ores_trading_generated_schedule_dates_write_set where change = 'unchanged';
    get diagnostics v_skipped = row_count;
    -- The statistics taken at the start say no row is replaced, so without a
    -- second look the planner sizes the close for none and probes every chunk
    -- once per row.
    analyze pg_temp.ores_trading_generated_schedule_dates_write_set;

    update "ores_trading_generated_schedule_dates_tbl" t
    set valid_to = v_now
    from pg_temp.ores_trading_generated_schedule_dates_write_set s
    where s.change = 'updated'
      and t.tenant_id = s.tenant_id
      and t.trade_id = s.trade_id
      and t.owner_role = s.owner_role
      and t.owner_number = s.owner_number
      and t.generated_kind = s.generated_kind
      and t.sequence_number = s.sequence_number
      and t.valid_to = ores_utility_infinity_timestamp_fn()
      and t.valid_from < v_now;
    get diagnostics v_updated = row_count;

    insert into "ores_trading_generated_schedule_dates_tbl" (
        id, tenant_id, trade_id, owner_role, owner_number, generated_kind, sequence_number, schedule_date, is_regular, valid_from, valid_to)
    select id, tenant_id, trade_id, owner_role, owner_number, generated_kind, sequence_number, schedule_date, is_regular, v_now,
           ores_utility_infinity_timestamp_fn()
    from pg_temp.ores_trading_generated_schedule_dates_write_set;
    get diagnostics v_written = row_count;

    -- A set of at most 20 rows is announced row by row, as the notify trigger
    -- would; a larger one once per tenant, with the empty key
    -- the entity protocol defines for a change to records it does not name.
    perform pg_notify('ores_trading_generated_schedule_dates', jsonb_build_object(
        'event_id', gen_random_uuid()::text,
        'entity', 'ores.trading.generated_schedule_date',
        'key', n.key,
        'action', n.change,
        'version', 0,
        'occurred_at', ores_utility_iso8601_timestamp_fn(clock_timestamp()),
        'correlation_id', nullif(current_setting('ores.request.correlation_id', true), ''),
        'tenant_id', n.tenant_id::text
    )::text)
    from (
        select jsonb_build_object('id', s.prior_id)::text as key,
               'updated' as change, s.tenant_id
        from pg_temp.ores_trading_generated_schedule_dates_write_set s
        where v_written <= 20 and s.prior_id is not null
        union all
        select jsonb_build_object('id', s.id)::text,
               'created', s.tenant_id
        from pg_temp.ores_trading_generated_schedule_dates_write_set s
        where v_written <= 20
        union all
        select distinct '', 'updated', s.tenant_id
        from pg_temp.ores_trading_generated_schedule_dates_write_set s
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

revoke execute on function ores_trading_generated_schedule_dates_write_fn from public;

-- =============================================================================
-- Row-level security: tenant isolation for Generated Schedule Date
-- =============================================================================
alter table ores_trading_generated_schedule_dates_tbl enable row level security;

drop policy if exists generated_schedule_dates_tbl_tenant_isolation_policy
    on ores_trading_generated_schedule_dates_tbl;

create policy generated_schedule_dates_tbl_tenant_isolation_policy
on ores_trading_generated_schedule_dates_tbl
for all using (
    tenant_id = ores_iam_current_tenant_id_fn()
)
with check (
    tenant_id = ores_iam_current_tenant_id_fn()
);
