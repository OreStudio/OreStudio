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
 * Template: sql_schema_junction_create.mustache
 * To modify, update the template and regenerate.
 *
 * Calendar Date Table
 *
 * One row per (calendar_code, date), produced by the calendar
 * materialisation service instantiating a
 * [[id:C09DF2B2-0E14-4742-8BAC-5D5842069580][calendar]] template's
 * [[id:875E96F6-3FC7-4E0B-8E3C-2AC0F8BD488F][calendar_rule]] /
 * [[id:8B6E1C53-871E-4B6D-BD20-CB3F551B5C46][calendar_exception]] rows
 * over a rolling date range, never edited by hand. Read by every
 * consumer that needs "is date D a business day for calendar C" --
 * the UI (calendar detail screens, the holiday-aware date picker) and
 * ORE Studio's own tenor/schedule date-math -- so the answer is
 * consistent and never requires a live rule evaluation.
 *
 * The days are derived from the installation's calendar templates and
 * exceptions, so they are held once, in the system tenant, and every tenant reads
 * that one copy. The table therefore states :rls_own_or_system_tenant_rows: and
 * its repository states :system_tenant_visible:, so a read takes the
 * installation's rows beside the caller's own. A party holds no day of its own:
 * it holds the exceptions that move the day, and the materialisation reads those
 * beside the installation's when it answers for the party. The copy is the
 * read-where-the-row-lies shape of
 * [[id:B0BC735F-7E05-4882-A216-C250B26B0091][Precedence among the levels of
 * reference data]].
 */

create table if not exists "ores_refdata_calendar_dates_tbl" (
    "calendar_code" text not null,
    "tenant_id" uuid not null,
    "date" date not null,
    "version" integer not null,
    "is_business_day" boolean not null default false,
    "source" text not null default 'quantlib_computed',
    "modified_by" text not null,
    "performed_by" text not null,
    "acting_agent" text not null default '',
    "change_reason_code" text not null,
    "change_commentary" text not null,
    "valid_from" timestamp with time zone not null,
    "valid_to" timestamp with time zone not null,
    "closed_by" text null,
    primary key (tenant_id, calendar_code, date, valid_from),
    check ("valid_from" < "valid_to")
);

-- Index for looking up dates for a calendar
create index if not exists calendar_dates_calendar_idx
on "ores_refdata_calendar_dates_tbl" (calendar_code)
where valid_to = ores_utility_infinity_timestamp_fn();

-- Index for finding calendars active on a date
create index if not exists calendar_dates_date_idx
on "ores_refdata_calendar_dates_tbl" (date)
where valid_to = ores_utility_infinity_timestamp_fn();

-- Unique constraint on active records for ON CONFLICT support
create unique index if not exists calendar_dates_uniq_idx
on "ores_refdata_calendar_dates_tbl" (tenant_id, calendar_code, date)
where valid_to = ores_utility_infinity_timestamp_fn();

create index if not exists calendar_dates_tenant_idx
on "ores_refdata_calendar_dates_tbl" (tenant_id)
where valid_to = ores_utility_infinity_timestamp_fn();

create or replace function ores_refdata_calendar_dates_insert_fn()
returns trigger as $$
declare
    current_version integer;
begin
    -- Validate tenant_id
    new.tenant_id := ores_iam_validate_tenant_fn(new.tenant_id);

    -- The actor is validated before the version management below: the
    -- validator accepts a username only while a current account row holds
    -- it, and a self write retires that row.
    new.modified_by := ores_iam_validate_account_username_fn(new.modified_by);

    -- Version management
    select version into current_version
    from "ores_refdata_calendar_dates_tbl"
    where tenant_id = new.tenant_id
    and calendar_code = new.calendar_code
    and date = new.date
    and valid_to = ores_utility_infinity_timestamp_fn()
    for update;

    if found then
        -- Version zero means one thing: no current link exists. So a create
        -- that collides with a live link is refused here, unless the writer
        -- states that it replaces whatever is there.
        if new.version = 0 then
            if not ores_utility_version_replace_allowed_fn() then
                perform ores_outcome_raise_fn(
                    'already_exists',
                    'calendar_dates',
                    'calendar_code');
            end if;
        elsif new.version != current_version then
            perform ores_outcome_raise_fn(
                'version_conflict',
                'calendar_dates',
                'calendar_code',
                new.version::text,
                current_version::text);
        end if;
        new.version = current_version + 1;

        -- Close existing record.
        -- clock_timestamp(), not current_timestamp: current_timestamp is
        -- frozen for the whole transaction, so a same-transaction
        -- multi-write to this row (e.g. the same junction pair touched
        -- twice in one transaction) would collide with itself.
        -- clock_timestamp() always advances.
        update "ores_refdata_calendar_dates_tbl"
        set valid_to = clock_timestamp()
        where tenant_id = new.tenant_id
        and calendar_code = new.calendar_code
        and date = new.date
        and valid_to = ores_utility_infinity_timestamp_fn()
        and valid_from < clock_timestamp();
    else
        new.version = 1;
    end if;

    new.valid_from = clock_timestamp();
    new.valid_to = ores_utility_infinity_timestamp_fn();

    new.performed_by = coalesce(ores_iam_current_service_fn(), current_user);
    new.acting_agent = coalesce(ores_iam_current_agent_fn(), '');

    new.change_reason_code := ores_dq_validate_change_reason_fn(new.tenant_id, new.change_reason_code);

    return new;
end;
$$ language plpgsql;

create or replace trigger ores_refdata_calendar_dates_insert_trg
before insert on "ores_refdata_calendar_dates_tbl"
for each row
execute function ores_refdata_calendar_dates_insert_fn();

create or replace rule ores_refdata_calendar_dates_delete_rule as
on delete to "ores_refdata_calendar_dates_tbl"
do instead
  update "ores_refdata_calendar_dates_tbl"
  set valid_to = clock_timestamp(),
      closed_by = coalesce(ores_iam_current_actor_fn(), current_user)
  where tenant_id = old.tenant_id
  and calendar_code = old.calendar_code
  and date = old.date
  -- A tenant reads the shared rows of the system tenant, so old can be one.
  -- The rule runs with the owner's rights, which row-level security does not
  -- bind, so the rule states the own-tenant limit itself.
  and tenant_id = ores_iam_current_tenant_id_fn()
  and valid_to = ores_utility_infinity_timestamp_fn();

create or replace function ores_refdata_calendar_dates_history_guard_fn()
returns trigger as $$
declare
    v_closed "ores_refdata_calendar_dates_tbl";
begin
    v_closed := old;
    v_closed.valid_to := new.valid_to;
    v_closed.closed_by := new.closed_by;
    if old.valid_to <> ores_utility_infinity_timestamp_fn()
       or v_closed is distinct from new
       or new.valid_to > clock_timestamp() then
        raise exception 'ores_refdata_calendar_dates_tbl: an update may only close a current row'
            using errcode = '55000';
    end if;
    return new;
end;
$$ language plpgsql set search_path = public, pg_temp;

create or replace trigger ores_refdata_calendar_dates_history_guard_trg
before update on "ores_refdata_calendar_dates_tbl"
for each row
execute function ores_refdata_calendar_dates_history_guard_fn();

-- =============================================================================
-- Row-level security: tenant isolation for Calendar Date
-- Every session reads its own rows and the system tenant's rows; writes
-- stay the current tenant's.
-- =============================================================================
alter table "ores_refdata_calendar_dates_tbl" enable row level security;

drop policy if exists calendar_dates_tbl_tenant_isolation_policy
    on "ores_refdata_calendar_dates_tbl";

create policy calendar_dates_tbl_tenant_isolation_policy
on "ores_refdata_calendar_dates_tbl"
for all using (
    tenant_id = ores_iam_current_tenant_id_fn()
)
with check (
    tenant_id = ores_iam_current_tenant_id_fn()
);

-- The read admits the system tenant's rows beside the caller's; the policy
-- above still binds every write to the caller's own rows, because a single
-- for-all policy that admitted them would let a tenant change or remove a
-- shared row. See doc/knowledge/security/data_read_across_tenants.org.
drop policy if exists calendar_dates_tbl_shared_reference_read_policy
    on "ores_refdata_calendar_dates_tbl";

create policy calendar_dates_tbl_shared_reference_read_policy
on "ores_refdata_calendar_dates_tbl"
for select using (
    tenant_id = ores_iam_current_tenant_id_fn()
    or tenant_id = ores_utility_system_tenant_id_fn()
);

create or replace function ores_refdata_calendar_dates_write_fn(
    p_calendar_code text[],
    p_tenant_id text[],
    p_date date[],
    p_version integer[],
    p_is_business_day boolean[],
    p_source text[],
    p_modified_by text[],
    p_performed_by text[],
    p_change_reason_code text[],
    p_change_commentary text[],
    p_closed_by text[]
)
returns table (action text, row_count bigint) as $$
#variable_conflict use_column
declare
    v_now constant timestamptz := clock_timestamp();
    v_rows constant integer := coalesce(cardinality(p_calendar_code), 0);
    v_performed_by constant text := coalesce(ores_iam_current_service_fn(), current_user);
    v_acting_agent constant text := coalesce(ores_iam_current_agent_fn(), '');
    v_key text;
    v_claimed integer;
    v_current integer;
    v_skipped bigint;
    v_updated bigint;
    v_written bigint;
begin
    if v_rows > 100000 then
        raise exception 'ores_refdata_calendar_dates_write_fn: % rows exceed the bound of 100000', v_rows
            using errcode = '54000';
    end if;
    if coalesce(cardinality(p_tenant_id), 0) <> v_rows
       or coalesce(cardinality(p_date), 0) <> v_rows
       or coalesce(cardinality(p_version), 0) <> v_rows
       or coalesce(cardinality(p_is_business_day), 0) <> v_rows
       or coalesce(cardinality(p_source), 0) <> v_rows
       or coalesce(cardinality(p_modified_by), 0) <> v_rows
       or coalesce(cardinality(p_change_reason_code), 0) <> v_rows
       or coalesce(cardinality(p_change_commentary), 0) <> v_rows
    then
        raise exception 'ores_refdata_calendar_dates_write_fn: the column arrays differ in length'
            using errcode = '22023';
    end if;
    if v_rows = 0 then
        return;
    end if;

    if to_regclass('pg_temp.ores_refdata_calendar_dates_write_set') is not null then
        drop table pg_temp.ores_refdata_calendar_dates_write_set;
    end if;
    create temporary table ores_refdata_calendar_dates_write_set on commit drop as
    select u.*, null::integer as current_version, 'created'::text as change
    from unnest(p_calendar_code, p_tenant_id::uuid[], p_date, p_version, p_is_business_day, p_source, p_modified_by, p_change_reason_code, p_change_commentary)
        as u(calendar_code, tenant_id, date, version, is_business_day, source, modified_by, change_reason_code, change_commentary);
    analyze pg_temp.ores_refdata_calendar_dates_write_set;

    update pg_temp.ores_refdata_calendar_dates_write_set s
    set tenant_id = r.resolved
    from (select d.tenant_id, ores_iam_validate_tenant_fn(d.tenant_id) as resolved
          from (select distinct tenant_id from pg_temp.ores_refdata_calendar_dates_write_set) d) r
    where s.tenant_id is not distinct from r.tenant_id
      and s.tenant_id is distinct from r.resolved;

    if exists (select 1 from pg_temp.ores_refdata_calendar_dates_write_set
               where tenant_id is distinct from ores_iam_current_tenant_id_fn()) then
        raise exception 'new row violates row-level security policy for table "ores_refdata_calendar_dates_tbl"'
            using errcode = '42501';
    end if;

    update pg_temp.ores_refdata_calendar_dates_write_set s
    set modified_by = r.resolved
    from (select d.modified_by, ores_iam_validate_account_username_fn(d.modified_by) as resolved
          from (select distinct modified_by from pg_temp.ores_refdata_calendar_dates_write_set) d) r
    where s.modified_by is not distinct from r.modified_by
      and s.modified_by is distinct from r.resolved;

    if exists (select 1 from pg_temp.ores_refdata_calendar_dates_write_set
               group by tenant_id, calendar_code, date
               having count(*) > 1) then
        raise exception 'ores_refdata_calendar_dates_write_fn: the set holds a key more than once'
            using errcode = '23505';
    end if;

    update pg_temp.ores_refdata_calendar_dates_write_set s
    set change_reason_code = r.resolved
    from (select d.tenant_id, d.change_reason_code,
                 ores_dq_validate_change_reason_fn(d.tenant_id, d.change_reason_code) as resolved
          from (select distinct tenant_id, change_reason_code
                from pg_temp.ores_refdata_calendar_dates_write_set) d) r
    where s.tenant_id = r.tenant_id
      and s.change_reason_code is not distinct from r.change_reason_code
      and s.change_reason_code is distinct from r.resolved;

    -- The current rows of the set's keys are locked in key order, so two calls
    -- over overlapping keys wait on each other rather than deadlock.
    update pg_temp.ores_refdata_calendar_dates_write_set s
    set current_version = c.version,
        change = case when true
                           and c.is_business_day is not distinct from s.is_business_day
                           and c.source is not distinct from s.source
                      then 'unchanged' else 'updated' end
    from (select t.*
          from "ores_refdata_calendar_dates_tbl" t
          join pg_temp.ores_refdata_calendar_dates_write_set w
            on t.tenant_id = w.tenant_id
           and t.calendar_code = w.calendar_code
           and t.date = w.date
          where t.valid_to = ores_utility_infinity_timestamp_fn()
          order by t.tenant_id, t.calendar_code, t.date
          for update of t) c
    where c.tenant_id = s.tenant_id
      and c.calendar_code = s.calendar_code
      and c.date = s.date;

    -- Version zero means that no current row exists, so a create that meets
    -- one is refused unless the writer states that it replaces whatever is
    -- there. Any other version must be the current one.
    if not ores_utility_version_replace_allowed_fn() then
        select s.calendar_code::text into v_key
        from pg_temp.ores_refdata_calendar_dates_write_set s
        where s.version = 0 and s.current_version is not null
        limit 1;
        if found then
            perform ores_outcome_raise_fn('already_exists', 'calendar_dates', 'calendar_code');
        end if;
    end if;
    select s.version, s.current_version into v_claimed, v_current
    from pg_temp.ores_refdata_calendar_dates_write_set s
    where s.version <> 0 and s.current_version is not null and s.version <> s.current_version
    limit 1;
    if found then
        perform ores_outcome_raise_fn('version_conflict', 'calendar_dates', 'calendar_code',
                                      v_claimed::text, v_current::text);
    end if;

    delete from pg_temp.ores_refdata_calendar_dates_write_set where change = 'unchanged';
    get diagnostics v_skipped = row_count;
    analyze pg_temp.ores_refdata_calendar_dates_write_set;

    update "ores_refdata_calendar_dates_tbl" t
    set valid_to = v_now
    from pg_temp.ores_refdata_calendar_dates_write_set s
    where s.change = 'updated'
      and t.tenant_id = s.tenant_id
      and t.calendar_code = s.calendar_code
      and t.date = s.date
      and t.valid_to = ores_utility_infinity_timestamp_fn()
      and t.valid_from < v_now;
    get diagnostics v_updated = row_count;

    insert into "ores_refdata_calendar_dates_tbl" (
        calendar_code, tenant_id, date, version, is_business_day, source,
        modified_by, performed_by, acting_agent, change_reason_code, change_commentary, valid_from, valid_to)
    select calendar_code, tenant_id, date, coalesce(current_version, 0) + 1, is_business_day, source,
           modified_by, v_performed_by, v_acting_agent, change_reason_code, change_commentary, v_now,
           ores_utility_infinity_timestamp_fn()
    from pg_temp.ores_refdata_calendar_dates_write_set;
    get diagnostics v_written = row_count;

    return query values ('created', v_written - v_updated),
                        ('updated', v_updated),
                        ('skipped', v_skipped);
end;
$$ language plpgsql security definer
set search_path = public, pg_temp
set session_replication_role = replica
-- Every join here matches the set on its whole key, so a hash join is the
-- plan. Rows written moments before have no statistics yet, and the planner
-- then takes a merge join on the leading columns alone, which compares every
-- pair of a set that shares them.
set enable_mergejoin = off;

revoke execute on function ores_refdata_calendar_dates_write_fn from public;
