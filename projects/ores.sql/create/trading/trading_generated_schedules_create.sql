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
 * Generated Schedule Table
 *
 * One row per schedule the engine computed for a leg of a trade.
 *
 * A trade states a schedule as rules or as a list of dates, and
 * instrument_schedule holds what it states. A rule states no date: a
 * calendar expands it. This table and its child, generated_schedule_date,
 * hold what the expansion gave, so the dates a leg pays and fixes on can be
 * read and joined without the engine.
 *
 * The rows are computed and not stated. They are kept apart from the stated
 * schedule so that a reader of a trade's economics, such as an export of the
 * document, never meets a date the document did not state.
 *
 * Each row carries its provenance: the stated schedule it was generated from,
 * the first and the last day of the calendar horizon the engine read, and the
 * time of the computation. A change to the stated schedule or to a calendar
 * marks the row stale. A stale row still holds the dates of the earlier
 * computation; a later run of the engine replaces them.
 */

create table if not exists "ores_trading_generated_schedules_tbl" (
    "trade_id" uuid not null,
    "owner_role" text not null,
    "owner_number" integer not null,
    "generated_kind" text not null,
    "tenant_id" uuid not null,
    "version" integer not null,
    "source_schedule_role" text not null,
    "source_sequence_number" integer not null,
    "horizon_first" date not null,
    "horizon_last" date not null,
    "calendar_codes" text not null,
    "computed_at" timestamp with time zone not null,
    "is_stale" boolean not null,
    "modified_by" text not null,
    "performed_by" text not null,
    "acting_agent" text not null default '',
    "change_reason_code" text not null,
    "change_commentary" text not null,
    "valid_from" timestamp with time zone not null,
    "valid_to" timestamp with time zone not null,
    primary key (tenant_id, trade_id, owner_role, owner_number, generated_kind, valid_from, valid_to),
    exclude using gist (
        tenant_id WITH =,
        trade_id WITH =,
        owner_role WITH =,
        owner_number WITH =,
        generated_kind WITH =,
        tstzrange(valid_from, valid_to) WITH &&
    ),
    check ("valid_from" < "valid_to"),
    check ("trade_id" <> ores_utility_nil_uuid_fn()),
    check ("owner_role" <> ''),
    check ("generated_kind" <> ''),
    check ("owner_role" in ('trs_funding', 'repo', 'ascot_swap', 'option', 'trs', 'swap', 'tranches', 'scripted')),
    check ("owner_number" > 0),
    check ("generated_kind" in ('period_dates', 'fixing_dates')),
    check ("source_sequence_number" > 0),
    check ("horizon_first" <= "horizon_last")
);

-- Version uniqueness for optimistic concurrency
create unique index if not exists generated_schedules_version_uniq_idx
on "ores_trading_generated_schedules_tbl" (tenant_id, trade_id, owner_role, owner_number, generated_kind, version)
where valid_to = ores_utility_infinity_timestamp_fn();

create unique index if not exists generated_schedules_id_uniq_idx
on "ores_trading_generated_schedules_tbl" (tenant_id, trade_id, owner_role, owner_number, generated_kind)
where valid_to = ores_utility_infinity_timestamp_fn();

create index if not exists generated_schedules_tenant_idx
on "ores_trading_generated_schedules_tbl" (tenant_id)
where valid_to = ores_utility_infinity_timestamp_fn();

create index if not exists generated_schedules_horizon_last_idx
on "ores_trading_generated_schedules_tbl" (horizon_last)
where valid_to = ores_utility_infinity_timestamp_fn();

create or replace function ores_trading_generated_schedules_insert_fn()
returns trigger as $$
declare
    current_version integer;
begin
    -- Validate tenant_id
    NEW.tenant_id := ores_iam_validate_tenant_fn(NEW.tenant_id);

    -- Validate trade_id (soft FK to ores_trading_trades_tbl)
    if not exists (
        select 1 from ores_trading_trades_tbl
        where tenant_id = NEW.tenant_id
          and id = NEW.trade_id
          and valid_to = ores_utility_infinity_timestamp_fn()
    ) then
        raise exception 'Invalid trade_id: %. Trade must exist for tenant.', NEW.trade_id
            using errcode = '23503';
    end if;

    -- Validate change_reason_code
    NEW.change_reason_code := ores_dq_validate_change_reason_fn(NEW.tenant_id, NEW.change_reason_code);

    -- The actor is validated before the version management and any parent
    -- touch below: the validator accepts a username only while a current
    -- account row holds it, and a self write retires that row.
    NEW.modified_by := ores_iam_validate_account_username_fn(NEW.modified_by);

    -- Version management
    select version into current_version
    from "ores_trading_generated_schedules_tbl"
    where tenant_id = NEW.tenant_id
      and trade_id = NEW.trade_id and owner_role = NEW.owner_role and owner_number = NEW.owner_number and generated_kind = NEW.generated_kind
      and valid_to = ores_utility_infinity_timestamp_fn()
    for update;

    if found then
        -- The write states what it believes about the row, and the store is
        -- what decides. Version zero means one thing: no current row exists.
        -- So a create that collides with a live row is refused here, for every
        -- client, rather than by a check each client has to remember.
        if NEW.version = 0 then
            if not ores_utility_version_replace_allowed_fn() then
                perform ores_outcome_raise_fn(
                    'already_exists',
                    'generated_schedule',
                    'trade_id');
            end if;
        elsif NEW.version != current_version then
            perform ores_outcome_raise_fn(
                'version_conflict',
                'generated_schedule',
                'trade_id',
                NEW.version::text,
                current_version::text);
        end if;
        NEW.version = current_version + 1;
        -- clock_timestamp(), not current_timestamp: current_timestamp is
        -- frozen for the whole transaction, so a same-transaction
        -- multi-write to this row (e.g. a composite entity's parent
        -- touched twice by two different children in one transaction)
        -- would collide with itself. clock_timestamp() always advances.
        update "ores_trading_generated_schedules_tbl"
        set valid_to = clock_timestamp()
        where tenant_id = NEW.tenant_id
          and trade_id = NEW.trade_id and owner_role = NEW.owner_role and owner_number = NEW.owner_number and generated_kind = NEW.generated_kind
          and valid_to = ores_utility_infinity_timestamp_fn()
          and valid_from < clock_timestamp();
    else
        NEW.version = 1;
    end if;

    NEW.valid_from = clock_timestamp();
    NEW.valid_to = ores_utility_infinity_timestamp_fn();
    NEW.performed_by = coalesce(ores_iam_current_service_fn(), current_user);
    NEW.acting_agent = coalesce(ores_iam_current_agent_fn(), '');

    return NEW;
end;
$$ language plpgsql security definer set search_path = public, pg_temp;

create or replace trigger ores_trading_generated_schedules_insert_trg
before insert on "ores_trading_generated_schedules_tbl"
for each row execute function ores_trading_generated_schedules_insert_fn();

create or replace rule ores_trading_generated_schedules_delete_rule as
on delete to "ores_trading_generated_schedules_tbl" do instead (
    update "ores_trading_generated_schedules_tbl"
    set valid_to = clock_timestamp()
    where tenant_id = OLD.tenant_id
      and trade_id = OLD.trade_id and owner_role = OLD.owner_role and owner_number = OLD.owner_number and generated_kind = OLD.generated_kind
      and valid_to = ores_utility_infinity_timestamp_fn();
);

-- =============================================================================
-- Row-level security: tenant isolation for Generated Schedule
-- =============================================================================
alter table ores_trading_generated_schedules_tbl enable row level security;

drop policy if exists generated_schedules_tbl_tenant_isolation_policy
    on ores_trading_generated_schedules_tbl;

create policy generated_schedules_tbl_tenant_isolation_policy
on ores_trading_generated_schedules_tbl
for all using (
    tenant_id = ores_iam_current_tenant_id_fn()
)
with check (
    tenant_id = ores_iam_current_tenant_id_fn()
);
