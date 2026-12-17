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
 * FX Barrier Option Instrument Table
 *
 * Routes ORE product types: FxBarrierOption, FxDoubleBarrierOption,
 * FxEuropeanBarrierOption, FxKIKOBarrierOption, FxGenericBarrierOption.
 * A row states at least one level, and the level sits in lower_barrier or
 * upper_barrier by the style's direction.
 */

create table if not exists "ores_trading_fx_barrier_option_instruments_tbl" (
    "trade_id" uuid not null,
    "tenant_id" uuid not null,
    "version" integer not null,
    "trade_type_code" text not null,
    "party_id" uuid not null,
    "trade_activity_id" uuid not null,
    "bought_currency" text not null,
    "bought_amount" numeric(38, 12) not null,
    "sold_currency" text not null,
    "sold_amount" numeric(38, 12) not null,
    "option_type" text null,
    "expiry_date" date not null,
    "settlement" text null,
    "barrier_type" text not null,
    "lower_barrier" numeric(38, 12) null,
    "upper_barrier" numeric(38, 12) null,
    "underlying_code" text null,
    "barrier_start_date" date null,
    "barrier_calendar" text null,
    "barrier_fixing_index" text null,
    "quantity" double precision null,
    "strike" numeric(38, 12) null,
    "amount" numeric(38, 12) null,
    "settlement_date" date null,
    "kiko_type" text null,
    "description" text null,
    "modified_by" text not null,
    "performed_by" text not null,
    "acting_agent" text not null default '',
    "change_reason_code" text not null,
    "change_commentary" text not null,
    "valid_from" timestamp with time zone not null,
    "valid_to" timestamp with time zone not null,
    primary key (tenant_id, trade_id, valid_from, valid_to),
    exclude using gist (
        tenant_id WITH =,
        trade_id WITH =,
        tstzrange(valid_from, valid_to) WITH &&
    ),
    check ("valid_from" < "valid_to"),
    check ("trade_id" <> ores_utility_nil_uuid_fn()),
    check ("trade_type_code" in ('FxBarrierOption', 'FxDoubleBarrierOption', 'FxEuropeanBarrierOption', 'FxGenericBarrierOption', 'FxKIKOBarrierOption')),
    check ("trade_type_code" = 'FxGenericBarrierOption' or "bought_amount" > 0),
    check ("trade_type_code" = 'FxGenericBarrierOption' or "sold_amount" > 0),
    check ("bought_currency" <> ''),
    check ("trade_type_code" = 'FxGenericBarrierOption' or "sold_currency" <> ''),
    check ("lower_barrier" is null or "lower_barrier" > 0),
    check ("upper_barrier" is null or "upper_barrier" > 0),
    check ("lower_barrier" is not null or "upper_barrier" is not null),
    check (("trade_type_code" <> 'FxDoubleBarrierOption') or ("lower_barrier" is not null and "upper_barrier" is not null))
);

-- Version uniqueness for optimistic concurrency
create unique index if not exists fx_barrier_option_instruments_version_uniq_idx
on "ores_trading_fx_barrier_option_instruments_tbl" (tenant_id, trade_id, version)
where valid_to = ores_utility_infinity_timestamp_fn();

create unique index if not exists fx_barrier_option_instruments_id_uniq_idx
on "ores_trading_fx_barrier_option_instruments_tbl" (tenant_id, trade_id)
where valid_to = ores_utility_infinity_timestamp_fn();

create index if not exists fx_barrier_option_instruments_tenant_idx
on "ores_trading_fx_barrier_option_instruments_tbl" (tenant_id)
where valid_to = ores_utility_infinity_timestamp_fn();

create index if not exists fx_barrier_option_instruments_party_idx
on "ores_trading_fx_barrier_option_instruments_tbl" (tenant_id, party_id)
where valid_to = ores_utility_infinity_timestamp_fn();

create or replace function ores_trading_fx_barrier_option_instruments_insert_fn()
returns trigger as $$
declare
    current_version integer;
begin
    -- Validate tenant_id
    NEW.tenant_id := ores_iam_validate_tenant_fn(NEW.tenant_id);

    -- Set party_id from session context
    NEW.party_id := current_setting('app.current_party_id')::uuid;

    -- Validate barrier_calendar (optional soft FK to ores_refdata_calendars_tbl)
    if NEW.barrier_calendar is not null then
        if not ores_refdata_calendar_expression_valid_fn(NEW.barrier_calendar) then
            raise exception 'Invalid barrier_calendar: %. It is not a platform calendar code, or codes joined by commas.', NEW.barrier_calendar
                using errcode = '23503';
        end if;
    end if;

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

    -- Validate trade_activity_id (soft FK to ores_trading_trade_activities_tbl)
    if not exists (
        select 1 from ores_trading_trade_activities_tbl
        where tenant_id = NEW.tenant_id
          and id = NEW.trade_activity_id
          and valid_to = ores_utility_infinity_timestamp_fn()
    ) then
        raise exception 'Invalid trade_activity_id: %. No active trade activity found with this id.', NEW.trade_activity_id
            using errcode = '23503';
    end if;

    -- Validate option_type (optional soft FK to ores_trading_option_types_tbl)
    if NEW.option_type is not null then
        if not exists (
            select 1 from ores_trading_option_types_tbl
            where tenant_id = ores_utility_system_tenant_id_fn()
              and code = NEW.option_type
              and valid_to = ores_utility_infinity_timestamp_fn()
        ) then
            raise exception 'Invalid option_type: %. No active option type found with this code.', NEW.option_type
                using errcode = '23503';
        end if;
    end if;

    -- Validate barrier_type (soft FK to ores_trading_barrier_types_tbl)
    if not exists (
        select 1 from ores_trading_barrier_types_tbl
        where tenant_id = ores_utility_system_tenant_id_fn()
          and code = NEW.barrier_type
          and valid_to = ores_utility_infinity_timestamp_fn()
    ) then
        raise exception 'Invalid barrier_type: %. No active barrier type found with this code.', NEW.barrier_type
            using errcode = '23503';
    end if;

    -- Validate settlement (optional soft FK to ores_trading_settlement_types_tbl)
    if NEW.settlement is not null then
        if not exists (
            select 1 from ores_trading_settlement_types_tbl
            where tenant_id = ores_utility_system_tenant_id_fn()
              and code = NEW.settlement
              and valid_to = ores_utility_infinity_timestamp_fn()
        ) then
            raise exception 'Invalid settlement: %. No active settlement type found with this code.', NEW.settlement
                using errcode = '23503';
        end if;
    end if;

    if NEW.trade_type_code = 'FxBarrierOption' then
        if exists (
            select 1 from ores_trading_barrier_types_tbl
            where tenant_id = ores_utility_system_tenant_id_fn()
              and code = NEW.barrier_type
              and direction = 'Up'
              and valid_to = ores_utility_infinity_timestamp_fn()
        ) and not (NEW.lower_barrier is null and NEW.upper_barrier is not null) then
            raise exception 'Invalid barrier levels for %: an Up barrier states the upper level only.',
                NEW.barrier_type using errcode = '23514';
        end if;
        if exists (
            select 1 from ores_trading_barrier_types_tbl
            where tenant_id = ores_utility_system_tenant_id_fn()
              and code = NEW.barrier_type
              and direction = 'Down'
              and valid_to = ores_utility_infinity_timestamp_fn()
        ) and not (NEW.lower_barrier is not null and NEW.upper_barrier is null) then
            raise exception 'Invalid barrier levels for %: a Down barrier states the lower level only.',
                NEW.barrier_type using errcode = '23514';
        end if;
    end if;
    -- Validate change_reason_code
    NEW.change_reason_code := ores_dq_validate_change_reason_fn(NEW.tenant_id, NEW.change_reason_code);

    -- The actor is validated before the version management and any parent
    -- touch below: the validator accepts a username only while a current
    -- account row holds it, and a self write retires that row.
    NEW.modified_by := ores_iam_validate_account_username_fn(NEW.modified_by);

    -- Version management
    select version into current_version
    from "ores_trading_fx_barrier_option_instruments_tbl"
    where tenant_id = NEW.tenant_id
      and trade_id = NEW.trade_id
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
                    'fx_barrier_option_instrument',
                    'trade_id');
            end if;
        elsif NEW.version != current_version then
            perform ores_outcome_raise_fn(
                'version_conflict',
                'fx_barrier_option_instrument',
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
        update "ores_trading_fx_barrier_option_instruments_tbl"
        set valid_to = clock_timestamp()
        where tenant_id = NEW.tenant_id
          and trade_id = NEW.trade_id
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

create or replace trigger ores_trading_fx_barrier_option_instruments_insert_trg
before insert on "ores_trading_fx_barrier_option_instruments_tbl"
for each row execute function ores_trading_fx_barrier_option_instruments_insert_fn();

create or replace rule ores_trading_fx_barrier_option_instruments_delete_rule as
on delete to "ores_trading_fx_barrier_option_instruments_tbl" do instead (
    update "ores_trading_fx_barrier_option_instruments_tbl"
    set valid_to = clock_timestamp()
    where tenant_id = OLD.tenant_id
      and trade_id = OLD.trade_id
      and valid_to = ores_utility_infinity_timestamp_fn();
);
