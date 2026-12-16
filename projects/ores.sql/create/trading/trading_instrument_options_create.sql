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
 * Instrument Option Table
 *
 * One row per instrument whose document stated an option block, keyed to
 * the instrument.
 *
 * The bond option and the ascot both state the same optionData element,
 * and the equity, FX and commodity products state it too. The nine bond
 * tables carry the option's type and its strike and nothing else, so this
 * table holds the block: the exercise and payment terms, the settlement
 * terms, and the four nested groups whose lists get child tables of
 * their own.
 *
 * A member the document omits is a null column. Three members are
 * themselves groups whose every member is optional, so a null column set
 * cannot say whether the document stated the group and left it bare or
 * omitted it. Each of those three carries a flag on this row:
 * has_exercise_data, has_payment_data and has_settlement_data.
 *
 * The schema types the premium amount, the premium pay date and the
 * several flags as text or as its own bool, which enumerates thirteen
 * spellings, so a decoded form would not re-emit what the document held.
 * The premium amount and the two settlement dates are typed here and the
 * boundary converts, as the family's end_date does.
 */

create table if not exists "ores_trading_instrument_options_tbl" (
    "trade_id" uuid not null,
    "tenant_id" uuid not null,
    "version" integer not null,
    "trade_activity_id" uuid not null,
    "long_short" text not null,
    "option_type" text null,
    "payoff_type" text null,
    "payoff_type_2" text null,
    "style" text null,
    "notice_period" text null,
    "notice_calendar" text null,
    "notice_convention" text null,
    "mid_coupon_exercise" text null,
    "settlement" text null,
    "settlement_method" text null,
    "pay_off_at_expiry" text null,
    "premium_amount" numeric(38, 12) null,
    "premium_currency" text null,
    "premium_pay_date" date null,
    "exercise_fee_settlement_period" text null,
    "exercise_fee_settlement_calendar" text null,
    "exercise_fee_settlement_convention" text null,
    "automatic_exercise" text null,
    "has_exercise_data" boolean not null,
    "exercise_date" date null,
    "exercise_price" numeric(38, 12) null,
    "has_payment_data" boolean not null,
    "payment_lag" integer null,
    "payment_calendar" text null,
    "payment_convention" text null,
    "payment_relative_to" text null,
    "has_settlement_data" boolean not null,
    "settlement_pay_currency" text null,
    "settlement_fx_index" text null,
    "settlement_fixing_date" date null,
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
    check ("long_short" in ('Long', 'Short')),
    check ("option_type" is null or "option_type" in ('Call', 'Put')),
    check ("payoff_type" is null or "payoff_type" in ('Accumulator', 'Asian', 'AverageStrike', 'BestOfAssetOrCash', 'Decumulator', 'MaxRainbow', 'MinRainbow', 'TargetExact', 'TargetFull', 'Vanilla', 'WorstOfAssetOrCash')),
    check ("payoff_type_2" is null or "payoff_type_2" in ('Accumulator', 'Asian', 'AverageStrike', 'BestOfAssetOrCash', 'Decumulator', 'MaxRainbow', 'MinRainbow', 'TargetExact', 'TargetFull', 'Vanilla', 'WorstOfAssetOrCash'))
);

-- Version uniqueness for optimistic concurrency
create unique index if not exists instrument_options_version_uniq_idx
on "ores_trading_instrument_options_tbl" (tenant_id, trade_id, version)
where valid_to = ores_utility_infinity_timestamp_fn();

create unique index if not exists instrument_options_id_uniq_idx
on "ores_trading_instrument_options_tbl" (tenant_id, trade_id)
where valid_to = ores_utility_infinity_timestamp_fn();

create index if not exists instrument_options_tenant_idx
on "ores_trading_instrument_options_tbl" (tenant_id)
where valid_to = ores_utility_infinity_timestamp_fn();

create or replace function ores_trading_instrument_options_insert_fn()
returns trigger as $$
declare
    current_version integer;
begin
    -- Validate tenant_id
    NEW.tenant_id := ores_iam_validate_tenant_fn(NEW.tenant_id);

    -- Validate notice_calendar (optional soft FK to ores_refdata_calendars_tbl)
    if NEW.notice_calendar is not null then
        if not ores_refdata_calendar_expression_valid_fn(NEW.notice_calendar) then
            raise exception 'Invalid notice_calendar: %. It is not a platform calendar code, or codes joined by commas.', NEW.notice_calendar
                using errcode = '23503';
        end if;
    end if;

    -- Validate exercise_fee_settlement_calendar (optional soft FK to ores_refdata_calendars_tbl)
    if NEW.exercise_fee_settlement_calendar is not null then
        if not ores_refdata_calendar_expression_valid_fn(NEW.exercise_fee_settlement_calendar) then
            raise exception 'Invalid exercise_fee_settlement_calendar: %. It is not a platform calendar code, or codes joined by commas.', NEW.exercise_fee_settlement_calendar
                using errcode = '23503';
        end if;
    end if;

    -- Validate payment_calendar (optional soft FK to ores_refdata_calendars_tbl)
    if NEW.payment_calendar is not null then
        if not ores_refdata_calendar_expression_valid_fn(NEW.payment_calendar) then
            raise exception 'Invalid payment_calendar: %. It is not a platform calendar code, or codes joined by commas.', NEW.payment_calendar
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

    -- Validate long_short (soft FK to ores_trading_long_short_types_tbl)
    if not exists (
        select 1 from ores_trading_long_short_types_tbl
        where tenant_id = ores_utility_system_tenant_id_fn()
          and code = NEW.long_short
          and valid_to = ores_utility_infinity_timestamp_fn()
    ) then
        raise exception 'Invalid long_short: %. No active long/short type found with this code.', NEW.long_short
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

    -- Validate style (optional soft FK to ores_trading_exercise_types_tbl)
    if NEW.style is not null then
        if not exists (
            select 1 from ores_trading_exercise_types_tbl
            where tenant_id = ores_utility_system_tenant_id_fn()
              and code = NEW.style
              and valid_to = ores_utility_infinity_timestamp_fn()
        ) then
            raise exception 'Invalid style: %. No active exercise type found with this code.', NEW.style
                using errcode = '23503';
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
    from "ores_trading_instrument_options_tbl"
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
                    'instrument_option',
                    'trade_id');
            end if;
        elsif NEW.version != current_version then
            perform ores_outcome_raise_fn(
                'version_conflict',
                'instrument_option',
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
        update "ores_trading_instrument_options_tbl"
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

create or replace trigger ores_trading_instrument_options_insert_trg
before insert on "ores_trading_instrument_options_tbl"
for each row execute function ores_trading_instrument_options_insert_fn();

create or replace rule ores_trading_instrument_options_delete_rule as
on delete to "ores_trading_instrument_options_tbl" do instead (
    update "ores_trading_instrument_options_tbl"
    set valid_to = clock_timestamp()
    where tenant_id = OLD.tenant_id
      and trade_id = OLD.trade_id
      and valid_to = ores_utility_infinity_timestamp_fn();
);

-- =============================================================================
-- Row-level security: tenant isolation for Instrument Option
-- =============================================================================
alter table ores_trading_instrument_options_tbl enable row level security;

drop policy if exists instrument_options_tbl_tenant_isolation_policy
    on ores_trading_instrument_options_tbl;

create policy instrument_options_tbl_tenant_isolation_policy
on ores_trading_instrument_options_tbl
for all using (
    tenant_id = ores_iam_current_tenant_id_fn()
)
with check (
    tenant_id = ores_iam_current_tenant_id_fn()
);
