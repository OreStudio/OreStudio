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
 * Commodity Instrument Table
 *
 * Represents every commodity product type ORE states. trade_type_code
 * discriminates the exact product, and each optional field block is null
 * when the sub-type does not state it: the option block for option
 * products, the pricing block for average-price and spread products, and
 * the exotic block for variance, accumulator, barrier and basket
 * products.
 *
 * A basket product's constituents are not a column: each is a row of
 * ores.trading.commodity_basket_constituent, keyed to this instrument and
 * its ordinal in the document. A text column held the list as a JSON array
 * and could not be typed, indexed or questioned, so the collection is a
 * child table now.
 */

create table if not exists "ores_trading_commodity_instruments_tbl" (
    "trade_id" uuid not null,
    "tenant_id" uuid not null,
    "version" integer not null,
    "trade_type_code" text not null,
    "party_id" uuid not null,
    "trade_activity_id" uuid not null,
    "commodity_code" text not null,
    "currency" text not null,
    "quantity" double precision not null,
    "unit" text null,
    "start_date" date null,
    "maturity_date" date null,
    "fixed_price" numeric(38, 12) null,
    "option_type" text null,
    "strike_price" numeric(38, 12) null,
    "exercise_type" text null,
    "average_type" text null,
    "averaging_start_date" date null,
    "averaging_end_date" date null,
    "window_end_date" date null,
    "spread_commodity_code" text null,
    "spread_amount" numeric(38, 12) null,
    "strip_frequency_code" text null,
    "variance_strike" double precision null,
    "accumulation_amount" numeric(38, 12) null,
    "knock_out_barrier" numeric(38, 12) null,
    "barrier_type" text null,
    "lower_barrier" numeric(38, 12) null,
    "upper_barrier" numeric(38, 12) null,
    "day_count_fraction_code" text null,
    "payment_frequency_code" text null,
    "swaption_expiry_date" date null,
    "calendar" text null,
    "moment_type" text null,
    "add_past_dividends" boolean null,
    "pay_relative_to" text null,
    "quantity_frequency" text null,
    "delivery_roll_days" integer null,
    "future_month_offset" integer null,
    "include_period_end" boolean null,
    "position" text null,
    "delivery_date" date null,
    "delivery_start" integer null,
    "delivery_end" integer null,
    "fva_date" date null,
    "premium_date" date null,
    "settlement_date" date null,
    "implied_vol_strike" double precision null,
    "reset_strike" numeric(38, 12) null,
    "trigger_type" text null,
    "trigger_price" numeric(38, 12) null,
    "premium_amount" numeric(38, 12) null,
    "target_amount" numeric(38, 12) null,
    "multiplier" numeric(38, 12) null,
    "cap" numeric(38, 12) null,
    "trigger_level" numeric(38, 12) null,
    "reset_minimum" numeric(38, 12) null,
    "strike_date" date null,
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
    check ("trade_type_code" in ('CommodityForwardVolatilityAgreement', 'IntradayPowerForward', 'CommodityForward', 'CommodityOption', 'CommodityDigitalOption', 'CommodityDigitalAveragePriceOption', 'CommodityAsianOption', 'CommodityAveragePriceOption', 'CommoditySpreadOption', 'CommodityOptionStrip', 'CommoditySwap', 'CommoditySwaption', 'CommodityVarianceSwap', 'CommodityBasketVarianceSwap', 'CommodityAccumulator', 'CommodityTaRF', 'CommodityWorstOfBasketSwap', 'CommodityBestEntryOption', 'CommodityWindowBarrierOption', 'CommodityGenericBarrierOption', 'CommodityBasketOption', 'CommodityRainbowOption', 'CommodityStrikeResettableOption', 'CommodityPosition')),
    check ("quantity" > 0 or ("quantity" = 0 and "accumulation_amount" is not null)),
    check ("commodity_code" <> ''),
    check ("currency" <> ''),
    check ("unit" is null or "unit" <> ''),
    check ("option_type" is null or "option_type" in ('Call', 'Put')),
    check ("exercise_type" is null or "exercise_type" in ('European', 'American')),
    check ("average_type" is null or "average_type" in ('Arithmetic', 'Geometric')),
    check ("barrier_type" is null or "barrier_type" in ('UpAndIn', 'UpAndOut', 'DownAndIn', 'DownAndOut')),
    check ("payment_frequency_code" is null or "payment_frequency_code" in ('Once', 'Annual', 'Semiannual', 'Quarterly', 'Bimonthly', 'Monthly', 'Lunarmonth', 'Weekly', 'Daily'))
);

-- Version uniqueness for optimistic concurrency
create unique index if not exists commodity_instruments_version_uniq_idx
on "ores_trading_commodity_instruments_tbl" (tenant_id, trade_id, version)
where valid_to = ores_utility_infinity_timestamp_fn();

create unique index if not exists commodity_instruments_id_uniq_idx
on "ores_trading_commodity_instruments_tbl" (tenant_id, trade_id)
where valid_to = ores_utility_infinity_timestamp_fn();

create index if not exists commodity_instruments_tenant_idx
on "ores_trading_commodity_instruments_tbl" (tenant_id)
where valid_to = ores_utility_infinity_timestamp_fn();

create index if not exists commodity_instruments_party_idx
on "ores_trading_commodity_instruments_tbl" (tenant_id, party_id)
where valid_to = ores_utility_infinity_timestamp_fn();

create index if not exists commodity_instruments_trade_type_idx
on "ores_trading_commodity_instruments_tbl" (tenant_id, trade_type_code)
where valid_to = ores_utility_infinity_timestamp_fn();

create or replace function ores_trading_commodity_instruments_insert_fn()
returns trigger as $$
declare
    current_version integer;
begin
    -- Validate tenant_id
    NEW.tenant_id := ores_iam_validate_tenant_fn(NEW.tenant_id);

    -- Set party_id from session context
    NEW.party_id := current_setting('app.current_party_id')::uuid;

    -- Validate calendar (optional soft FK to ores_refdata_calendars_tbl)
    if NEW.calendar is not null then
        if not ores_refdata_calendar_expression_valid_fn(NEW.calendar) then
            raise exception 'Invalid calendar: %. It is not a platform calendar code, or codes joined by commas.', NEW.calendar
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

    -- Validate exercise_type (optional soft FK to ores_trading_exercise_types_tbl)
    if NEW.exercise_type is not null then
        if not exists (
            select 1 from ores_trading_exercise_types_tbl
            where tenant_id = ores_utility_system_tenant_id_fn()
              and code = NEW.exercise_type
              and valid_to = ores_utility_infinity_timestamp_fn()
        ) then
            raise exception 'Invalid exercise_type: %. No active exercise type found with this code.', NEW.exercise_type
                using errcode = '23503';
        end if;
    end if;

    -- Validate barrier_type (optional soft FK to ores_trading_barrier_types_tbl)
    if NEW.barrier_type is not null then
        if not exists (
            select 1 from ores_trading_barrier_types_tbl
            where tenant_id = ores_utility_system_tenant_id_fn()
              and code = NEW.barrier_type
              and valid_to = ores_utility_infinity_timestamp_fn()
        ) then
            raise exception 'Invalid barrier_type: %. No active barrier type found with this code.', NEW.barrier_type
                using errcode = '23503';
        end if;
    end if;

    -- Validate average_type (optional soft FK to ores_trading_average_types_tbl)
    if NEW.average_type is not null then
        if not exists (
            select 1 from ores_trading_average_types_tbl
            where tenant_id = ores_utility_system_tenant_id_fn()
              and code = NEW.average_type
              and valid_to = ores_utility_infinity_timestamp_fn()
        ) then
            raise exception 'Invalid average_type: %. No active average type found with this code.', NEW.average_type
                using errcode = '23503';
        end if;
    end if;

    -- Validate moment_type (optional soft FK to ores_trading_moment_types_tbl)
    if NEW.moment_type is not null then
        if not exists (
            select 1 from ores_trading_moment_types_tbl
            where tenant_id = ores_utility_system_tenant_id_fn()
              and code = NEW.moment_type
              and valid_to = ores_utility_infinity_timestamp_fn()
        ) then
            raise exception 'Invalid moment_type: %. No active moment type found with this code.', NEW.moment_type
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
    from "ores_trading_commodity_instruments_tbl"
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
                    'commodity_instrument',
                    'trade_id');
            end if;
        elsif NEW.version != current_version then
            perform ores_outcome_raise_fn(
                'version_conflict',
                'commodity_instrument',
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
        update "ores_trading_commodity_instruments_tbl"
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

create or replace trigger ores_trading_commodity_instruments_insert_trg
before insert on "ores_trading_commodity_instruments_tbl"
for each row execute function ores_trading_commodity_instruments_insert_fn();

-- The rows this row owns, closed when it is deleted. A function and not a
-- rule body, because the rule resolves the tables it names when it is
-- created and a child may be created after its parent; a plpgsql body
-- resolves them when it runs.
create or replace function ores_trading_commodity_instruments_cascade_delete_fn(
    p_row "ores_trading_commodity_instruments_tbl")
returns void as $$
begin
    -- Close every row this row owns, so one delete removes the family and
    -- not the header alone. The store enforces it, so every caller gets it.
    delete from "ores_trading_swap_legs_tbl"
    where tenant_id = p_row.tenant_id
      and trade_id = p_row.trade_id;
    delete from "ores_trading_swap_leg_amounts_tbl"
    where tenant_id = p_row.tenant_id
      and trade_id = p_row.trade_id;
    delete from "ores_trading_swap_leg_rates_tbl"
    where tenant_id = p_row.tenant_id
      and trade_id = p_row.trade_id;
    delete from "ores_trading_swap_leg_amortizations_tbl"
    where tenant_id = p_row.tenant_id
      and trade_id = p_row.trade_id;
    delete from "ores_trading_swap_leg_indexings_tbl"
    where tenant_id = p_row.tenant_id
      and trade_id = p_row.trade_id;
    delete from "ores_trading_instrument_barriers_tbl"
    where tenant_id = p_row.tenant_id
      and trade_id = p_row.trade_id;
    delete from "ores_trading_instrument_barrier_levels_tbl"
    where tenant_id = p_row.tenant_id
      and trade_id = p_row.trade_id;
    delete from "ores_trading_instrument_underlyings_tbl"
    where tenant_id = p_row.tenant_id
      and trade_id = p_row.trade_id;
    delete from "ores_trading_instrument_strikes_tbl"
    where tenant_id = p_row.tenant_id
      and trade_id = p_row.trade_id;
    delete from "ores_trading_instrument_schedules_tbl"
    where tenant_id = p_row.tenant_id
      and trade_id = p_row.trade_id;
    delete from "ores_trading_instrument_schedule_dates_tbl"
    where tenant_id = p_row.tenant_id
      and trade_id = p_row.trade_id;
end;
$$ language plpgsql security definer set search_path = public, pg_temp;

create or replace rule ores_trading_commodity_instruments_delete_rule as
on delete to "ores_trading_commodity_instruments_tbl" do instead (
    select ores_trading_commodity_instruments_cascade_delete_fn(OLD);
    update "ores_trading_commodity_instruments_tbl"
    set valid_to = clock_timestamp()
    where tenant_id = OLD.tenant_id
      and trade_id = OLD.trade_id
      and valid_to = ores_utility_infinity_timestamp_fn();
);
