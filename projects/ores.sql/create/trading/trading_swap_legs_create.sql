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
 * Swap Leg Table
 *
 * The shared legs table of the nine rates instrument families. Each row is one
 * leg of an FRA, vanilla swap, cap/floor, swaption, balance-guaranteed swap,
 * callable swap, knock-out swap, inflation swap or RPA instrument. A plain
 * interest rate swap has two rows, one fixed and one floating; a cross-currency
 * swap has two rows with different currencies.
 *
 * leg_type_code is the discriminator and the leg type is data, not a table, so
 * one model covers the shared table (story 0DC1BAC7, decision D10). The fields a
 * leg type does not state are null: floating_index_code is null for a fixed
 * leg, for instance.
 *
 * The leg's economics are rows beside it, not columns on it: its notionals are
 * swap_leg_amount rows and its rates or spreads are swap_leg_rate rows,
 * because both are lists the document may state one entry at a time or one per
 * step. A single column cannot hold a schedule, and the two arms of a stepping
 * leg were flattened into one until these children landed.
 *
 * The row is keyed by the trade and the leg's ordinal, (trade_id, leg_number),
 * and names its parent through trade_id. Nothing mints a surrogate: the import
 * reads the parent instrument it was given, and the trade plus the ordinal
 * already identify the row. The instrument is keyed by its trade, so all nine
 * rates families name the one parent the trades table holds rather than a table
 * per family.
 *
 * It binds :profile: trading-instrument, like the nine instrument sub-types
 * whose legs it holds. Two table features justify the bind: the table is
 * tenant-scoped through tenant_id and the tenant isolation policy, its insert trigger stamps
 * party_id from the session variable app.current_party_id rather than taking
 * it from the client. The bind leaves the table with no UI surface -- the
 * per-instrument forms were hand-crafted in the removed desktop client and
 * consumed the generated messaging protocol. The identity and audit field
 * groups and the generator facet are the model's own flags, stated under C++
 * below, not profile assignments.
 *
 * The table is bi-temporal and audited, so the model takes the ordinary audited
 * shape and needs no shape flag.
 */

create table if not exists "ores_trading_swap_legs_tbl" (
    "trade_id" uuid not null,
    "leg_number" integer not null default 1,
    "tenant_id" uuid not null,
    "version" integer not null,
    "party_id" uuid not null,
    "trade_activity_id" uuid not null,
    "payer" boolean null,
    "leg_type_code" text not null,
    "day_count_fraction_code" text null,
    "business_day_convention_code" text null,
    "payment_frequency_code" text null,
    "floating_index_code" text null,
    "currency" text not null,
    "leg_group" text null,
    "fixing_days" integer null,
    "is_in_arrears" boolean null,
    "include_spread" boolean null,
    "is_averaged" boolean null,
    "has_sub_periods" boolean null,
    "notional_initial_exchange" boolean null,
    "notional_final_exchange" boolean null,
    "payment_lag" text null,
    "payment_calendar" text null,
    "commodity_price_type" text null,
    "future_month_offset" integer null,
    "daily_expiry_offset" integer null,
    "pricing_calendar" text null,
    "equity_return_type" text null,
    "equity_name" text null,
    "equity_underlying_type" text null,
    "equity_underlying_identifier_type" text null,
    "equity_quantity" double precision null,
    "equity_initial_price" numeric(38, 12) null,
    "equity_initial_price_currency" text null,
    "equity_dividend_factor" numeric(38, 12) null,
    "equity_notional_reset" boolean null,
    "equity_currency" text null,
    "fx_index" text null,
    "fx_reset_foreign_currency" text null,
    "fx_reset_start_date" text null,
    "fx_reset_foreign_amount" numeric(38, 12) null,
    "fx_reset_fx_index" text null,
    "fx_reset_fixing_days" integer null,
    "fx_reset_fixing_calendar" text null,
    "fixing_calendar" text null,
    "digital_call_position" text null,
    "digital_is_call_atm_included" boolean null,
    "digital_put_position" text null,
    "digital_is_put_atm_included" boolean null,
    "equity_margin_initial_margin_factor" numeric(38, 12) null,
    "equity_margin_multiplier" numeric(38, 12) null,
    "commodity_pay_relative_to" text null,
    "commodity_quantity_frequency" text null,
    "pricing_date_rule" text null,
    "indexings_from_asset_leg" boolean null,
    "floating_index_code_2" text null,
    "cms_duration" integer null,
    "naked_option" boolean null,
    "lookback" text null,
    "rate_cutoff" integer null,
    "local_cap_floor" boolean null,
    "observation_lag" text null,
    "cpi_base" double precision null,
    "cpi_start_date" date null,
    "cpi_interpolation" text null,
    "cpi_interpolated" boolean null,
    "subtract_inflation_notional" boolean null,
    "zero_coupon_compounding" text null,
    "zero_coupon_subtract_notional" boolean null,
    "modified_by" text not null,
    "performed_by" text not null,
    "acting_agent" text not null default '',
    "change_reason_code" text not null,
    "change_commentary" text not null,
    "valid_from" timestamp with time zone not null,
    "valid_to" timestamp with time zone not null,
    primary key (tenant_id, trade_id, leg_number, valid_from, valid_to),
    exclude using gist (
        tenant_id WITH =,
        trade_id WITH =,
        leg_number WITH =,
        tstzrange(valid_from, valid_to) WITH &&
    ),
    check ("valid_from" < "valid_to"),
    check ("trade_id" <> ores_utility_nil_uuid_fn()),
    check ("leg_number" >= 1),
    check ("currency" <> ''),
    check ("leg_group" is null or "leg_group" in ('premium', 'independent', 'contingent', 'default', 'recovery', 'underlying', 'protection_fee', 'tranche'))
);

-- Version uniqueness for optimistic concurrency
create unique index if not exists swap_legs_version_uniq_idx
on "ores_trading_swap_legs_tbl" (tenant_id, trade_id, leg_number, version)
where valid_to = ores_utility_infinity_timestamp_fn();

create unique index if not exists swap_legs_id_uniq_idx
on "ores_trading_swap_legs_tbl" (tenant_id, trade_id, leg_number)
where valid_to = ores_utility_infinity_timestamp_fn();

create index if not exists swap_legs_tenant_idx
on "ores_trading_swap_legs_tbl" (tenant_id)
where valid_to = ores_utility_infinity_timestamp_fn();

create index if not exists swap_legs_party_idx
on "ores_trading_swap_legs_tbl" (tenant_id, party_id)
where valid_to = ores_utility_infinity_timestamp_fn();

create index if not exists swap_legs_trade_id_idx
on "ores_trading_swap_legs_tbl" (tenant_id, trade_id)
where valid_to = ores_utility_infinity_timestamp_fn();

create or replace function ores_trading_swap_legs_insert_fn()
returns trigger as $$
declare
    current_version integer;
begin
    -- Validate tenant_id
    NEW.tenant_id := ores_iam_validate_tenant_fn(NEW.tenant_id);

    -- Set party_id from session context
    NEW.party_id := current_setting('app.current_party_id')::uuid;

    -- Validate payment_calendar (optional soft FK to ores_refdata_calendars_tbl)
    if NEW.payment_calendar is not null then
        if not ores_refdata_calendar_expression_valid_fn(NEW.payment_calendar) then
            raise exception 'Invalid payment_calendar: %. It is not a platform calendar code, or codes joined by commas.', NEW.payment_calendar
                using errcode = '23503';
        end if;
    end if;

    -- Validate pricing_calendar (optional soft FK to ores_refdata_calendars_tbl)
    if NEW.pricing_calendar is not null then
        if not ores_refdata_calendar_expression_valid_fn(NEW.pricing_calendar) then
            raise exception 'Invalid pricing_calendar: %. It is not a platform calendar code, or codes joined by commas.', NEW.pricing_calendar
                using errcode = '23503';
        end if;
    end if;

    -- Validate fx_reset_fixing_calendar (optional soft FK to ores_refdata_calendars_tbl)
    if NEW.fx_reset_fixing_calendar is not null then
        if not ores_refdata_calendar_expression_valid_fn(NEW.fx_reset_fixing_calendar) then
            raise exception 'Invalid fx_reset_fixing_calendar: %. It is not a platform calendar code, or codes joined by commas.', NEW.fx_reset_fixing_calendar
                using errcode = '23503';
        end if;
    end if;

    -- Validate fixing_calendar (optional soft FK to ores_refdata_calendars_tbl)
    if NEW.fixing_calendar is not null then
        if not ores_refdata_calendar_expression_valid_fn(NEW.fixing_calendar) then
            raise exception 'Invalid fixing_calendar: %. It is not a platform calendar code, or codes joined by commas.', NEW.fixing_calendar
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

    -- Validate leg_type_code
    NEW.leg_type_code := ores_refdata_validate_leg_type_fn(NEW.tenant_id, NEW.leg_type_code);

    -- Validate day_count_fraction_code (optional field -- skip validation when null)
    if NEW.day_count_fraction_code is not null then
        NEW.day_count_fraction_code := ores_refdata_validate_day_count_fraction_type_fn(NEW.tenant_id, NEW.day_count_fraction_code);
    end if;

    -- Validate business_day_convention_code (optional field -- skip validation when null)
    if NEW.business_day_convention_code is not null then
        NEW.business_day_convention_code := ores_refdata_validate_business_day_convention_type_fn(NEW.tenant_id, NEW.business_day_convention_code);
    end if;

    -- Validate payment_frequency_code (optional field -- skip validation when null)
    if NEW.payment_frequency_code is not null then
        NEW.payment_frequency_code := ores_refdata_validate_payment_frequency_fn(NEW.tenant_id, NEW.payment_frequency_code);
    end if;

    if coalesce(NEW.floating_index_code, '') <> '' then
        if NEW.floating_index_code ~* '^\s*oresmd:' and exists (
            select 1 from ores_refdata_leg_types_tbl t
            where t.tenant_id = ores_utility_system_tenant_id_fn()
              and t.code = NEW.leg_type_code
              and t.index_family is not null
              and t.valid_to = ores_utility_infinity_timestamp_fn()
              and NEW.floating_index_code !~* ('[?&]index=' || t.index_family || '(&|$)')
        ) then
            raise exception 'Invalid floating_index_code: %. A % leg observes an index of another family.',
                NEW.floating_index_code, NEW.leg_type_code using errcode = '23503';
        end if;
        if NEW.floating_index_code !~* '^\s*oresmd:' and exists (
            select 1 from ores_refdata_leg_types_tbl t
            where t.tenant_id = ores_utility_system_tenant_id_fn()
              and t.code = NEW.leg_type_code
              and t.index_family = 'ibor'
              and t.valid_to = ores_utility_infinity_timestamp_fn()
        ) and not exists (
            select 1 from ores_refdata_floating_index_types_tbl f
            where f.tenant_id = ores_utility_system_tenant_id_fn()
              and f.code = NEW.floating_index_code
              and f.valid_to = ores_utility_infinity_timestamp_fn()
        ) then
            raise exception 'Invalid floating_index_code: %. No active floating index type found with this code.',
                NEW.floating_index_code using errcode = '23503';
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
    from "ores_trading_swap_legs_tbl"
    where tenant_id = NEW.tenant_id
      and trade_id = NEW.trade_id and leg_number = NEW.leg_number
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
                    'swap_leg',
                    'trade_id');
            end if;
        elsif NEW.version != current_version then
            perform ores_outcome_raise_fn(
                'version_conflict',
                'swap_leg',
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
        update "ores_trading_swap_legs_tbl"
        set valid_to = clock_timestamp()
        where tenant_id = NEW.tenant_id
          and trade_id = NEW.trade_id and leg_number = NEW.leg_number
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

create or replace trigger ores_trading_swap_legs_insert_trg
before insert on "ores_trading_swap_legs_tbl"
for each row execute function ores_trading_swap_legs_insert_fn();

create or replace rule ores_trading_swap_legs_delete_rule as
on delete to "ores_trading_swap_legs_tbl" do instead (
    update "ores_trading_swap_legs_tbl"
    set valid_to = clock_timestamp()
    where tenant_id = OLD.tenant_id
      and trade_id = OLD.trade_id and leg_number = OLD.leg_number
      and valid_to = ores_utility_infinity_timestamp_fn();
);
