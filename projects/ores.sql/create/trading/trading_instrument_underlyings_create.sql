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
 * Instrument Underlying Table
 *
 * One underlying of a product, keyed to the trade, the list that states it and
 * the underlying's ordinal in that list.
 *
 * ORE states an underlying as an Underlying block of its underlying type:
 * a type and a name, and optionally an identifier type, a currency, an
 * exchange, a weight, a price type and the commodity future terms. Twenty-four
 * places in ORE's schema state one, some once and some as a list. Every block
 * is a row here, so a product with one underlying holds one row and a basket
 * or a position holds one per member.
 *
 * A product's fact row keeps the first underlying's name as its summary; the
 * rows keep everything the document states.
 */

create table if not exists "ores_trading_instrument_underlyings_tbl" (
    "trade_id" uuid not null,
    "underlying_role" text not null,
    "sequence_number" integer not null,
    "tenant_id" uuid not null,
    "version" integer not null,
    "trade_activity_id" uuid not null,
    "underlying_type" text not null,
    "name" text not null,
    "identifier_type" text null,
    "currency" text null,
    "exchange" text null,
    "weight" double precision null,
    "price_type" text null,
    "future_month_offset" integer null,
    "delivery_roll_days" integer null,
    "delivery_roll_calendar" text null,
    "future_expiry_date" text null,
    "future_contract_month" text null,
    "interpolation" text null,
    "bid_ask_adjustment" numeric(38, 12) null,
    "modified_by" text not null,
    "performed_by" text not null,
    "acting_agent" text not null default '',
    "change_reason_code" text not null,
    "change_commentary" text not null,
    "valid_from" timestamp with time zone not null,
    "valid_to" timestamp with time zone not null,
    primary key (tenant_id, trade_id, underlying_role, sequence_number, valid_from, valid_to),
    exclude using gist (
        tenant_id WITH =,
        trade_id WITH =,
        underlying_role WITH =,
        sequence_number WITH =,
        tstzrange(valid_from, valid_to) WITH &&
    ),
    check ("valid_from" < "valid_to"),
    check ("trade_id" <> ores_utility_nil_uuid_fn()),
    check ("underlying_role" <> ''),
    check ("underlying_role" in ('underlying', 'underlying1', 'underlying2', 'underlying3', 'underlying4', 'optionunderlying', 'barrierunderlying')),
    check ("sequence_number" >= 1)
);

-- Version uniqueness for optimistic concurrency
create unique index if not exists instrument_underlyings_version_uniq_idx
on "ores_trading_instrument_underlyings_tbl" (tenant_id, trade_id, underlying_role, sequence_number, version)
where valid_to = ores_utility_infinity_timestamp_fn();

create unique index if not exists instrument_underlyings_id_uniq_idx
on "ores_trading_instrument_underlyings_tbl" (tenant_id, trade_id, underlying_role, sequence_number)
where valid_to = ores_utility_infinity_timestamp_fn();

create index if not exists instrument_underlyings_tenant_idx
on "ores_trading_instrument_underlyings_tbl" (tenant_id)
where valid_to = ores_utility_infinity_timestamp_fn();

create index if not exists instrument_underlyings_trade_id_idx
on "ores_trading_instrument_underlyings_tbl" (tenant_id, trade_id)
where valid_to = ores_utility_infinity_timestamp_fn();

create or replace function ores_trading_instrument_underlyings_insert_fn()
returns trigger as $$
declare
    current_version integer;
begin
    -- Validate tenant_id
    NEW.tenant_id := ores_iam_validate_tenant_fn(NEW.tenant_id);

    -- Validate delivery_roll_calendar (optional soft FK to ores_refdata_calendars_tbl)
    if NEW.delivery_roll_calendar is not null then
        if not ores_refdata_calendar_expression_valid_fn(NEW.delivery_roll_calendar) then
            raise exception 'Invalid delivery_roll_calendar: %. It is not a platform calendar code, or codes joined by commas.', NEW.delivery_roll_calendar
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

    -- Validate change_reason_code
    NEW.change_reason_code := ores_dq_validate_change_reason_fn(NEW.tenant_id, NEW.change_reason_code);

    -- The actor is validated before the version management and any parent
    -- touch below: the validator accepts a username only while a current
    -- account row holds it, and a self write retires that row.
    NEW.modified_by := ores_iam_validate_account_username_fn(NEW.modified_by);

    -- Version management
    select version into current_version
    from "ores_trading_instrument_underlyings_tbl"
    where tenant_id = NEW.tenant_id
      and trade_id = NEW.trade_id and underlying_role = NEW.underlying_role and sequence_number = NEW.sequence_number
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
                    'instrument_underlying',
                    'trade_id');
            end if;
        elsif NEW.version != current_version then
            perform ores_outcome_raise_fn(
                'version_conflict',
                'instrument_underlying',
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
        update "ores_trading_instrument_underlyings_tbl"
        set valid_to = clock_timestamp()
        where tenant_id = NEW.tenant_id
          and trade_id = NEW.trade_id and underlying_role = NEW.underlying_role and sequence_number = NEW.sequence_number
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

create or replace trigger ores_trading_instrument_underlyings_insert_trg
before insert on "ores_trading_instrument_underlyings_tbl"
for each row execute function ores_trading_instrument_underlyings_insert_fn();

create or replace rule ores_trading_instrument_underlyings_delete_rule as
on delete to "ores_trading_instrument_underlyings_tbl" do instead (
    update "ores_trading_instrument_underlyings_tbl"
    set valid_to = clock_timestamp()
    where tenant_id = OLD.tenant_id
      and trade_id = OLD.trade_id and underlying_role = OLD.underlying_role and sequence_number = OLD.sequence_number
      and valid_to = ores_utility_infinity_timestamp_fn();
);

-- =============================================================================
-- Row-level security: tenant isolation for Instrument Underlying
-- =============================================================================
alter table ores_trading_instrument_underlyings_tbl enable row level security;

drop policy if exists instrument_underlyings_tbl_tenant_isolation_policy
    on ores_trading_instrument_underlyings_tbl;

create policy instrument_underlyings_tbl_tenant_isolation_policy
on ores_trading_instrument_underlyings_tbl
for all using (
    tenant_id = ores_iam_current_tenant_id_fn()
)
with check (
    tenant_id = ores_iam_current_tenant_id_fn()
);
