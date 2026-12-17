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
 * Commodity Future Contract Terms Table
 *
 * The terms that state the futures contract itself, as ORE's
 * ContractFrequency, Calendar, the expiry calendar, month lag and offset, the
 * contract months, the business day convention, the averaging flag, the hours
 * per day, the index name, the savings time, the delivery location, the balance
 * of the month fields, the prohibited expiries and the future continuation
 * mappings. It is a part because its fields hold one invariant: each describes
 * the listed contract, and ORE requires the frequency and the calendar of every
 * commodity future. So every convention of the kind fills this part once. The
 * anchor day, the option expiry, the off-peak index and the averaging data beside
 * it are optional, and each is a part of its own.
 */

create table if not exists "ores_refdata_commodity_future_contract_terms_tbl" (
    "id" uuid not null,
    "tenant_id" uuid not null,
    "version" integer not null,
    "convention_id" uuid not null,
    "party_id" uuid not null,
    "contract_frequency" text not null,
    "calendar" text not null,
    "expiry_calendar" text null,
    "expiry_month_lag" integer null,
    "one_contract_month" text null,
    "offset_days" integer null,
    "business_day_convention" text null,
    "adjust_before_offset" boolean null,
    "is_averaging" boolean null,
    "valid_contract_months" text null,
    "hours_per_day" integer null,
    "index_name" text null,
    "savings_time" text null,
    "delivery_location" text null,
    "balance_of_the_month" boolean null,
    "balance_of_the_month_pricing_calendar" text null,
    "prohibited_expiries" text null,
    "future_continuation_mappings" text null,
    "modified_by" text not null,
    "performed_by" text not null,
    "acting_agent" text not null default '',
    "change_reason_code" text not null,
    "change_commentary" text not null,
    "valid_from" timestamp with time zone not null,
    "valid_to" timestamp with time zone not null,
    primary key (tenant_id, id, party_id, valid_from, valid_to),
    exclude using gist (
        tenant_id WITH =,
        id WITH =,
        party_id WITH =,
        tstzrange(valid_from, valid_to) WITH &&
    ),
    check ("valid_from" < "valid_to"),
    check ("id" <> ores_utility_nil_uuid_fn())
);

-- Unique convention_id for active records
create unique index if not exists commodity_future_contract_terms_convention_id_uniq_idx
on "ores_refdata_commodity_future_contract_terms_tbl" (tenant_id, convention_id)
where valid_to = ores_utility_infinity_timestamp_fn();

-- Version uniqueness for optimistic concurrency
create unique index if not exists commodity_future_contract_terms_version_uniq_idx
on "ores_refdata_commodity_future_contract_terms_tbl" (tenant_id, id, party_id, version)
where valid_to = ores_utility_infinity_timestamp_fn();

create unique index if not exists commodity_future_contract_terms_id_uniq_idx
on "ores_refdata_commodity_future_contract_terms_tbl" (tenant_id, id, party_id)
where valid_to = ores_utility_infinity_timestamp_fn();

create index if not exists commodity_future_contract_terms_tenant_idx
on "ores_refdata_commodity_future_contract_terms_tbl" (tenant_id)
where valid_to = ores_utility_infinity_timestamp_fn();

create or replace function ores_refdata_commodity_future_contract_terms_insert_fn()
returns trigger as $$
declare
    current_version integer;
begin
    -- Validate tenant_id
    NEW.tenant_id := ores_iam_validate_tenant_fn(NEW.tenant_id);

    -- Validate balance_of_the_month_pricing_calendar (optional soft FK to ores_refdata_calendars_tbl)
    if NEW.balance_of_the_month_pricing_calendar is not null then
        if not ores_refdata_calendar_code_exists_fn(NEW.balance_of_the_month_pricing_calendar) then
            raise exception 'Invalid balance_of_the_month_pricing_calendar: %. It is not a platform calendar code.', NEW.balance_of_the_month_pricing_calendar
                using errcode = '23503';
        end if;
    end if;

    -- Validate expiry_calendar (optional soft FK to ores_refdata_calendars_tbl)
    if NEW.expiry_calendar is not null then
        if not ores_refdata_calendar_code_exists_fn(NEW.expiry_calendar) then
            raise exception 'Invalid expiry_calendar: %. It is not a platform calendar code.', NEW.expiry_calendar
                using errcode = '23503';
        end if;
    end if;

    -- Validate calendar (soft FK to ores_refdata_calendars_tbl)
    if not ores_refdata_calendar_code_exists_fn(NEW.calendar) then
        raise exception 'Invalid calendar: %. It is not a platform calendar code.', NEW.calendar
            using errcode = '23503';
    end if;

    -- Validate convention_id (soft FK to ores_refdata_conventions_tbl)
    if not exists (
        select 1 from ores_refdata_conventions_tbl
        where tenant_id = NEW.tenant_id
          and id = NEW.convention_id
          and valid_to = ores_utility_infinity_timestamp_fn()
    ) then
        raise exception 'Invalid convention_id: %. No active convention found with this id.', NEW.convention_id
            using errcode = '23503';
    end if;

    -- Validate change_reason_code
    NEW.change_reason_code := ores_dq_validate_change_reason_fn(NEW.tenant_id, NEW.change_reason_code);

    -- The actor is validated before the version management and any parent
    -- touch below: the validator accepts a username only while a current
    -- account row holds it, and a self write retires that row.
    NEW.modified_by := ores_iam_validate_account_username_fn(NEW.modified_by);

    -- Bump ores_refdata_conventions_tbl's version alongside this write (composite entity
    -- versioning — see the "Temporal composite entity versioning"
    -- architecture doc). The touch function re-validates modified_by
    -- itself; change_reason_code is passed through as-is since it was
    -- already validated above.
    perform ores_refdata_conventions_touch_version_fn(
        NEW.tenant_id,
        NEW.convention_id,
        NEW.change_reason_code,
        NEW.change_commentary,
        NEW.modified_by,
        NEW.performed_by,
        'commodity_future_contract_terms'
    );

    -- Version management
    select version into current_version
    from "ores_refdata_commodity_future_contract_terms_tbl"
    where tenant_id = NEW.tenant_id
      and id = NEW.id and party_id = NEW.party_id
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
                    'commodity_future_contract_terms',
                    'id');
            end if;
        elsif NEW.version != current_version then
            perform ores_outcome_raise_fn(
                'version_conflict',
                'commodity_future_contract_terms',
                'id',
                NEW.version::text,
                current_version::text);
        end if;
        NEW.version = current_version + 1;
        -- clock_timestamp(), not current_timestamp: current_timestamp is
        -- frozen for the whole transaction, so a same-transaction
        -- multi-write to this row (e.g. a composite entity's parent
        -- touched twice by two different children in one transaction)
        -- would collide with itself. clock_timestamp() always advances.
        update "ores_refdata_commodity_future_contract_terms_tbl"
        set valid_to = clock_timestamp()
        where tenant_id = NEW.tenant_id
          and id = NEW.id and party_id = NEW.party_id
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

create or replace trigger ores_refdata_commodity_future_contract_terms_insert_trg
before insert on "ores_refdata_commodity_future_contract_terms_tbl"
for each row execute function ores_refdata_commodity_future_contract_terms_insert_fn();

create or replace rule ores_refdata_commodity_future_contract_terms_delete_rule as
on delete to "ores_refdata_commodity_future_contract_terms_tbl" do instead (
    update "ores_refdata_commodity_future_contract_terms_tbl"
    set valid_to = clock_timestamp()
    where tenant_id = OLD.tenant_id
      and id = OLD.id and party_id = OLD.party_id
      and valid_to = ores_utility_infinity_timestamp_fn();
    -- Bump ores_refdata_conventions_tbl's version on delete too (composite entity
    -- versioning), symmetric with the insert-side call above.
    select ores_refdata_conventions_touch_version_fn(
        OLD.tenant_id,
        OLD.convention_id,
        OLD.change_reason_code,
        OLD.change_commentary,
        OLD.modified_by,
        OLD.performed_by,
        'commodity_future_contract_terms'
    );
);

-- =============================================================================
-- Row-level security: tenant isolation for Commodity Future Contract Terms
-- =============================================================================
alter table ores_refdata_commodity_future_contract_terms_tbl enable row level security;

drop policy if exists commodity_future_contract_terms_tbl_tenant_isolation_policy
    on ores_refdata_commodity_future_contract_terms_tbl;

create policy commodity_future_contract_terms_tbl_tenant_isolation_policy
on ores_refdata_commodity_future_contract_terms_tbl
for all using (
    tenant_id = ores_iam_current_tenant_id_fn()
)
with check (
    tenant_id = ores_iam_current_tenant_id_fn()
);

-- Party isolation (RESTRICTIVE): ANDed with the permissive tenant
-- policy above, a session sees only rows whose party_id its visible
-- party set admits. The visible_party_ids-is-null passthrough applies
-- for sessions with no party restriction (tenant admins, service
-- contexts).
drop policy if exists commodity_future_contract_terms_tbl_party_isolation_policy
    on ores_refdata_commodity_future_contract_terms_tbl;

create policy commodity_future_contract_terms_tbl_party_isolation_policy
on ores_refdata_commodity_future_contract_terms_tbl
as restrictive
for all using (
    ores_iam_visible_party_ids_fn() is null
    or party_id = ANY(ores_iam_visible_party_ids_fn())
)
with check (
    ores_iam_visible_party_ids_fn() is null
    or party_id = ANY(ores_iam_visible_party_ids_fn())
);
