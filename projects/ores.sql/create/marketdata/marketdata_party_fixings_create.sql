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
 * Party Fixing Table
 *
 * The detail row of one marketdata.party_fixing approval request: the value a
 * party states for one fixing on one day, the reason it states it and the
 * explanation it gives.
 *
 * The row is the party's own act and never the platform's observation. What a
 * publisher stated stays in market_fixing, which this entity does not write. The
 * subject is the party, the fixing's oresmd address and the day. The address is
 * kept as the trade's leg states it, so a day no series holds can still be stated,
 * and the series that answers the address is resolved when the fixing is read.
 *
 * Nothing is applied. The row is in force while its request is approved: a
 * request that waits, or was withdrawn or refused, fixes nothing, and reversing an
 * approval takes the row out of force in the same act. request_id is the natural
 * key, so a request authorises one fixing. A later request for the same party,
 * address and day overrides an earlier one, and the read answers the one approved
 * last.
 */

create table if not exists "ores_marketdata_party_fixings_tbl" (
    "id" uuid not null,
    "tenant_id" uuid not null,
    "version" integer not null,
    "request_id" uuid not null,
    "party_id" uuid not null,
    "oresmd_uri" text not null,
    "fixing_date" date not null,
    "value" text not null,
    "reason_code" text not null,
    "explanation" text not null,
    "modified_by" text not null,
    "performed_by" text not null,
    "acting_agent" text not null default '',
    "change_reason_code" text not null,
    "change_commentary" text not null,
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
    check ("value" ~ '^-?[0-9]+(\.[0-9]+)?$'),
    check ("oresmd_uri" like 'oresmd://%type=fixing%'),
    check ("reason_code" like 'fixing.%'),
    check ("explanation" <> '')
);

-- Unique request_id for active records
create unique index if not exists party_fixings_request_id_uniq_idx
on "ores_marketdata_party_fixings_tbl" (tenant_id, request_id)
where valid_to = ores_utility_infinity_timestamp_fn();

-- Version uniqueness for optimistic concurrency
create unique index if not exists party_fixings_version_uniq_idx
on "ores_marketdata_party_fixings_tbl" (tenant_id, id, version)
where valid_to = ores_utility_infinity_timestamp_fn();

create unique index if not exists party_fixings_id_uniq_idx
on "ores_marketdata_party_fixings_tbl" (tenant_id, id)
where valid_to = ores_utility_infinity_timestamp_fn();

create index if not exists party_fixings_tenant_idx
on "ores_marketdata_party_fixings_tbl" (tenant_id)
where valid_to = ores_utility_infinity_timestamp_fn();

create index if not exists party_fixings_party_fixings_subject_idx
on "ores_marketdata_party_fixings_tbl" (tenant_id, party_id, oresmd_uri, fixing_date)
where valid_to = ores_utility_infinity_timestamp_fn();

create or replace function ores_marketdata_party_fixings_insert_fn()
returns trigger as $$
declare
    current_version integer;
begin
    -- Validate tenant_id
    NEW.tenant_id := ores_iam_validate_tenant_fn(NEW.tenant_id);

    -- Validate request_id (soft FK to ores_inbox_approval_requests_tbl)
    if not exists (
        select 1 from ores_inbox_approval_requests_tbl
        where tenant_id = NEW.tenant_id
          and id = NEW.request_id
          and valid_to = ores_utility_infinity_timestamp_fn()
    ) then
        raise exception 'Invalid request_id: %. No approval request found with this id.', NEW.request_id
            using errcode = '23503';
    end if;

    -- Validate party_id (soft FK to ores_refdata_parties_tbl)
    if not exists (
        select 1 from ores_refdata_parties_tbl
        where tenant_id = NEW.tenant_id
          and id = NEW.party_id
          and valid_to = ores_utility_infinity_timestamp_fn()
    ) then
        raise exception 'Invalid party_id: %. No active party found with this id.', NEW.party_id
            using errcode = '23503';
    end if;

    -- Validate reason_code (soft FK to ores_dq_change_reasons_tbl)
    if not exists (
        select 1 from ores_dq_change_reasons_tbl
        where tenant_id = ores_utility_system_tenant_id_fn()
          and code = NEW.reason_code
          and valid_to = ores_utility_infinity_timestamp_fn()
    ) then
        raise exception 'Invalid reason_code: %. No change reason found with this code.', NEW.reason_code
            using errcode = '23503';
    end if;

    -- Validate oresmd_uri
    NEW.oresmd_uri := ores_marketdata_validate_oresmd_uri_fn(NEW.tenant_id, NEW.oresmd_uri);

    -- Validate change_reason_code
    NEW.change_reason_code := ores_dq_validate_change_reason_fn(NEW.tenant_id, NEW.change_reason_code);

    -- The actor is validated before the version management and any parent
    -- touch below: the validator accepts a username only while a current
    -- account row holds it, and a self write retires that row.
    NEW.modified_by := ores_iam_validate_account_username_fn(NEW.modified_by);

    -- Version management
    select version into current_version
    from "ores_marketdata_party_fixings_tbl"
    where tenant_id = NEW.tenant_id
      and id = NEW.id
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
                    'party_fixing',
                    'id');
            end if;
        elsif NEW.version != current_version then
            perform ores_outcome_raise_fn(
                'version_conflict',
                'party_fixing',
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
        update "ores_marketdata_party_fixings_tbl"
        set valid_to = clock_timestamp()
        where tenant_id = NEW.tenant_id
          and id = NEW.id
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

create or replace trigger ores_marketdata_party_fixings_insert_trg
before insert on "ores_marketdata_party_fixings_tbl"
for each row execute function ores_marketdata_party_fixings_insert_fn();

create or replace rule ores_marketdata_party_fixings_delete_rule as
on delete to "ores_marketdata_party_fixings_tbl" do instead (
    update "ores_marketdata_party_fixings_tbl"
    set valid_to = clock_timestamp()
    where tenant_id = OLD.tenant_id
      and id = OLD.id
      and valid_to = ores_utility_infinity_timestamp_fn();
);

-- =============================================================================
-- Row-level security: tenant isolation for Party Fixing
-- =============================================================================
alter table ores_marketdata_party_fixings_tbl enable row level security;

drop policy if exists party_fixings_tbl_tenant_isolation_policy
    on ores_marketdata_party_fixings_tbl;

create policy party_fixings_tbl_tenant_isolation_policy
on ores_marketdata_party_fixings_tbl
for all using (
    tenant_id = ores_iam_current_tenant_id_fn()
)
with check (
    tenant_id = ores_iam_current_tenant_id_fn()
);
