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
 * Tenor Convention Table
 *
 * Persisted catalog of the resolution schemes described in
 * [[id:0AC88EB3-DB7F-4135-9DA6-0ED4583FEC29][Tenor]]'s "Tenor conventions by
 * curve type" section — spot/forward curves, FX swap curves (near-leg
 * quoting), and credit/CDS curves (IMM-anchored). Each row names the
 * *default* [[id:3F8B6C2A-1D4E-4A7F-9B3C-6E2D8F1A5C90][tenor anchor]] a
 * convention's regular PERIOD tenors resolve from, and which *algorithm*
 * governs resolution for the convention at all: ANCHOR_OFFSET (anchor
 * date plus a fixed offset — spot/forward and FX swap conventions) or
 * SCHEDULE_STEP (anchor plus a calendar offset, then n steps along a
 * named [[id:CD180696-6558-469E-8FE5-66BFBB6E3E00][tenor_schedule]] axis —
 * credit/CDS and FOMC conventions, story Decision D2). Which
 * [[id:0AC88EB3-DB7F-4135-9DA6-0ED4583FEC29][tenor]]
 * labels actually belong to a given convention, and any per-tenor anchor or
 * offset override (needed for SPECIAL tenors such as O/N, which resolve
 * differently under the spot/forward convention than under the swap
 * convention, and for every SCHEDULE_STEP tenor, whose resolution row
 * names the schedule axis and step count), is recorded in
 * [[id:E1F5A9C3-6D2B-4E8A-B7F1-3C9D5A2E6B48][Tenor Convention Resolution]],
 * not here.
 */

create table if not exists "ores_refdata_tenor_conventions_tbl" (
    "code" text not null,
    "tenant_id" uuid not null,
    "version" integer not null,
    "description" text null,
    "measured_from" text not null,
    "resolution_algorithm" text not null,
    "business_day_convention_type" text not null,
    "oresmd_uri" text null,
    "modified_by" text not null,
    "performed_by" text not null,
    "acting_agent" text not null default '',
    "change_reason_code" text not null,
    "change_commentary" text not null,
    "valid_from" timestamp with time zone not null,
    "valid_to" timestamp with time zone not null,
    primary key (tenant_id, code, valid_from, valid_to),
    exclude using gist (
        tenant_id WITH =,
        code WITH =,
        tstzrange(valid_from, valid_to) WITH &&
    ),
    check ("valid_from" < "valid_to"),
    check ("code" <> '')
);

-- Version uniqueness for optimistic concurrency
create unique index if not exists tenor_conventions_version_uniq_idx
on "ores_refdata_tenor_conventions_tbl" (tenant_id, code, version)
where valid_to = ores_utility_infinity_timestamp_fn();

create unique index if not exists tenor_conventions_code_uniq_idx
on "ores_refdata_tenor_conventions_tbl" (tenant_id, code)
where valid_to = ores_utility_infinity_timestamp_fn();

create index if not exists tenor_conventions_tenant_idx
on "ores_refdata_tenor_conventions_tbl" (tenant_id)
where valid_to = ores_utility_infinity_timestamp_fn();

create or replace function ores_refdata_tenor_conventions_insert_fn()
returns trigger as $$
declare
    current_version integer;
begin
    -- Validate tenant_id
    NEW.tenant_id := ores_iam_validate_tenant_fn(NEW.tenant_id);

    -- Validate oresmd_uri (optional field -- skip validation when null)
    if NEW.oresmd_uri is not null then
        NEW.oresmd_uri := ores_marketdata_validate_oresmd_uri_fn(NEW.tenant_id, NEW.oresmd_uri);
    end if;

    -- Validate measured_from
    NEW.measured_from := ores_refdata_validate_tenor_anchor_fn(NEW.tenant_id, NEW.measured_from);

    -- Validate resolution_algorithm
    NEW.resolution_algorithm := ores_refdata_validate_tenor_resolution_algorithm_fn(NEW.tenant_id, NEW.resolution_algorithm);

    -- Validate business_day_convention_type
    NEW.business_day_convention_type := ores_refdata_validate_business_day_convention_type_fn(NEW.tenant_id, NEW.business_day_convention_type);

    -- Validate change_reason_code
    NEW.change_reason_code := ores_dq_validate_change_reason_fn(NEW.tenant_id, NEW.change_reason_code);

    -- The actor is validated before the version management and any parent
    -- touch below: the validator accepts a username only while a current
    -- account row holds it, and a self write retires that row.
    NEW.modified_by := ores_iam_validate_account_username_fn(NEW.modified_by);

    -- Version management
    select version into current_version
    from "ores_refdata_tenor_conventions_tbl"
    where tenant_id = NEW.tenant_id
      and code = NEW.code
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
                    'tenor_convention',
                    'code');
            end if;
        elsif NEW.version != current_version then
            perform ores_outcome_raise_fn(
                'version_conflict',
                'tenor_convention',
                'code',
                NEW.version::text,
                current_version::text);
        end if;
        NEW.version = current_version + 1;
        -- clock_timestamp(), not current_timestamp: current_timestamp is
        -- frozen for the whole transaction, so a same-transaction
        -- multi-write to this row (e.g. a composite entity's parent
        -- touched twice by two different children in one transaction)
        -- would collide with itself. clock_timestamp() always advances.
        update "ores_refdata_tenor_conventions_tbl"
        set valid_to = clock_timestamp()
        where tenant_id = NEW.tenant_id
          and code = NEW.code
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

create or replace trigger ores_refdata_tenor_conventions_insert_trg
before insert on "ores_refdata_tenor_conventions_tbl"
for each row execute function ores_refdata_tenor_conventions_insert_fn();

create or replace rule ores_refdata_tenor_conventions_delete_rule as
on delete to "ores_refdata_tenor_conventions_tbl" do instead (
    update "ores_refdata_tenor_conventions_tbl"
    set valid_to = clock_timestamp()
    where tenant_id = OLD.tenant_id
      and code = OLD.code
      -- A tenant reads the shared rows of the system tenant, so OLD can be one.
      -- The rule runs with the owner's rights, which row-level security does
      -- not bind, so the rule states the own-tenant limit that the delete
      -- policy cannot enforce here.
      and tenant_id = ores_iam_current_tenant_id_fn()
      and valid_to = ores_utility_infinity_timestamp_fn();
);

-- =============================================================================
-- Row-level security: tenant isolation for Tenor Convention
-- Every session reads its own rows and the system tenant's rows; writes
-- stay the current tenant's.
-- =============================================================================
alter table ores_refdata_tenor_conventions_tbl enable row level security;

drop policy if exists tenor_conventions_tbl_tenant_isolation_policy
    on ores_refdata_tenor_conventions_tbl;

create policy tenor_conventions_tbl_tenant_isolation_policy
on ores_refdata_tenor_conventions_tbl
for all using (
    tenant_id = ores_iam_current_tenant_id_fn()
)
with check (
    tenant_id = ores_iam_current_tenant_id_fn()
);

-- The read admits the system tenant's rows beside the caller's; the policy
-- above still binds every write to the caller's own rows. It must: a single
-- for-all policy that admitted them would let a tenant change or remove a
-- shared row. See doc/knowledge/security/data_read_across_tenants.org.
drop policy if exists tenor_conventions_tbl_shared_reference_read_policy
    on ores_refdata_tenor_conventions_tbl;

create policy tenor_conventions_tbl_shared_reference_read_policy
on ores_refdata_tenor_conventions_tbl
for select using (
    tenant_id = ores_iam_current_tenant_id_fn()
    or tenant_id = ores_utility_system_tenant_id_fn()
);
