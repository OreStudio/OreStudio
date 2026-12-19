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
 * Workunit Table
 *
 * Defines the problem to be solved: which app version to use, where the input
 * data lives, and how many times to run it for redundancy. The BOINC equivalent
 * of 'workunit'. Does not track execution state — that belongs to results.
 */

create table if not exists "ores_compute_workunits_tbl" (
    "id" uuid not null,
    "tenant_id" uuid not null,
    "version" integer not null,
    "party_id" uuid null,
    "batch_id" uuid not null,
    "app_version_id" uuid not null,
    "input_uri" text not null,
    "config_uri" text null,
    "priority" integer not null default 1,
    "target_redundancy" integer not null default 1,
    "device" text null,
    "canonical_result_id" uuid null,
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
    check ("id" <> ores_utility_nil_uuid_fn())
);

-- Version uniqueness for optimistic concurrency
create unique index if not exists workunits_version_uniq_idx
on "ores_compute_workunits_tbl" (tenant_id, id, version)
where valid_to = ores_utility_infinity_timestamp_fn();

create unique index if not exists workunits_id_uniq_idx
on "ores_compute_workunits_tbl" (tenant_id, id)
where valid_to = ores_utility_infinity_timestamp_fn();

create index if not exists workunits_tenant_idx
on "ores_compute_workunits_tbl" (tenant_id)
where valid_to = ores_utility_infinity_timestamp_fn();

create index if not exists workunits_batch_id_idx
on "ores_compute_workunits_tbl" (tenant_id, batch_id, valid_from)
where valid_to = ores_utility_infinity_timestamp_fn();

create or replace function ores_compute_workunits_insert_fn()
returns trigger as $$
declare
    current_version integer;
begin
    -- Validate tenant_id
    NEW.tenant_id := ores_iam_validate_tenant_fn(NEW.tenant_id);

    -- Validate batch_id (soft FK to ores_compute_batches_tbl)
    if not exists (
        select 1 from ores_compute_batches_tbl
        where tenant_id = NEW.tenant_id
          and id = NEW.batch_id
          and valid_to = ores_utility_infinity_timestamp_fn()
    ) then
        raise exception 'Invalid batch_id: %. No active batch found with this id.', NEW.batch_id
            using errcode = '23503';
    end if;

    -- Validate app_version_id (soft FK to ores_compute_app_versions_tbl)
    if not exists (
        select 1 from ores_compute_app_versions_tbl
        where (tenant_id = NEW.tenant_id
           or tenant_id = ores_utility_system_tenant_id_fn())
          and id = NEW.app_version_id
          and valid_to = ores_utility_infinity_timestamp_fn()
    ) then
        raise exception 'Invalid app_version_id: %. No active app version found with this id.', NEW.app_version_id
            using errcode = '23503';
    end if;

    -- Validate canonical_result_id (optional soft FK to ores_compute_results_tbl)
    if NEW.canonical_result_id is not null then
        if not exists (
            select 1 from ores_compute_results_tbl
            where tenant_id = NEW.tenant_id
              and id = NEW.canonical_result_id
              and valid_to = ores_utility_infinity_timestamp_fn()
        ) then
            raise exception 'Invalid canonical_result_id: %. No active result found with this id.', NEW.canonical_result_id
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
    from "ores_compute_workunits_tbl"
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
                    'workunit',
                    'id');
            end if;
        elsif NEW.version != current_version then
            perform ores_outcome_raise_fn(
                'version_conflict',
                'workunit',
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
        update "ores_compute_workunits_tbl"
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

create or replace trigger ores_compute_workunits_insert_trg
before insert on "ores_compute_workunits_tbl"
for each row execute function ores_compute_workunits_insert_fn();

create or replace rule ores_compute_workunits_delete_rule as
on delete to "ores_compute_workunits_tbl" do instead (
    update "ores_compute_workunits_tbl"
    set valid_to = clock_timestamp()
    where tenant_id = OLD.tenant_id
      and id = OLD.id
      and valid_to = ores_utility_infinity_timestamp_fn();
);
