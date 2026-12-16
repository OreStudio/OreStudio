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
 * Composite Await Table
 *
 * When a composite run reaches its await step, the service records one row here
 * that names the step and the step's workflow instance, and completes nothing.
 * The step completes when the last child of the composite reaches a terminal
 * state: that child's own transition checks the row, and the sweep the step runs
 * when it starts checks it once more, so a child that finished before the row
 * was written is not missed. The row is deleted once the step is answered.
 *
 * The table is temporal like any tenant table, so its key begins with the
 * tenant and answering a step closes the row rather than erasing it; the closed
 * rows record which composite waited on which step, and when.
 *
 * Every read and write acts inside the tenant that owns the row. The sweep at
 * service start lists the tenants and reads each one's rows under that tenant,
 * so no session ever reads another tenant's rows.
 */

create table if not exists "ores_reporting_composite_awaits_tbl" (
    "composite_instance_id" uuid not null,
    "tenant_id" uuid not null,
    "version" integer not null,
    "workflow_step_id" text not null,
    "workflow_instance_id" text not null,
    "created_at" timestamp with time zone not null,
    "modified_by" text not null,
    "performed_by" text not null,
    "acting_agent" text not null default '',
    "change_reason_code" text not null,
    "change_commentary" text not null,
    "valid_from" timestamp with time zone not null,
    "valid_to" timestamp with time zone not null,
    primary key (tenant_id, composite_instance_id, valid_from, valid_to),
    exclude using gist (
        tenant_id WITH =,
        composite_instance_id WITH =,
        tstzrange(valid_from, valid_to) WITH &&
    ),
    check ("valid_from" < "valid_to")
);

-- Version uniqueness for optimistic concurrency
create unique index if not exists composite_awaits_version_uniq_idx
on "ores_reporting_composite_awaits_tbl" (tenant_id, composite_instance_id, version)
where valid_to = ores_utility_infinity_timestamp_fn();

create unique index if not exists composite_awaits_id_uniq_idx
on "ores_reporting_composite_awaits_tbl" (tenant_id, composite_instance_id)
where valid_to = ores_utility_infinity_timestamp_fn();

create index if not exists composite_awaits_tenant_idx
on "ores_reporting_composite_awaits_tbl" (tenant_id)
where valid_to = ores_utility_infinity_timestamp_fn();

create or replace function ores_reporting_composite_awaits_insert_fn()
returns trigger as $$
declare
    current_version integer;
begin
    -- Validate tenant_id
    NEW.tenant_id := ores_iam_validate_tenant_fn(NEW.tenant_id);

    -- Validate change_reason_code
    NEW.change_reason_code := ores_dq_validate_change_reason_fn(NEW.tenant_id, NEW.change_reason_code);

    -- The actor is validated before the version management and any parent
    -- touch below: the validator accepts a username only while a current
    -- account row holds it, and a self write retires that row.
    NEW.modified_by := ores_iam_validate_account_username_fn(NEW.modified_by);

    -- Version management
    select version into current_version
    from "ores_reporting_composite_awaits_tbl"
    where tenant_id = NEW.tenant_id
      and composite_instance_id = NEW.composite_instance_id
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
                    'composite_await',
                    'composite_instance_id');
            end if;
        elsif NEW.version != current_version then
            perform ores_outcome_raise_fn(
                'version_conflict',
                'composite_await',
                'composite_instance_id',
                NEW.version::text,
                current_version::text);
        end if;
        NEW.version = current_version + 1;
        -- clock_timestamp(), not current_timestamp: current_timestamp is
        -- frozen for the whole transaction, so a same-transaction
        -- multi-write to this row (e.g. a composite entity's parent
        -- touched twice by two different children in one transaction)
        -- would collide with itself. clock_timestamp() always advances.
        update "ores_reporting_composite_awaits_tbl"
        set valid_to = clock_timestamp()
        where tenant_id = NEW.tenant_id
          and composite_instance_id = NEW.composite_instance_id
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

create or replace trigger ores_reporting_composite_awaits_insert_trg
before insert on "ores_reporting_composite_awaits_tbl"
for each row execute function ores_reporting_composite_awaits_insert_fn();

create or replace rule ores_reporting_composite_awaits_delete_rule as
on delete to "ores_reporting_composite_awaits_tbl" do instead (
    update "ores_reporting_composite_awaits_tbl"
    set valid_to = clock_timestamp()
    where tenant_id = OLD.tenant_id
      and composite_instance_id = OLD.composite_instance_id
      and valid_to = ores_utility_infinity_timestamp_fn();
);
