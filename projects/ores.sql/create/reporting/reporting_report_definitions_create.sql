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
 * Report Definition Table
 *
 * The persistent template for a report. Describes what to run, when to run it,
 * how to handle concurrent executions, and how much of the processing pipeline a
 * run executes. Type-specific configuration (e.g. risk parameters) lives in a
 * separate table keyed by report_definition_id.
 *
 * The run configuration is held here rather than in the environment so that a run
 * is reproducible from the database alone. pre_processing and post_processing
 * name, for each substitutable phase, whether the phase runs or is replaced by a
 * prepared substitute.
 *
 * Lifecycle is managed through the report_definition_lifecycle FSM machine.
 * fsm_state_id points to the current state in ores_dq_fsm_states_tbl.
 *
 * scheduler_job_id links to ores_scheduler_job_definitions_tbl.id and is set
 * by the scheduler service when the definition is activated (state: active).
 * It is cleared when the definition is suspended or archived.
 */

create table if not exists "ores_reporting_report_definitions_tbl" (
    "id" uuid not null,
    "tenant_id" uuid not null,
    "version" integer not null,
    "name" text not null,
    "party_id" uuid not null,
    "description" text not null,
    "report_type" text not null,
    "fsm_state_id" uuid null,
    "schedule_expression" text not null,
    "concurrency_policy" text not null,
    "scheduler_job_id" uuid null,
    "run_grant_id" uuid null,
    "pre_processing" text not null,
    "prepared_input_key" text null,
    "post_processing" text not null,
    "skipped_families" text not null default '',
    "sensitivity_targets" text not null default '',
    "is_official" boolean not null default true,
    "regulatory_book_type" text null,
    "cut_kind_code" text null,
    "cut_id" uuid null,
    "app_version_id" uuid null,
    "device" text null,
    "app_id" uuid null,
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
    check ("cut_id" is null or "cut_kind_code" is not null)
);

-- Composite natural key: unique combination for active records
create unique index if not exists report_definitions_name_party_id_uniq_idx
on "ores_reporting_report_definitions_tbl" (tenant_id, name, party_id)
where valid_to = ores_utility_infinity_timestamp_fn();

-- Version uniqueness for optimistic concurrency
create unique index if not exists report_definitions_version_uniq_idx
on "ores_reporting_report_definitions_tbl" (tenant_id, id, version)
where valid_to = ores_utility_infinity_timestamp_fn();

create unique index if not exists report_definitions_id_uniq_idx
on "ores_reporting_report_definitions_tbl" (tenant_id, id)
where valid_to = ores_utility_infinity_timestamp_fn();

create index if not exists report_definitions_tenant_idx
on "ores_reporting_report_definitions_tbl" (tenant_id)
where valid_to = ores_utility_infinity_timestamp_fn();

create or replace function ores_reporting_report_definitions_insert_fn()
returns trigger as $$
declare
    current_version integer;
begin
    -- Validate tenant_id
    NEW.tenant_id := ores_iam_validate_tenant_fn(NEW.tenant_id);

    -- Validate report_type (soft FK to ores_reporting_report_types_tbl)
    if not exists (
        select 1 from ores_reporting_report_types_tbl
        where tenant_id = ores_utility_system_tenant_id_fn()
          and code = NEW.report_type
          and valid_to = ores_utility_infinity_timestamp_fn()
    ) then
        raise exception 'Invalid report_type: %. No active report type found with this code.', NEW.report_type
            using errcode = '23503';
    end if;

    -- Validate regulatory_book_type (optional soft FK to ores_refdata_regulatory_book_types_tbl)
    if NEW.regulatory_book_type is not null then
        if not exists (
            select 1 from ores_refdata_regulatory_book_types_tbl
            where tenant_id = ores_utility_system_tenant_id_fn()
              and code = NEW.regulatory_book_type
              and valid_to = ores_utility_infinity_timestamp_fn()
        ) then
            raise exception 'Invalid regulatory_book_type: %. No active regulatory book type found with this code.', NEW.regulatory_book_type
                using errcode = '23503';
        end if;
    end if;

    -- Validate cut_kind_code (optional soft FK to ores_reporting_cut_kinds_tbl)
    if NEW.cut_kind_code is not null then
        if not exists (
            select 1 from ores_reporting_cut_kinds_tbl
            where (tenant_id = NEW.tenant_id
               or tenant_id = ores_utility_system_tenant_id_fn())
              and code = NEW.cut_kind_code
              and valid_to = ores_utility_infinity_timestamp_fn()
        ) then
            raise exception 'Invalid cut_kind_code: %. No active cut kind found with this code.', NEW.cut_kind_code
                using errcode = '23503';
        end if;
    end if;

    -- An official definition reads no sandbox: it cannot become official
    -- while the scope of one of its risk report configurations names a
    -- sandbox portfolio or a virtual book.
    if NEW.is_official
       and ores_reporting_definition_scope_has_sandbox_fn(NEW.tenant_id, NEW.id) then
        raise exception 'Invalid is_official: report definition % has sandbox portfolios or virtual books in its scope.',
            NEW.id
            using errcode = '23514';
    end if;

    -- A typed report reads the books of its type only: it cannot be typed
    -- while the scope of one of its risk report configurations names a book
    -- of another type.
    if NEW.regulatory_book_type is not null
       and ores_reporting_definition_scope_names_other_type_fn(
               NEW.tenant_id, NEW.id, NEW.regulatory_book_type) then
        raise exception 'Invalid regulatory_book_type: report definition % has books of another regulatory book type in its scope.',
            NEW.id
            using errcode = '23514';
    end if;
    -- Validate change_reason_code
    NEW.change_reason_code := ores_dq_validate_change_reason_fn(NEW.tenant_id, NEW.change_reason_code);

    -- The actor is validated before the version management and any parent
    -- touch below: the validator accepts a username only while a current
    -- account row holds it, and a self write retires that row.
    NEW.modified_by := ores_iam_validate_account_username_fn(NEW.modified_by);

    -- Version management
    select version into current_version
    from "ores_reporting_report_definitions_tbl"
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
                    'report_definition',
                    'id');
            end if;
        elsif NEW.version != current_version then
            perform ores_outcome_raise_fn(
                'version_conflict',
                'report_definition',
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
        update "ores_reporting_report_definitions_tbl"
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

create or replace trigger ores_reporting_report_definitions_insert_trg
before insert on "ores_reporting_report_definitions_tbl"
for each row execute function ores_reporting_report_definitions_insert_fn();

create or replace rule ores_reporting_report_definitions_delete_rule as
on delete to "ores_reporting_report_definitions_tbl" do instead (
    update "ores_reporting_report_definitions_tbl"
    set valid_to = clock_timestamp()
    where tenant_id = OLD.tenant_id
      and id = OLD.id
      and valid_to = ores_utility_infinity_timestamp_fn();
);
