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
 * Template: sql_schema_junction_create.mustache
 * To modify, update the template and regenerate.
 *
 * Report Member Table
 *
 * Junction between a composite report definition and each report definition it
 * combines. A row states the member's role in the composite's group type, its
 * mode, launch when the composite starts a run of the member on its own cut or
 * latest when it reads the member's newest completed run, and for a latest
 * member the maximum age of that run in seconds. The member names no engine and
 * no cut: the engine is the member definition's own pin, and the data body is the
 * composite's. The model is stated in
 * [[id:239BE995-606E-4821-AD45-6EA4E1078DFA][Composite reports: definitions composed of member reports]].
 *
 * A guard on the table refuses a member that would make the dependency graph
 * cyclic, a composite whose report type states no member roles, a role that
 * type does not state, a member whose report type's output is a comparison, and
 * a mode or maximum age that do not agree.
 */

create table if not exists "ores_reporting_report_members_tbl" (
    "composite_definition_id" uuid not null,
    "tenant_id" uuid not null,
    "member_definition_id" uuid not null,
    "version" integer not null,
    "member_role" text not null,
    "mode" text not null,
    "maximum_age_seconds" integer not null default 0,
    "modified_by" text not null,
    "performed_by" text not null,
    "acting_agent" text not null default '',
    "change_reason_code" text not null,
    "change_commentary" text not null,
    "valid_from" timestamp with time zone not null,
    "valid_to" timestamp with time zone not null,
    primary key (tenant_id, composite_definition_id, member_definition_id, valid_from),
    exclude using gist (
        tenant_id WITH =,
        composite_definition_id WITH =,
        member_definition_id WITH =,
        tstzrange(valid_from, valid_to) WITH &&
    ),
    check ("valid_from" < "valid_to")
);

-- Index for looking up the members of a composite report
create index if not exists report_members_composite_definition_idx
on "ores_reporting_report_members_tbl" (composite_definition_id)
where valid_to = ores_utility_infinity_timestamp_fn();

-- Index for finding the composites a report definition is a member of
create index if not exists report_members_member_definition_idx
on "ores_reporting_report_members_tbl" (member_definition_id)
where valid_to = ores_utility_infinity_timestamp_fn();

-- Unique constraint on active records for ON CONFLICT support
create unique index if not exists report_members_uniq_idx
on "ores_reporting_report_members_tbl" (tenant_id, composite_definition_id, member_definition_id)
where valid_to = ores_utility_infinity_timestamp_fn();

create index if not exists report_members_tenant_idx
on "ores_reporting_report_members_tbl" (tenant_id)
where valid_to = ores_utility_infinity_timestamp_fn();

create or replace function ores_reporting_report_members_insert_fn()
returns trigger as $$
declare
    current_version integer;
begin
    -- Validate tenant_id
    new.tenant_id := ores_iam_validate_tenant_fn(new.tenant_id);

    -- The actor is validated before the version management below: the
    -- validator accepts a username only while a current account row holds
    -- it, and a self write retires that row.
    new.modified_by := ores_iam_validate_account_username_fn(new.modified_by);

    -- Version management
    select version into current_version
    from "ores_reporting_report_members_tbl"
    where tenant_id = new.tenant_id
    and composite_definition_id = new.composite_definition_id
    and member_definition_id = new.member_definition_id
    and valid_to = ores_utility_infinity_timestamp_fn()
    for update;

    if found then
        -- Version zero means one thing: no current link exists. So a create
        -- that collides with a live link is refused here, unless the writer
        -- states that it replaces whatever is there.
        if new.version = 0 then
            if not ores_utility_version_replace_allowed_fn() then
                perform ores_outcome_raise_fn(
                    'already_exists',
                    'report_members',
                    'composite_definition_id');
            end if;
        elsif new.version != current_version then
            perform ores_outcome_raise_fn(
                'version_conflict',
                'report_members',
                'composite_definition_id',
                new.version::text,
                current_version::text);
        end if;
        new.version = current_version + 1;

        -- Close existing record.
        -- clock_timestamp(), not current_timestamp: current_timestamp is
        -- frozen for the whole transaction, so a same-transaction
        -- multi-write to this row (e.g. the same junction pair touched
        -- twice in one transaction) would collide with itself.
        -- clock_timestamp() always advances.
        update "ores_reporting_report_members_tbl"
        set valid_to = clock_timestamp()
        where tenant_id = new.tenant_id
        and composite_definition_id = new.composite_definition_id
        and member_definition_id = new.member_definition_id
        and valid_to = ores_utility_infinity_timestamp_fn()
        and valid_from < clock_timestamp();
    else
        new.version = 1;
    end if;

    new.valid_from = clock_timestamp();
    new.valid_to = ores_utility_infinity_timestamp_fn();

    new.performed_by = coalesce(ores_iam_current_service_fn(), current_user);
    new.acting_agent = coalesce(ores_iam_current_agent_fn(), '');

    new.change_reason_code := ores_dq_validate_change_reason_fn(new.tenant_id, new.change_reason_code);

    -- Validate composite_definition_id (soft FK to ores_reporting_report_definitions_tbl)
    if not exists (
        select 1 from ores_reporting_report_definitions_tbl
        where tenant_id = new.tenant_id
          and id = new.composite_definition_id
          and valid_to = ores_utility_infinity_timestamp_fn()
    ) then
        raise exception 'Invalid composite_definition_id: %. No report definition found with this id.', new.composite_definition_id
            using errcode = '23503';
    end if;

    -- Validate member_definition_id (soft FK to ores_reporting_report_definitions_tbl)
    if not exists (
        select 1 from ores_reporting_report_definitions_tbl
        where tenant_id = new.tenant_id
          and id = new.member_definition_id
          and valid_to = ores_utility_infinity_timestamp_fn()
    ) then
        raise exception 'Invalid member_definition_id: %. No report definition found with this id.', new.member_definition_id
            using errcode = '23503';
    end if;

    return new;
end;
$$ language plpgsql;

create or replace trigger ores_reporting_report_members_insert_trg
before insert on "ores_reporting_report_members_tbl"
for each row
execute function ores_reporting_report_members_insert_fn();

create or replace rule ores_reporting_report_members_delete_rule as
on delete to "ores_reporting_report_members_tbl"
do instead
  update "ores_reporting_report_members_tbl"
  set valid_to = clock_timestamp()
  where tenant_id = old.tenant_id
  and composite_definition_id = old.composite_definition_id
  and member_definition_id = old.member_definition_id
  and valid_to = ores_utility_infinity_timestamp_fn();
