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
 * Build Message Table
 *
 * One message of one attempt to build a produced object: a curve, an FX forward
 * ladder, or a volatility surface.
 *
 * An attempt that is refused or deferred writes no set, so the reason was told to
 * the caller and then lost. A reader of the object saw the last set that was
 * published and nothing of the attempts after it. This row keeps the reason with
 * the object. The publication lifecycle writes one row when it refuses to raise a
 * request for a subject, and one when an apply is refused or is deferred. An
 * attempt that publishes writes its set, and the set is its record.
 *
 * It is a record and not a lifecycle: a row is written once and nothing edits it.
 * The messages of the last build of an object are the rows of its party, kind and
 * subject that carry the latest built_at.
 */

create table if not exists "ores_marketdata_build_messages_tbl" (
    "id" uuid not null,
    "tenant_id" uuid not null,
    "version" integer not null,
    "party_id" uuid not null,
    "kind_code" text not null,
    "subject_key" text not null,
    "built_at" timestamp with time zone not null,
    "as_of" timestamp with time zone not null,
    "severity_code" text not null,
    "step_code" text not null,
    "code" text not null,
    "message" text not null,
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
    check ("party_id" <> ores_utility_nil_uuid_fn()),
    check ("kind_code" <> ''),
    check ("subject_key" <> ''),
    check ("severity_code" in ('error', 'warning')),
    check ("step_code" in ('raise', 'apply')),
    check ("code" <> '')
);

-- Version uniqueness for optimistic concurrency
create unique index if not exists build_messages_version_uniq_idx
on "ores_marketdata_build_messages_tbl" (tenant_id, id, version)
where valid_to = ores_utility_infinity_timestamp_fn();

create unique index if not exists build_messages_id_uniq_idx
on "ores_marketdata_build_messages_tbl" (tenant_id, id)
where valid_to = ores_utility_infinity_timestamp_fn();

create index if not exists build_messages_tenant_idx
on "ores_marketdata_build_messages_tbl" (tenant_id)
where valid_to = ores_utility_infinity_timestamp_fn();

create index if not exists build_messages_subject_idx
on "ores_marketdata_build_messages_tbl" (party_id, kind_code, subject_key, built_at);

create or replace function ores_marketdata_build_messages_insert_fn()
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
    from "ores_marketdata_build_messages_tbl"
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
                    'build_message',
                    'id');
            end if;
        elsif NEW.version != current_version then
            perform ores_outcome_raise_fn(
                'version_conflict',
                'build_message',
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
        update "ores_marketdata_build_messages_tbl"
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

create or replace trigger ores_marketdata_build_messages_insert_trg
before insert on "ores_marketdata_build_messages_tbl"
for each row execute function ores_marketdata_build_messages_insert_fn();

create or replace rule ores_marketdata_build_messages_delete_rule as
on delete to "ores_marketdata_build_messages_tbl" do instead (
    update "ores_marketdata_build_messages_tbl"
    set valid_to = clock_timestamp()
    where tenant_id = OLD.tenant_id
      and id = OLD.id
      and valid_to = ores_utility_infinity_timestamp_fn();
);

-- =============================================================================
-- Row-level security: tenant isolation for Build Message
-- =============================================================================
alter table ores_marketdata_build_messages_tbl enable row level security;

drop policy if exists build_messages_tbl_tenant_isolation_policy
    on ores_marketdata_build_messages_tbl;

create policy build_messages_tbl_tenant_isolation_policy
on ores_marketdata_build_messages_tbl
for all using (
    tenant_id = ores_iam_current_tenant_id_fn()
)
with check (
    tenant_id = ores_iam_current_tenant_id_fn()
);
