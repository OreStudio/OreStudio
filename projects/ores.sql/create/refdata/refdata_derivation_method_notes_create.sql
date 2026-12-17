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
 * Derivation Method Note Table
 *
 * The human half of the stamp a derived market_series carries. A series states
 * its derivation_kind and derivation_config_version; the note for that pair
 * states, in a few sentences, the assumptions the method rests on, what it fits,
 * what it does not fit, and how the generated market data it reads was
 * initialised, and it names the knowledge page that owns the method.
 *
 * The version means what the series' derivation_config_version means for the
 * kind. For a kind whose configuration is the method itself, such as
 * IR_VOL_DERIVATION, it is the method's version, and a note is written for each
 * version a value can carry. For a kind whose configuration is a blueprint or a
 * curve config, such as IR_VOL_SURFACE_CALIBRATION, the stamped version is the
 * config's, which says nothing about the method, so the note is written once at
 * version 0 and stands for every config version of the kind.
 *
 * A derived series whose kind and version have no note is refused at write, so no
 * value exists whose limits nobody can read. OBSERVED is not a derivation and
 * needs no note. Managed by the system tenant, like other refdata code tables.
 */

create table if not exists "ores_refdata_derivation_method_notes_tbl" (
    "derivation_kind" text not null,
    "method_version" integer not null,
    "tenant_id" uuid not null,
    "version" integer not null,
    "name" text not null,
    "assumptions" text not null,
    "fits" text not null,
    "does_not_fit" text not null,
    "initialisation" text not null,
    "knowledge_page" text not null,
    "modified_by" text not null,
    "performed_by" text not null,
    "acting_agent" text not null default '',
    "change_reason_code" text not null,
    "change_commentary" text not null,
    "valid_from" timestamp with time zone not null,
    "valid_to" timestamp with time zone not null,
    primary key (tenant_id, derivation_kind, method_version, valid_from, valid_to),
    exclude using gist (
        tenant_id WITH =,
        derivation_kind WITH =,
        method_version WITH =,
        tstzrange(valid_from, valid_to) WITH &&
    ),
    check ("valid_from" < "valid_to"),
    check ("derivation_kind" <> '')
);

-- Version uniqueness for optimistic concurrency
create unique index if not exists derivation_method_notes_version_uniq_idx
on "ores_refdata_derivation_method_notes_tbl" (tenant_id, derivation_kind, method_version, version)
where valid_to = ores_utility_infinity_timestamp_fn();

create unique index if not exists derivation_method_notes_derivation_kind_method_version_uniq_idx
on "ores_refdata_derivation_method_notes_tbl" (tenant_id, derivation_kind, method_version)
where valid_to = ores_utility_infinity_timestamp_fn();

create index if not exists derivation_method_notes_tenant_idx
on "ores_refdata_derivation_method_notes_tbl" (tenant_id)
where valid_to = ores_utility_infinity_timestamp_fn();

create or replace function ores_refdata_derivation_method_notes_insert_fn()
returns trigger as $$
declare
    current_version integer;
begin
    -- Validate tenant_id
    NEW.tenant_id := ores_iam_validate_tenant_fn(NEW.tenant_id);

    -- Validate derivation_kind
    NEW.derivation_kind := ores_refdata_validate_derivation_kind_fn(NEW.tenant_id, NEW.derivation_kind);

    -- Validate change_reason_code
    NEW.change_reason_code := ores_dq_validate_change_reason_fn(NEW.tenant_id, NEW.change_reason_code);

    -- The actor is validated before the version management and any parent
    -- touch below: the validator accepts a username only while a current
    -- account row holds it, and a self write retires that row.
    NEW.modified_by := ores_iam_validate_account_username_fn(NEW.modified_by);

    -- Version management
    select version into current_version
    from "ores_refdata_derivation_method_notes_tbl"
    where tenant_id = NEW.tenant_id
      and derivation_kind = NEW.derivation_kind and method_version = NEW.method_version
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
                    'derivation_method_note',
                    'derivation_kind');
            end if;
        elsif NEW.version != current_version then
            perform ores_outcome_raise_fn(
                'version_conflict',
                'derivation_method_note',
                'derivation_kind',
                NEW.version::text,
                current_version::text);
        end if;
        NEW.version = current_version + 1;
        -- clock_timestamp(), not current_timestamp: current_timestamp is
        -- frozen for the whole transaction, so a same-transaction
        -- multi-write to this row (e.g. a composite entity's parent
        -- touched twice by two different children in one transaction)
        -- would collide with itself. clock_timestamp() always advances.
        update "ores_refdata_derivation_method_notes_tbl"
        set valid_to = clock_timestamp()
        where tenant_id = NEW.tenant_id
          and derivation_kind = NEW.derivation_kind and method_version = NEW.method_version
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

create or replace trigger ores_refdata_derivation_method_notes_insert_trg
before insert on "ores_refdata_derivation_method_notes_tbl"
for each row execute function ores_refdata_derivation_method_notes_insert_fn();

create or replace rule ores_refdata_derivation_method_notes_delete_rule as
on delete to "ores_refdata_derivation_method_notes_tbl" do instead (
    update "ores_refdata_derivation_method_notes_tbl"
    set valid_to = clock_timestamp()
    where tenant_id = OLD.tenant_id
      and derivation_kind = OLD.derivation_kind and method_version = OLD.method_version
      -- A tenant reads the shared rows of the system tenant, so OLD can be one.
      -- The rule runs with the owner's rights, which row-level security does
      -- not bind, so the rule states the own-tenant limit that the delete
      -- policy cannot enforce here.
      and tenant_id = ores_iam_current_tenant_id_fn()
      and valid_to = ores_utility_infinity_timestamp_fn();
);

-- =============================================================================
-- Row-level security: tenant isolation for Derivation Method Note
-- Every session reads its own rows and the system tenant's rows; writes
-- stay the current tenant's.
-- =============================================================================
alter table ores_refdata_derivation_method_notes_tbl enable row level security;

drop policy if exists derivation_method_notes_tbl_tenant_isolation_policy
    on ores_refdata_derivation_method_notes_tbl;

create policy derivation_method_notes_tbl_tenant_isolation_policy
on ores_refdata_derivation_method_notes_tbl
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
drop policy if exists derivation_method_notes_tbl_shared_reference_read_policy
    on ores_refdata_derivation_method_notes_tbl;

create policy derivation_method_notes_tbl_shared_reference_read_policy
on ores_refdata_derivation_method_notes_tbl
for select using (
    tenant_id = ores_iam_current_tenant_id_fn()
    or tenant_id = ores_utility_system_tenant_id_fn()
);
