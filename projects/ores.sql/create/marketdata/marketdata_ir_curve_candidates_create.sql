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
 * Ir Curve Candidate Table
 *
 * A bootstrap solves a curve configuration's pillars against the quotes they read
 * at an as-of, and writes the discount factors as observations of the
 * configuration's output series. Those observations are the candidate's points.
 * This record is what the bootstrap found beside them: whether it converged, the
 * configuration version it followed and the facts the curve's health is graded
 * from. The series each point read are on the point's observation_lineage, and
 * the output series is the one the configuration version names. A publish names a version of this record, so a decision
 * covers the numbers it was raised for.
 *
 * The configuration and the as-of are the natural key, and the id is derived from
 * both, so a bootstrap of the same configuration at the same as-of names the same
 * record. A bootstrap whose result is unchanged writes nothing; one whose result
 * changed writes a new version, and its history keeps the earlier one.
 *
 * A bootstrap that did not converge is a candidate too, with no points and the
 * reason it failed, so the raise can refuse it in words a person reads. A
 * bootstrap whose inputs have not arrived is not: it waits, and writes nothing.
 */

create table if not exists "ores_marketdata_ir_curve_candidates_tbl" (
    "id" uuid not null,
    "tenant_id" uuid not null,
    "version" integer not null,
    "bootstrap_config_id" uuid not null,
    "as_of" timestamp with time zone not null,
    "party_id" uuid not null,
    "bootstrap_config_version" integer not null,
    "failure_reason" text not null,
    "health_pillars" jsonb not null,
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
    check ("as_of" > '1970-01-01 00:00:00+00'::timestamp with time zone),
    check (jsonb_typeof("health_pillars") = 'array')
);

-- Composite natural key: unique combination for active records
create unique index if not exists ir_curve_candidates_bootstrap_config_id_as_of_uniq_idx
on "ores_marketdata_ir_curve_candidates_tbl" (tenant_id, bootstrap_config_id, as_of)
where valid_to = ores_utility_infinity_timestamp_fn();

-- Version uniqueness for optimistic concurrency
create unique index if not exists ir_curve_candidates_version_uniq_idx
on "ores_marketdata_ir_curve_candidates_tbl" (tenant_id, id, version)
where valid_to = ores_utility_infinity_timestamp_fn();

create unique index if not exists ir_curve_candidates_id_uniq_idx
on "ores_marketdata_ir_curve_candidates_tbl" (tenant_id, id)
where valid_to = ores_utility_infinity_timestamp_fn();

create index if not exists ir_curve_candidates_tenant_idx
on "ores_marketdata_ir_curve_candidates_tbl" (tenant_id)
where valid_to = ores_utility_infinity_timestamp_fn();

create index if not exists ir_curve_candidates_ir_curve_candidates_config_idx
on "ores_marketdata_ir_curve_candidates_tbl" (tenant_id, bootstrap_config_id, as_of desc)
where valid_to = ores_utility_infinity_timestamp_fn();

create or replace function ores_marketdata_ir_curve_candidates_insert_fn()
returns trigger as $$
declare
    current_version integer;
begin
    -- Validate tenant_id
    NEW.tenant_id := ores_iam_validate_tenant_fn(NEW.tenant_id);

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

    -- Validate change_reason_code
    NEW.change_reason_code := ores_dq_validate_change_reason_fn(NEW.tenant_id, NEW.change_reason_code);

    -- The actor is validated before the version management and any parent
    -- touch below: the validator accepts a username only while a current
    -- account row holds it, and a self write retires that row.
    NEW.modified_by := ores_iam_validate_account_username_fn(NEW.modified_by);

    -- Version management
    select version into current_version
    from "ores_marketdata_ir_curve_candidates_tbl"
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
                    'ir_curve_candidate',
                    'id');
            end if;
        elsif NEW.version != current_version then
            perform ores_outcome_raise_fn(
                'version_conflict',
                'ir_curve_candidate',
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
        update "ores_marketdata_ir_curve_candidates_tbl"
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

create or replace trigger ores_marketdata_ir_curve_candidates_insert_trg
before insert on "ores_marketdata_ir_curve_candidates_tbl"
for each row execute function ores_marketdata_ir_curve_candidates_insert_fn();

create or replace rule ores_marketdata_ir_curve_candidates_delete_rule as
on delete to "ores_marketdata_ir_curve_candidates_tbl" do instead (
    update "ores_marketdata_ir_curve_candidates_tbl"
    set valid_to = clock_timestamp()
    where tenant_id = OLD.tenant_id
      and id = OLD.id
      and valid_to = ores_utility_infinity_timestamp_fn();
);

-- =============================================================================
-- Row-level security: tenant isolation for Ir Curve Candidate
-- =============================================================================
alter table ores_marketdata_ir_curve_candidates_tbl enable row level security;

drop policy if exists ir_curve_candidates_tbl_tenant_isolation_policy
    on ores_marketdata_ir_curve_candidates_tbl;

create policy ir_curve_candidates_tbl_tenant_isolation_policy
on ores_marketdata_ir_curve_candidates_tbl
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
drop policy if exists ir_curve_candidates_tbl_party_isolation_policy
    on ores_marketdata_ir_curve_candidates_tbl;

create policy ir_curve_candidates_tbl_party_isolation_policy
on ores_marketdata_ir_curve_candidates_tbl
as restrictive
for all using (
    ores_iam_visible_party_ids_fn() is null
    or party_id = ANY(ores_iam_visible_party_ids_fn())
)
with check (
    ores_iam_visible_party_ids_fn() is null
    or party_id = ANY(ores_iam_visible_party_ids_fn())
);
