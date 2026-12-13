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
 * Surface Resolution Table
 *
 * A calibration states its findings beside its candidate: a cell or a pillar
 * beyond the tolerance, an arbitrage, a point no contributor quoted. A trader who
 * reads them resolves each one. This record is one such resolution: it names the
 * surface by the kind of its blueprint and the blueprint itself, the as-of of the
 * calibration it applies to, the kind of resolution and the point it acts on.
 *
 * A calibration of the blueprint at the as-of reads every resolution that stands
 * for them and applies it, so a rerun at the same as-of gives the resolved
 * candidate. That candidate is published as any other is, through an approval
 * request a second person decides: the publish is the check on the resolutions,
 * so a resolution needs no approval of its own.
 *
 * Who recorded the resolution and why are the row's own audit columns:
 * modified_by names the person, and change_reason_code and
 * change_commentary give a reason of the surface category in that person's
 * words. A resolution is withdrawn by deleting its row. The act that withdraws it
 * first writes a version with the reason for the withdrawal, so the history keeps
 * who withdrew it and why as well as who recorded it.
 *
 * The kind of resolution says what target names:
 *
 * - exclude_quote leaves one quote out of the fit. For a swaption surface,
 *   target is the oresmd address of the quote's point, as the source series
 *   states it. An FX pillar mixes the quotes of several series that share one
 *   address, so for an FX surface target names the series and the pillar, as
 *   ~series=<series id>&point=1Y/25RR~, and the pillar is mixed from the other
 *   sources.
 * - roll_forward writes the last published surface in place of a fit. It acts
 *   on the whole surface, so target is empty.
 * - override_mark writes the trader's mark at one point of the surface, in
 *   place of what the fit states there or where the quotes state nothing.
 *   target is the oresmd address of the point, as the surface's output series
 *   writes it, and value is the mark.
 *
 * - pin_parameter keeps one parameter of a cell's smile at the trader's value
 *   while the fit searches the rest. target names the cell and the parameter,
 *   as =expiry=10Y&term=2Y&parameter=rho=, and value is the pinned value. A
 *   rho or a psi can be pinned; the level is the at-the-money point, which an
 *   override marks.
 * - switch_source fits the surface from another series the party holds in
 *   place of the blueprint's source, such as a second vendor's quotes on a day
 *   the usual vendor fails. target is the id of the chosen series, which quotes
 *   the same thing as the blueprint's source. One switch stands for a
 *   calibration at a time.
 *
 * Only an override and a pin state a value; every other kind holds zero. An
 * override's value is a volatility, so it is above zero; a pinned rho may be
 * zero or below.
 *
 * The blueprint, the as-of and the target are the natural key, so one point of
 * one calibration carries one resolution, and the whole surface carries one. Two
 * resolutions of the same point would contradict each other.
 *
 * The reason is a change reason of the surface category. The act that records
 * a resolution holds that rule, and the table does not, so a system write such as
 * a test fixture may state a reason of its own.
 */

create table if not exists "ores_marketdata_surface_resolutions_tbl" (
    "id" uuid not null,
    "tenant_id" uuid not null,
    "version" integer not null,
    "blueprint_id" uuid not null,
    "as_of" timestamp with time zone not null,
    "target" text not null,
    "resolution_kind" text not null,
    "party_id" uuid not null,
    "surface_kind" text not null,
    "value" double precision not null,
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
    check ("surface_kind" in ('ir_vol_surface', 'fx_vol_surface')),
    check ("resolution_kind" in ('exclude_quote', 'roll_forward', 'override_mark', 'pin_parameter', 'switch_source')),
    check ("resolution_kind" <> 'override_mark' or "value" > 0),
    check ("resolution_kind" in ('override_mark', 'pin_parameter') or "value" = 0),
    check (("resolution_kind" = 'roll_forward') = ("target" = '')),
    check ("change_commentary" <> '')
);

-- Composite natural key: unique combination for active records
create unique index if not exists surface_resolutions_blueprint_id_as_of_target_uniq_idx
on "ores_marketdata_surface_resolutions_tbl" (tenant_id, blueprint_id, as_of, target)
where valid_to = ores_utility_infinity_timestamp_fn();

-- Version uniqueness for optimistic concurrency
create unique index if not exists surface_resolutions_version_uniq_idx
on "ores_marketdata_surface_resolutions_tbl" (tenant_id, id, version)
where valid_to = ores_utility_infinity_timestamp_fn();

create unique index if not exists surface_resolutions_id_uniq_idx
on "ores_marketdata_surface_resolutions_tbl" (tenant_id, id)
where valid_to = ores_utility_infinity_timestamp_fn();

create index if not exists surface_resolutions_tenant_idx
on "ores_marketdata_surface_resolutions_tbl" (tenant_id)
where valid_to = ores_utility_infinity_timestamp_fn();

create index if not exists surface_resolutions_surface_resolutions_blueprint_idx
on "ores_marketdata_surface_resolutions_tbl" (tenant_id, blueprint_id, as_of desc)
where valid_to = ores_utility_infinity_timestamp_fn();

create or replace function ores_marketdata_surface_resolutions_insert_fn()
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
        raise exception 'Invalid party_id: %. No active party with this id.', NEW.party_id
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
    from "ores_marketdata_surface_resolutions_tbl"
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
                    'surface_resolution',
                    'id');
            end if;
        elsif NEW.version != current_version then
            perform ores_outcome_raise_fn(
                'version_conflict',
                'surface_resolution',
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
        update "ores_marketdata_surface_resolutions_tbl"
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

create or replace trigger ores_marketdata_surface_resolutions_insert_trg
before insert on "ores_marketdata_surface_resolutions_tbl"
for each row execute function ores_marketdata_surface_resolutions_insert_fn();

create or replace rule ores_marketdata_surface_resolutions_delete_rule as
on delete to "ores_marketdata_surface_resolutions_tbl" do instead (
    update "ores_marketdata_surface_resolutions_tbl"
    set valid_to = clock_timestamp()
    where tenant_id = OLD.tenant_id
      and id = OLD.id
      and valid_to = ores_utility_infinity_timestamp_fn();
);

-- =============================================================================
-- Row-level security: tenant isolation for Surface Resolution
-- =============================================================================
alter table ores_marketdata_surface_resolutions_tbl enable row level security;

drop policy if exists surface_resolutions_tbl_tenant_isolation_policy
    on ores_marketdata_surface_resolutions_tbl;

create policy surface_resolutions_tbl_tenant_isolation_policy
on ores_marketdata_surface_resolutions_tbl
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
drop policy if exists surface_resolutions_tbl_party_isolation_policy
    on ores_marketdata_surface_resolutions_tbl;

create policy surface_resolutions_tbl_party_isolation_policy
on ores_marketdata_surface_resolutions_tbl
as restrictive
for all using (
    ores_iam_visible_party_ids_fn() is null
    or party_id = ANY(ores_iam_visible_party_ids_fn())
)
with check (
    ores_iam_visible_party_ids_fn() is null
    or party_id = ANY(ores_iam_visible_party_ids_fn())
);
