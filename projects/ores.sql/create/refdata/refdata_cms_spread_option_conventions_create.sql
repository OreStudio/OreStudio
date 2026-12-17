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
 * CMS Spread Option Convention Table
 *
 * Describes how ORE builds a constant-maturity-swap spread option: where its
 * forward starts, how long its underlying swap runs, when it fixes, and the
 * calendar and conventions its schedule rolls on. Corresponds to the
 * <CmsSpreadOption> element in ORE conventions.xml. The id field is the natural
 * key (ORE <Id> element).
 *
 * All eight fields are required and the corpus sets all eight in all twelve
 * elements, which are otherwise identical: one convention shared by twelve files.
 * The two period fields and the spot days stay in ORE's spelling, because they
 * are tenors rather than frequency enumerations; the day count and the roll
 * convention are normalised to the canonical codes the other tables hold.
 */

create table if not exists "ores_refdata_cms_spread_option_conventions_tbl" (
    "id" text not null,
    "tenant_id" uuid not null,
    "version" integer not null,
    "party_id" uuid not null,
    "forward_start" text not null,
    "spot_days" text not null,
    "swap_tenor" text not null,
    "fixing_days" integer not null,
    "calendar" text not null,
    "day_count_fraction" text not null,
    "roll_convention" text not null,
    "oresmd_uri" text null,
    "modified_by" text not null,
    "performed_by" text not null,
    "acting_agent" text not null default '',
    "change_reason_code" text not null,
    "change_commentary" text not null,
    "valid_from" timestamp with time zone not null,
    "valid_to" timestamp with time zone not null,
    primary key (tenant_id, id, party_id, valid_from, valid_to),
    exclude using gist (
        tenant_id WITH =,
        id WITH =,
        party_id WITH =,
        tstzrange(valid_from, valid_to) WITH &&
    ),
    check ("valid_from" < "valid_to"),
    check ("id" <> '')
);

-- Version uniqueness for optimistic concurrency
create unique index if not exists cms_spread_option_conventions_version_uniq_idx
on "ores_refdata_cms_spread_option_conventions_tbl" (tenant_id, id, party_id, version)
where valid_to = ores_utility_infinity_timestamp_fn();

create unique index if not exists cms_spread_option_conventions_id_uniq_idx
on "ores_refdata_cms_spread_option_conventions_tbl" (tenant_id, id, party_id)
where valid_to = ores_utility_infinity_timestamp_fn();

create index if not exists cms_spread_option_conventions_tenant_idx
on "ores_refdata_cms_spread_option_conventions_tbl" (tenant_id)
where valid_to = ores_utility_infinity_timestamp_fn();

create or replace function ores_refdata_cms_spread_option_conventions_insert_fn()
returns trigger as $$
declare
    current_version integer;
begin
    -- Validate tenant_id
    NEW.tenant_id := ores_iam_validate_tenant_fn(NEW.tenant_id);

    -- Validate calendar (soft FK to ores_refdata_calendars_tbl)
    if not ores_refdata_calendar_code_exists_fn(NEW.calendar) then
        raise exception 'Invalid calendar: %. It is not a platform calendar code.', NEW.calendar
            using errcode = '23503';
    end if;

    -- Validate oresmd_uri (optional field -- skip validation when null)
    if NEW.oresmd_uri is not null then
        NEW.oresmd_uri := ores_marketdata_validate_oresmd_uri_fn(NEW.tenant_id, NEW.oresmd_uri);
    end if;

    -- Validate change_reason_code
    NEW.change_reason_code := ores_dq_validate_change_reason_fn(NEW.tenant_id, NEW.change_reason_code);

    -- The actor is validated before the version management and any parent
    -- touch below: the validator accepts a username only while a current
    -- account row holds it, and a self write retires that row.
    NEW.modified_by := ores_iam_validate_account_username_fn(NEW.modified_by);

    -- Version management
    select version into current_version
    from "ores_refdata_cms_spread_option_conventions_tbl"
    where tenant_id = NEW.tenant_id
      and id = NEW.id and party_id = NEW.party_id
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
                    'cms_spread_option_convention',
                    'id');
            end if;
        elsif NEW.version != current_version then
            perform ores_outcome_raise_fn(
                'version_conflict',
                'cms_spread_option_convention',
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
        update "ores_refdata_cms_spread_option_conventions_tbl"
        set valid_to = clock_timestamp()
        where tenant_id = NEW.tenant_id
          and id = NEW.id and party_id = NEW.party_id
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

create or replace trigger ores_refdata_cms_spread_option_conventions_insert_trg
before insert on "ores_refdata_cms_spread_option_conventions_tbl"
for each row execute function ores_refdata_cms_spread_option_conventions_insert_fn();

create or replace rule ores_refdata_cms_spread_option_conventions_delete_rule as
on delete to "ores_refdata_cms_spread_option_conventions_tbl" do instead (
    update "ores_refdata_cms_spread_option_conventions_tbl"
    set valid_to = clock_timestamp()
    where tenant_id = OLD.tenant_id
      and id = OLD.id and party_id = OLD.party_id
      and valid_to = ores_utility_infinity_timestamp_fn();
);

-- =============================================================================
-- Row-level security: tenant isolation for CMS Spread Option Convention
-- =============================================================================
alter table ores_refdata_cms_spread_option_conventions_tbl enable row level security;

drop policy if exists cms_spread_option_conventions_tbl_tenant_isolation_policy
    on ores_refdata_cms_spread_option_conventions_tbl;

create policy cms_spread_option_conventions_tbl_tenant_isolation_policy
on ores_refdata_cms_spread_option_conventions_tbl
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
drop policy if exists cms_spread_option_conventions_tbl_party_isolation_policy
    on ores_refdata_cms_spread_option_conventions_tbl;

create policy cms_spread_option_conventions_tbl_party_isolation_policy
on ores_refdata_cms_spread_option_conventions_tbl
as restrictive
for all using (
    ores_iam_visible_party_ids_fn() is null
    or party_id = ANY(ores_iam_visible_party_ids_fn())
)
with check (
    ores_iam_visible_party_ids_fn() is null
    or party_id = ANY(ores_iam_visible_party_ids_fn())
);
