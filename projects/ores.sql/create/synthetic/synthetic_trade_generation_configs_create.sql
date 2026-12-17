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
 * Trade Generation Config Table
 *
 * A named recipe for the trades one party's books receive. It is the
 * population as configuration: a reviewer reads the row and the two scope
 * lists rather than a command.
 *
 * The row names the booking party, the instrument family, the tenor and
 * notional bands, the as-of anchor and the seed. The book scope and the
 * counterparty scope are the two multi-valued field sets and live in child
 * tables, one row per book and one row per counterparty, the same
 * one-config-many-children shape fx_spot_generation_config uses for its
 * gmm_component rows and ir_curve_generation_config for its
 * ir_curve_template_entry rows.
 *
 * The booking party is the row's own party_id. The writer sets
 * app.current_party_id to it before each trade, because the trading
 * insert triggers overwrite the instrument's party from session state.
 *
 * The two scope lists are the child tables trade_generation_book and
 * trade_generation_counterparty, one row per book and one row per
 * counterparty. Both are edited from this configuration's detail dialog.
 *
 * The population is a function of the pair (seed, as-of anchor). The seed
 * pins the shape of the population and not the identity of its rows. The
 * same pair emits the same rows; a later anchor moves the population
 * forward rather than repeating it. See
 * [[id:6E648B05-2ADB-4E03-89CB-D4670CB72FC3][Investigation: Populating ACME
 * with a trade population]], "What makes a seed deterministic".
 */

create table if not exists "ores_synthetic_trade_generation_configs_tbl" (
    "id" uuid not null,
    "tenant_id" uuid not null,
    "version" integer not null,
    "party_id" uuid not null,
    "name" text not null,
    "description" text not null,
    "asset_class_code" text not null,
    "min_tenor_code" text not null,
    "max_tenor_code" text not null,
    "min_notional" numeric(38, 12) not null,
    "max_notional" numeric(38, 12) not null,
    "as_of_date" date not null,
    "seed" bigint not null,
    "trades_per_book" integer not null,
    "structures_per_book" integer not null,
    "ibor_share" double precision not null,
    "enabled" boolean not null,
    "reference_curve_id" text null,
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
    check ("name" <> ''),
    check ("min_tenor_code" <> ''),
    check ("max_tenor_code" <> ''),
    check ("min_notional" >= 0),
    check ("max_notional" >= "min_notional"),
    check ("seed" > 0),
    check ("trades_per_book" > 0),
    check ("ibor_share" between 0 and 1)
);

-- Composite natural key: unique combination for active records
create unique index if not exists trade_generation_configs_party_id_name_uniq_idx
on "ores_synthetic_trade_generation_configs_tbl" (tenant_id, party_id, name)
where valid_to = ores_utility_infinity_timestamp_fn();

-- Version uniqueness for optimistic concurrency
create unique index if not exists trade_generation_configs_version_uniq_idx
on "ores_synthetic_trade_generation_configs_tbl" (tenant_id, id, version)
where valid_to = ores_utility_infinity_timestamp_fn();

create unique index if not exists trade_generation_configs_id_uniq_idx
on "ores_synthetic_trade_generation_configs_tbl" (tenant_id, id)
where valid_to = ores_utility_infinity_timestamp_fn();

create index if not exists trade_generation_configs_tenant_idx
on "ores_synthetic_trade_generation_configs_tbl" (tenant_id)
where valid_to = ores_utility_infinity_timestamp_fn();

create or replace function ores_synthetic_trade_generation_configs_insert_fn()
returns trigger as $$
declare
    current_version integer;
begin
    -- Validate tenant_id
    NEW.tenant_id := ores_iam_validate_tenant_fn(NEW.tenant_id);

    -- Validate asset_class_code
    NEW.asset_class_code := ores_refdata_validate_asset_class_code_fn(NEW.tenant_id, NEW.asset_class_code);

    -- Validate change_reason_code
    NEW.change_reason_code := ores_dq_validate_change_reason_fn(NEW.tenant_id, NEW.change_reason_code);

    -- The actor is validated before the version management and any parent
    -- touch below: the validator accepts a username only while a current
    -- account row holds it, and a self write retires that row.
    NEW.modified_by := ores_iam_validate_account_username_fn(NEW.modified_by);

    -- Version management
    select version into current_version
    from "ores_synthetic_trade_generation_configs_tbl"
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
                    'trade_generation_config',
                    'id');
            end if;
        elsif NEW.version != current_version then
            perform ores_outcome_raise_fn(
                'version_conflict',
                'trade_generation_config',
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
        update "ores_synthetic_trade_generation_configs_tbl"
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

create or replace trigger ores_synthetic_trade_generation_configs_insert_trg
before insert on "ores_synthetic_trade_generation_configs_tbl"
for each row execute function ores_synthetic_trade_generation_configs_insert_fn();

create or replace rule ores_synthetic_trade_generation_configs_delete_rule as
on delete to "ores_synthetic_trade_generation_configs_tbl" do instead (
    update "ores_synthetic_trade_generation_configs_tbl"
    set valid_to = clock_timestamp()
    where tenant_id = OLD.tenant_id
      and id = OLD.id
      and valid_to = ores_utility_infinity_timestamp_fn();
);

-- =============================================================================
-- Validation function for trade_generation_config
-- Validates that a id exists in the trade_generation_configs table.
-- Returns the validated value, or default if null/empty.
-- Validates against both the tenant's own data and the system tenant's canonical set.
-- =============================================================================
create or replace function ores_synthetic_validate_trade_generation_config_fn(
    p_tenant_id uuid,
    p_value uuid
) returns uuid as $$
begin
    -- Return default if null or empty
    if p_value is null then
        perform ores_outcome_raise_fn('missing_field', 'trade_generation_config');
    end if;

    -- Allow pass-through if neither this tenant nor the system tenant has
    -- seeded active trade_generation_configs yet (freshly provisioned tenant).
    if not exists (
        select 1 from ores_synthetic_trade_generation_configs_tbl
        where tenant_id in (p_tenant_id, ores_utility_system_tenant_id_fn())
          and valid_to = ores_utility_infinity_timestamp_fn()
    ) then
        return p_value;
    end if;

    -- Validate against this tenant's values and the system tenant's canonical set.
    if not exists (
        select 1 from ores_synthetic_trade_generation_configs_tbl
        where tenant_id in (p_tenant_id, ores_utility_system_tenant_id_fn())
          and id = p_value
          and valid_to = ores_utility_infinity_timestamp_fn()
    ) then
        raise exception 'Invalid trade_generation_config: %. Must be one of: %', p_value, (
            select string_agg(id::text, ', ' order by id)
            from ores_synthetic_trade_generation_configs_tbl
            where tenant_id in (p_tenant_id, ores_utility_system_tenant_id_fn())
              and valid_to = ores_utility_infinity_timestamp_fn()
        ) using errcode = '23503';
    end if;

    return p_value;
end;
$$ language plpgsql security definer set search_path = public, pg_temp;

-- =============================================================================
-- Row-level security: tenant isolation for Trade Generation Config
-- =============================================================================
alter table ores_synthetic_trade_generation_configs_tbl enable row level security;

drop policy if exists trade_generation_configs_tbl_tenant_isolation_policy
    on ores_synthetic_trade_generation_configs_tbl;

create policy trade_generation_configs_tbl_tenant_isolation_policy
on ores_synthetic_trade_generation_configs_tbl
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
drop policy if exists trade_generation_configs_tbl_party_isolation_policy
    on ores_synthetic_trade_generation_configs_tbl;

create policy trade_generation_configs_tbl_party_isolation_policy
on ores_synthetic_trade_generation_configs_tbl
as restrictive
for all using (
    ores_iam_visible_party_ids_fn() is null
    or party_id = ANY(ores_iam_visible_party_ids_fn())
)
with check (
    ores_iam_visible_party_ids_fn() is null
    or party_id = ANY(ores_iam_visible_party_ids_fn())
);
