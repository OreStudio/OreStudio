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
 * IR Curve Bootstrap Config Table
 *
 * Records *how* a curve is bootstrapped as a named, inspectable
 * artefact -- the "curve template" concept
 * [[id:A26CFA71-21C0-4E98-ABC4-25F0EAD517E3][Multicurve Management]] calls for. Owned by ores.refdata, matching
 * where every other recipe/config entity lives in this codebase
 * (crm_topology_config, curve_role, tenor), not ores.marketdata,
 * which owns only the generic value store the bootstrap output is
 * written into.
 *
 * output_series_id is a soft, cross-component reference into
 * ores.marketdata's market_series table -- the official curve series
 * this config publishes into -- deliberately not a hard FK constraint,
 * matching the same soft-reference principle already used for
 * market_series.derivation_config_id: the referenced table lives in a different
 * component/schema. The caller names an existing market_series row when it
 * creates the config, and the column is never null -- there is no "not yet
 * published" state to guard against.
 *
 * It is chosen and not minted, decided 2026-10-28 when the blueprint screens were
 * built. The draft had the owning service mint the series from the config's own
 * fields, which it cannot: a curve's oresmd URI carries the index name
 * (DISCOUNT/RATE/USD/USD-SOFR-FOMC) and the config holds the currency and the
 * index tenor and not the index, so no operation can compose the identity the
 * record is keyed by. A desk therefore points a new recipe at a series it already
 * holds, which is also what makes the column usable as the sole natural key.
 *
 * The config names no *input* series. Its pillars are the input: each pillar
 * carries the start and end tenor codes of the quote that fills it, and
 * curve_republish_service derives that quote's ORE key from the config's own
 * currency and the pillar's resolved dates, so a pillar is read from the series
 * the feed's tick for that pillar landed in. A raw-grid reference would be a
 * second spelling of the same input, with nothing keeping the two in step.
 *
 * curve_family_role (FUNDING/PROJECTION) and
 * discount_curve_config_id (self-referencing, null for FUNDING) encode
 * [[id:7CB0024B-84FB-4AE0-ADF2-763079E888D5][Multi-Curve Construction]]'s Funding-before-Projection build-order
 * dependency as data: a PROJECTION config's discount_curve_config_id
 * must point at a FUNDING config (strict two-tier, no chaining --
 * Multi-Curve Construction names basis-linked/cyclic Projection
 * dependencies as an explicit out-of-scope modelling gap, not something
 * this design should silently permit), and must not reference itself.
 *
 * funding_basis_code states what the discounting cash of the family earns, and
 * together with currency_code it is the family key: a currency holds one family
 * per basis its market quotes. The vocabulary is
 * [[id:f9945224-7199-47ca-9897-a67c0c4105c4][The funding basis of a curve family]].
 * A FUNDING row states the basis its own cash earns; a PROJECTION row states
 * the basis of the anchor it names, and the insert trigger holds the two equal,
 * because the members of a family share one anchor and therefore share its basis.
 * A projection that stated another basis would be a member of a family whose
 * anchor it does not read.
 *
 * interpolation_method and curve_family_role are small,
 * fixed-vocabulary fields intrinsic to this record (not references to
 * another entity), following the same plain-check-constraint pattern
 * ir_curve_generation_config.role's 'self_discounting'/discount/
 * projection vocabulary already establishes -- no lookup table for a
 * handful of values with no independent lifecycle of their own.
 * day_count_convention references the existing
 * day_count_fraction_type reference table. split_tenor_code
 * references tenor.code, following the same soft (undeclared,
 * documentation-only) tenor reference ir_curve_template_entry's own
 * start_tenor_code/end_tenor_code already use -- tenor validation
 * happens through the tenor_resolution machinery at the application
 * layer, not a per-consumer DB-level FK, consistent with that sibling
 * entity. For a single-segment interpolation_method, split_tenor_code
 * is a genuine value (the curve's own last pillar's end_tenor_code),
 * not a fabricated sentinel -- matching the spirit of
 * ir_curve_template_entries's own 'SPOT' tenor, which its own doc
 * comment is explicit isn't a sentinel hack either.
 */

create table if not exists "ores_refdata_ir_curve_bootstrap_configs_tbl" (
    "id" uuid not null,
    "tenant_id" uuid not null,
    "version" integer not null,
    "output_series_id" uuid not null,
    "party_id" uuid not null,
    "name" text not null,
    "currency_code" text not null,
    "index_tenor" text not null,
    "curve_family_role" text not null,
    "funding_basis_code" text not null,
    "discount_curve_config_id" uuid null,
    "foreign_anchor_config_id" uuid null,
    "index_curve_config_id" uuid null,
    "interpolation_method" text not null,
    "day_count_convention" text not null,
    "tenor_convention_code" text not null,
    "split_tenor_code" text not null,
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
    check ("curve_family_role" in ('FUNDING', 'PROJECTION')),
    check ("funding_basis_code" in ('OIS', 'USD', 'UNSECURED') or "funding_basis_code" ~ '^ONSHORE-[A-Z]{2}$'),
    check ("name" <> ''),
    check ("index_tenor" <> ''),
    check ("day_count_convention" <> ''),
    check ("split_tenor_code" <> ''),
    check ("discount_curve_config_id" is null or "discount_curve_config_id" <> "id"),
    check (("curve_family_role" = 'FUNDING' and "discount_curve_config_id" is null) or ("curve_family_role" = 'PROJECTION' and "discount_curve_config_id" is not null)),
    check (("foreign_anchor_config_id" is not null) = ("curve_family_role" = 'FUNDING' and ("funding_basis_code" = 'USD' or "funding_basis_code" like 'ONSHORE-%'))),
    check ("index_curve_config_id" is null or "foreign_anchor_config_id" is not null)
);

-- Unique output_series_id for active records
create unique index if not exists ir_curve_bootstrap_configs_output_series_id_uniq_idx
on "ores_refdata_ir_curve_bootstrap_configs_tbl" (tenant_id, output_series_id)
where valid_to = ores_utility_infinity_timestamp_fn();

-- Version uniqueness for optimistic concurrency
create unique index if not exists ir_curve_bootstrap_configs_version_uniq_idx
on "ores_refdata_ir_curve_bootstrap_configs_tbl" (tenant_id, id, version)
where valid_to = ores_utility_infinity_timestamp_fn();

create unique index if not exists ir_curve_bootstrap_configs_id_uniq_idx
on "ores_refdata_ir_curve_bootstrap_configs_tbl" (tenant_id, id)
where valid_to = ores_utility_infinity_timestamp_fn();

create index if not exists ir_curve_bootstrap_configs_tenant_idx
on "ores_refdata_ir_curve_bootstrap_configs_tbl" (tenant_id)
where valid_to = ores_utility_infinity_timestamp_fn();

create unique index if not exists ir_curve_bootstrap_configs_party_name_idx
on "ores_refdata_ir_curve_bootstrap_configs_tbl" (tenant_id, party_id, name)
where valid_to = ores_utility_infinity_timestamp_fn();

create or replace function ores_refdata_ir_curve_bootstrap_configs_insert_fn()
returns trigger as $$
declare
    current_version integer;
begin
    -- Validate tenant_id
    NEW.tenant_id := ores_iam_validate_tenant_fn(NEW.tenant_id);

    -- Validate day_count_convention
    NEW.day_count_convention := ores_refdata_validate_day_count_fraction_type_fn(NEW.tenant_id, NEW.day_count_convention);

    if NEW.curve_family_role = 'PROJECTION' then
        if not exists (
            select 1 from "ores_refdata_ir_curve_bootstrap_configs_tbl"
            where tenant_id = NEW.tenant_id
              and id = NEW.discount_curve_config_id
              and curve_family_role = 'FUNDING'
              and currency_code = NEW.currency_code
              and funding_basis_code = NEW.funding_basis_code
              and valid_to = ores_utility_infinity_timestamp_fn()
        ) then
            raise exception 'Invalid discount_curve_config_id: %. Must reference an active FUNDING config of the same currency and funding basis -- chaining a PROJECTION config off another PROJECTION config is not supported, and a projection belongs to the family of the anchor it names.', NEW.discount_curve_config_id
                using errcode = '23503';
        end if;
    end if;

    if NEW.curve_family_role <> 'FUNDING' then
        if exists (
            select 1 from "ores_refdata_ir_curve_bootstrap_configs_tbl"
            where tenant_id = NEW.tenant_id
              and discount_curve_config_id = NEW.id
              and curve_family_role = 'PROJECTION'
              and valid_to = ores_utility_infinity_timestamp_fn()
        ) then
            raise exception 'Cannot change curve_family_role away from FUNDING for %: still referenced as the discount curve by one or more active PROJECTION configs.', NEW.id
                using errcode = '23503';
        end if;
    end if;

    if exists (
        select 1 from "ores_refdata_ir_curve_bootstrap_configs_tbl"
        where tenant_id = NEW.tenant_id
          and discount_curve_config_id = NEW.id
          and curve_family_role = 'PROJECTION'
          and (currency_code <> NEW.currency_code
               or funding_basis_code <> NEW.funding_basis_code)
          and valid_to = ores_utility_infinity_timestamp_fn()
    ) then
        raise exception 'Cannot change the currency or funding basis of %: one or more active PROJECTION configs still discount off it, so they belong to the family it names.', NEW.id
            using errcode = '23503';
    end if;

    if NEW.foreign_anchor_config_id is not null and not exists (
        select 1 from "ores_refdata_ir_curve_bootstrap_configs_tbl"
        where tenant_id = NEW.tenant_id
          and id = NEW.foreign_anchor_config_id
          and curve_family_role = 'FUNDING'
          and funding_basis_code = 'OIS'
          and currency_code <> NEW.currency_code
          and (NEW.funding_basis_code <> 'USD' or currency_code = 'USD')
          and valid_to = ores_utility_infinity_timestamp_fn()
    ) then
        raise exception 'Invalid foreign_anchor_config_id: %. Must reference an active FUNDING config of the OIS basis in another currency, and in USD for a USD family.', NEW.foreign_anchor_config_id
            using errcode = '23503';
    end if;

    if NEW.index_curve_config_id is not null and not exists (
        select 1 from "ores_refdata_ir_curve_bootstrap_configs_tbl"
        where tenant_id = NEW.tenant_id
          and id = NEW.index_curve_config_id
          and curve_family_role = 'FUNDING'
          and funding_basis_code = 'OIS'
          and currency_code = NEW.currency_code
          and valid_to = ores_utility_infinity_timestamp_fn()
    ) then
        raise exception 'Invalid index_curve_config_id: %. Must reference an active FUNDING config of the OIS basis in the same currency.', NEW.index_curve_config_id
            using errcode = '23503';
    end if;

    if exists (
        select 1 from "ores_refdata_ir_curve_bootstrap_configs_tbl"
        where tenant_id = NEW.tenant_id
          and (foreign_anchor_config_id = NEW.id or index_curve_config_id = NEW.id)
          and valid_to = ores_utility_infinity_timestamp_fn()
          and (NEW.curve_family_role <> 'FUNDING'
               or NEW.funding_basis_code <> 'OIS'
               or (index_curve_config_id = NEW.id and currency_code <> NEW.currency_code)
               or (foreign_anchor_config_id = NEW.id
                   and (currency_code = NEW.currency_code
                        or (funding_basis_code = 'USD' and NEW.currency_code <> 'USD'))))
    ) then
        raise exception 'Cannot change the role, basis or currency of %: one or more active anchors are placed against it or project their basis leg off it.', NEW.id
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
    from "ores_refdata_ir_curve_bootstrap_configs_tbl"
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
                    'ir_curve_bootstrap_config',
                    'id');
            end if;
        elsif NEW.version != current_version then
            perform ores_outcome_raise_fn(
                'version_conflict',
                'ir_curve_bootstrap_config',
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
        update "ores_refdata_ir_curve_bootstrap_configs_tbl"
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

create or replace trigger ores_refdata_ir_curve_bootstrap_configs_insert_trg
before insert on "ores_refdata_ir_curve_bootstrap_configs_tbl"
for each row execute function ores_refdata_ir_curve_bootstrap_configs_insert_fn();

create or replace rule ores_refdata_ir_curve_bootstrap_configs_delete_rule as
on delete to "ores_refdata_ir_curve_bootstrap_configs_tbl" do instead (
    update "ores_refdata_ir_curve_bootstrap_configs_tbl"
    set valid_to = clock_timestamp()
    where tenant_id = OLD.tenant_id
      and id = OLD.id
      -- A tenant reads the shared rows of the system tenant, so OLD can be one.
      -- The rule runs with the owner's rights, which row-level security does
      -- not bind, so the rule states the own-tenant limit that the delete
      -- policy cannot enforce here.
      and tenant_id = ores_iam_current_tenant_id_fn()
      and valid_to = ores_utility_infinity_timestamp_fn();
);

-- =============================================================================
-- Row-level security: tenant isolation for IR Curve Bootstrap Config
-- Every session reads its own rows and the system tenant's rows; writes
-- stay the current tenant's.
-- =============================================================================
alter table ores_refdata_ir_curve_bootstrap_configs_tbl enable row level security;

drop policy if exists ir_curve_bootstrap_configs_tbl_tenant_isolation_policy
    on ores_refdata_ir_curve_bootstrap_configs_tbl;

create policy ir_curve_bootstrap_configs_tbl_tenant_isolation_policy
on ores_refdata_ir_curve_bootstrap_configs_tbl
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
drop policy if exists ir_curve_bootstrap_configs_tbl_shared_reference_read_policy
    on ores_refdata_ir_curve_bootstrap_configs_tbl;

create policy ir_curve_bootstrap_configs_tbl_shared_reference_read_policy
on ores_refdata_ir_curve_bootstrap_configs_tbl
for select using (
    tenant_id = ores_iam_current_tenant_id_fn()
    or tenant_id = ores_utility_system_tenant_id_fn()
);

-- Party isolation (RESTRICTIVE): ANDed with the permissive tenant
-- policy above, a session sees only rows whose party_id its visible
-- party set admits. The visible_party_ids-is-null passthrough applies
-- for sessions with no party restriction (tenant admins, service
-- contexts).
drop policy if exists ir_curve_bootstrap_configs_tbl_party_isolation_policy
    on ores_refdata_ir_curve_bootstrap_configs_tbl;

create policy ir_curve_bootstrap_configs_tbl_party_isolation_policy
on ores_refdata_ir_curve_bootstrap_configs_tbl
as restrictive
for all using (
    ores_iam_visible_party_ids_fn() is null
    or party_id = ANY(ores_iam_visible_party_ids_fn())
)
with check (
    ores_iam_visible_party_ids_fn() is null
    or party_id = ANY(ores_iam_visible_party_ids_fn())
);
