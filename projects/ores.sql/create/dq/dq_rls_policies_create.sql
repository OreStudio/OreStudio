/* -*- sql-product: postgres; tab-width: 4; indent-tabs-mode: nil -*-
 *
 * Copyright (C) 2025 Marco Craveiro <marco.craveiro@gmail.com>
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

-- =============================================================================
-- Row-Level Security Policies for Data Quality Governance Tables
-- =============================================================================
-- DQ governance data (catalogs, datasets, methodologies, etc.) uses a shared
-- data pattern where system tenant data is readable by all tenants.
--
-- Pattern:
-- - SELECT: Own tenant data OR system tenant data (shared reference data)
-- - INSERT/UPDATE/DELETE: Own tenant data only

-- -----------------------------------------------------------------------------
-- Catalogs
-- -----------------------------------------------------------------------------
alter table ores_dq_catalogs_tbl enable row level security;

drop policy if exists catalogs_read_policy
    on ores_dq_catalogs_tbl;

create policy catalogs_read_policy on ores_dq_catalogs_tbl
for select using (
    tenant_id = ores_iam_current_tenant_id_fn()
    or tenant_id = ores_utility_system_tenant_id_fn()
);

drop policy if exists catalogs_modification_policy
    on ores_dq_catalogs_tbl;

create policy catalogs_modification_policy on ores_dq_catalogs_tbl
for all
using (tenant_id = ores_iam_current_tenant_id_fn())
with check (tenant_id = ores_iam_current_tenant_id_fn());

-- -----------------------------------------------------------------------------
-- Datasets
-- -----------------------------------------------------------------------------
alter table ores_dq_datasets_tbl enable row level security;

drop policy if exists datasets_read_policy
    on ores_dq_datasets_tbl;

create policy datasets_read_policy on ores_dq_datasets_tbl
for select using (
    tenant_id = ores_iam_current_tenant_id_fn()
    or tenant_id = ores_utility_system_tenant_id_fn()
);

drop policy if exists datasets_modification_policy
    on ores_dq_datasets_tbl;

create policy datasets_modification_policy on ores_dq_datasets_tbl
for all
using (tenant_id = ores_iam_current_tenant_id_fn())
with check (tenant_id = ores_iam_current_tenant_id_fn());

-- -----------------------------------------------------------------------------
-- Methodologies
-- -----------------------------------------------------------------------------
alter table ores_dq_methodologies_tbl enable row level security;

-- A tenant reads the system tenant's rows rather than holding a copy, so the
-- read admits both and a write still stays in the caller's own tenant.
drop policy if exists methodologies_read_policy
    on ores_dq_methodologies_tbl;

create policy methodologies_read_policy on ores_dq_methodologies_tbl
for select using (
    tenant_id = ores_iam_current_tenant_id_fn()
    or tenant_id = ores_utility_system_tenant_id_fn()
);

drop policy if exists methodologies_modification_policy
    on ores_dq_methodologies_tbl;

create policy methodologies_modification_policy on ores_dq_methodologies_tbl
for all
using (tenant_id = ores_iam_current_tenant_id_fn())
with check (tenant_id = ores_iam_current_tenant_id_fn());

-- -----------------------------------------------------------------------------
-- Subject Areas
-- -----------------------------------------------------------------------------
alter table ores_dq_subject_areas_tbl enable row level security;

-- A tenant reads the system tenant's rows rather than holding a copy, so the
-- read admits both and a write still stays in the caller's own tenant.
drop policy if exists subject_areas_read_policy
    on ores_dq_subject_areas_tbl;

create policy subject_areas_read_policy on ores_dq_subject_areas_tbl
for select using (
    tenant_id = ores_iam_current_tenant_id_fn()
    or tenant_id = ores_utility_system_tenant_id_fn()
);

drop policy if exists subject_areas_modification_policy
    on ores_dq_subject_areas_tbl;

create policy subject_areas_modification_policy on ores_dq_subject_areas_tbl
for all
using (tenant_id = ores_iam_current_tenant_id_fn())
with check (tenant_id = ores_iam_current_tenant_id_fn());

-- -----------------------------------------------------------------------------
-- Data Domains
-- -----------------------------------------------------------------------------
alter table ores_dq_data_domains_tbl enable row level security;

-- A tenant reads the system tenant's rows rather than holding a copy, so the
-- read admits both and a write still stays in the caller's own tenant.
drop policy if exists data_domains_read_policy
    on ores_dq_data_domains_tbl;

create policy data_domains_read_policy on ores_dq_data_domains_tbl
for select using (
    tenant_id = ores_iam_current_tenant_id_fn()
    or tenant_id = ores_utility_system_tenant_id_fn()
);

drop policy if exists data_domains_modification_policy
    on ores_dq_data_domains_tbl;

create policy data_domains_modification_policy on ores_dq_data_domains_tbl
for all
using (tenant_id = ores_iam_current_tenant_id_fn())
with check (tenant_id = ores_iam_current_tenant_id_fn());

-- -----------------------------------------------------------------------------
-- Coding Schemes
-- -----------------------------------------------------------------------------
alter table ores_dq_coding_schemes_tbl enable row level security;

-- A tenant reads the system tenant's rows rather than holding a copy, so the
-- read admits both and a write still stays in the caller's own tenant.
drop policy if exists coding_schemes_read_policy
    on ores_dq_coding_schemes_tbl;

create policy coding_schemes_read_policy on ores_dq_coding_schemes_tbl
for select using (
    tenant_id = ores_iam_current_tenant_id_fn()
    or tenant_id = ores_utility_system_tenant_id_fn()
);

drop policy if exists coding_schemes_modification_policy
    on ores_dq_coding_schemes_tbl;

create policy coding_schemes_modification_policy on ores_dq_coding_schemes_tbl
for all
using (tenant_id = ores_iam_current_tenant_id_fn())
with check (tenant_id = ores_iam_current_tenant_id_fn());

-- -----------------------------------------------------------------------------
-- Coding Scheme Authority Types
-- -----------------------------------------------------------------------------
alter table ores_dq_coding_scheme_authority_types_tbl enable row level security;

-- A tenant reads the system tenant's rows rather than holding a copy, so the
-- read admits both and a write still stays in the caller's own tenant.
drop policy if exists coding_scheme_authority_types_read_policy
    on ores_dq_coding_scheme_authority_types_tbl;

create policy coding_scheme_authority_types_read_policy on ores_dq_coding_scheme_authority_types_tbl
for select using (
    tenant_id = ores_iam_current_tenant_id_fn()
    or tenant_id = ores_utility_system_tenant_id_fn()
);

drop policy if exists coding_scheme_authority_types_modification_policy
    on ores_dq_coding_scheme_authority_types_tbl;

create policy coding_scheme_authority_types_modification_policy on ores_dq_coding_scheme_authority_types_tbl
for all
using (tenant_id = ores_iam_current_tenant_id_fn())
with check (tenant_id = ores_iam_current_tenant_id_fn());

-- -----------------------------------------------------------------------------
-- Change Reason Categories
-- -----------------------------------------------------------------------------
alter table ores_dq_change_reason_categories_tbl enable row level security;

-- A tenant reads the system tenant's rows rather than holding a copy, so the
-- read admits both and a write still stays in the caller's own tenant.
drop policy if exists change_reason_categories_read_policy
    on ores_dq_change_reason_categories_tbl;

create policy change_reason_categories_read_policy on ores_dq_change_reason_categories_tbl
for select using (
    tenant_id = ores_iam_current_tenant_id_fn()
    or tenant_id = ores_utility_system_tenant_id_fn()
);

drop policy if exists change_reason_categories_modification_policy
    on ores_dq_change_reason_categories_tbl;

create policy change_reason_categories_modification_policy on ores_dq_change_reason_categories_tbl
for all
using (tenant_id = ores_iam_current_tenant_id_fn())
with check (tenant_id = ores_iam_current_tenant_id_fn());

-- -----------------------------------------------------------------------------
-- Change Reasons
-- -----------------------------------------------------------------------------
alter table ores_dq_change_reasons_tbl enable row level security;

-- A tenant reads the system tenant's rows rather than holding a copy, so the
-- read admits both and a write still stays in the caller's own tenant.
drop policy if exists change_reasons_read_policy
    on ores_dq_change_reasons_tbl;

create policy change_reasons_read_policy on ores_dq_change_reasons_tbl
for select using (
    tenant_id = ores_iam_current_tenant_id_fn()
    or tenant_id = ores_utility_system_tenant_id_fn()
);

drop policy if exists change_reasons_modification_policy
    on ores_dq_change_reasons_tbl;

create policy change_reasons_modification_policy on ores_dq_change_reasons_tbl
for all
using (tenant_id = ores_iam_current_tenant_id_fn())
with check (tenant_id = ores_iam_current_tenant_id_fn());

-- -----------------------------------------------------------------------------
-- Origin Dimensions
-- -----------------------------------------------------------------------------
alter table ores_dq_origin_dimensions_tbl enable row level security;

-- A tenant reads the system tenant's rows rather than holding a copy, so the
-- read admits both and a write still stays in the caller's own tenant.
drop policy if exists origin_dimensions_read_policy
    on ores_dq_origin_dimensions_tbl;

create policy origin_dimensions_read_policy on ores_dq_origin_dimensions_tbl
for select using (
    tenant_id = ores_iam_current_tenant_id_fn()
    or tenant_id = ores_utility_system_tenant_id_fn()
);

drop policy if exists origin_dimensions_modification_policy
    on ores_dq_origin_dimensions_tbl;

create policy origin_dimensions_modification_policy on ores_dq_origin_dimensions_tbl
for all
using (tenant_id = ores_iam_current_tenant_id_fn())
with check (tenant_id = ores_iam_current_tenant_id_fn());

-- -----------------------------------------------------------------------------
-- Nature Dimensions
-- -----------------------------------------------------------------------------
alter table ores_dq_nature_dimensions_tbl enable row level security;

-- A tenant reads the system tenant's rows rather than holding a copy, so the
-- read admits both and a write still stays in the caller's own tenant.
drop policy if exists nature_dimensions_read_policy
    on ores_dq_nature_dimensions_tbl;

create policy nature_dimensions_read_policy on ores_dq_nature_dimensions_tbl
for select using (
    tenant_id = ores_iam_current_tenant_id_fn()
    or tenant_id = ores_utility_system_tenant_id_fn()
);

drop policy if exists nature_dimensions_modification_policy
    on ores_dq_nature_dimensions_tbl;

create policy nature_dimensions_modification_policy on ores_dq_nature_dimensions_tbl
for all
using (tenant_id = ores_iam_current_tenant_id_fn())
with check (tenant_id = ores_iam_current_tenant_id_fn());

-- -----------------------------------------------------------------------------
-- Treatment Dimensions
-- -----------------------------------------------------------------------------
alter table ores_dq_treatment_dimensions_tbl enable row level security;

-- A tenant reads the system tenant's rows rather than holding a copy, so the
-- read admits both and a write still stays in the caller's own tenant.
drop policy if exists treatment_dimensions_read_policy
    on ores_dq_treatment_dimensions_tbl;

create policy treatment_dimensions_read_policy on ores_dq_treatment_dimensions_tbl
for select using (
    tenant_id = ores_iam_current_tenant_id_fn()
    or tenant_id = ores_utility_system_tenant_id_fn()
);

drop policy if exists treatment_dimensions_modification_policy
    on ores_dq_treatment_dimensions_tbl;

create policy treatment_dimensions_modification_policy on ores_dq_treatment_dimensions_tbl
for all
using (tenant_id = ores_iam_current_tenant_id_fn())
with check (tenant_id = ores_iam_current_tenant_id_fn());

-- -----------------------------------------------------------------------------
-- Dataset Dependencies
-- -----------------------------------------------------------------------------
alter table ores_dq_dataset_dependencies_tbl enable row level security;

drop policy if exists dataset_dependencies_read_policy
    on ores_dq_dataset_dependencies_tbl;

create policy dataset_dependencies_read_policy on ores_dq_dataset_dependencies_tbl
for select using (
    tenant_id = ores_iam_current_tenant_id_fn()
    or tenant_id = ores_utility_system_tenant_id_fn()
);

drop policy if exists dataset_dependencies_modification_policy
    on ores_dq_dataset_dependencies_tbl;

create policy dataset_dependencies_modification_policy on ores_dq_dataset_dependencies_tbl
for all
using (tenant_id = ores_iam_current_tenant_id_fn())
with check (tenant_id = ores_iam_current_tenant_id_fn());

-- -----------------------------------------------------------------------------
-- Artefact Types
-- -----------------------------------------------------------------------------
-- No RLS existed for this table at all until the shared-reference policy was
-- added: every tenant's rows (and every ephemeral ctest tenant's rows) were
-- visible to every session.
alter table ores_dq_artefact_types_tbl enable row level security;

drop policy if exists artefact_types_read_policy
    on ores_dq_artefact_types_tbl;

create policy artefact_types_read_policy on ores_dq_artefact_types_tbl
for select using (
    tenant_id = ores_iam_current_tenant_id_fn()
    or tenant_id = ores_utility_system_tenant_id_fn()
);

drop policy if exists artefact_types_modification_policy
    on ores_dq_artefact_types_tbl;

create policy artefact_types_modification_policy on ores_dq_artefact_types_tbl
for all
using (tenant_id = ores_iam_current_tenant_id_fn())
with check (tenant_id = ores_iam_current_tenant_id_fn());

-- -----------------------------------------------------------------------------
-- Dataset Bundles
-- -----------------------------------------------------------------------------
alter table ores_dq_dataset_bundles_tbl enable row level security;

-- A tenant reads the system tenant's bundles rather than holding a copy. The
-- copy was worse than redundant: an edit through the Qt UI could only ever
-- close the tenant's own row and never the original, so the two diverged.
drop policy if exists dataset_bundles_read_policy
    on ores_dq_dataset_bundles_tbl;

create policy dataset_bundles_read_policy on ores_dq_dataset_bundles_tbl
for select using (
    tenant_id = ores_iam_current_tenant_id_fn()
    or tenant_id = ores_utility_system_tenant_id_fn()
);

drop policy if exists dataset_bundles_modification_policy
    on ores_dq_dataset_bundles_tbl;

create policy dataset_bundles_modification_policy on ores_dq_dataset_bundles_tbl
for all
using (tenant_id = ores_iam_current_tenant_id_fn())
with check (tenant_id = ores_iam_current_tenant_id_fn());

-- -----------------------------------------------------------------------------
-- Dataset Bundle Members
-- -----------------------------------------------------------------------------
alter table ores_dq_dataset_bundle_members_tbl enable row level security;

drop policy if exists dataset_bundle_members_read_policy
    on ores_dq_dataset_bundle_members_tbl;

create policy dataset_bundle_members_read_policy on ores_dq_dataset_bundle_members_tbl
for select using (
    tenant_id = ores_iam_current_tenant_id_fn()
    or tenant_id = ores_utility_system_tenant_id_fn()
);

drop policy if exists dataset_bundle_members_modification_policy
    on ores_dq_dataset_bundle_members_tbl;

create policy dataset_bundle_members_modification_policy on ores_dq_dataset_bundle_members_tbl
for all
using (tenant_id = ores_iam_current_tenant_id_fn())
with check (tenant_id = ores_iam_current_tenant_id_fn());

-- -----------------------------------------------------------------------------
-- Badge Severities
-- A tenant-level row: the tenant's badges are its own, published into it by the
-- tenant bootstrap and then the tenant's to change. The read stays in the
-- caller's tenant, so no tenant reads another's badges.
-- -----------------------------------------------------------------------------
alter table ores_dq_badge_severities_tbl enable row level security;

drop policy if exists badge_severities_read_policy
    on ores_dq_badge_severities_tbl;

create policy badge_severities_read_policy on ores_dq_badge_severities_tbl
for select using (
    tenant_id = ores_iam_current_tenant_id_fn()
);

drop policy if exists badge_severities_modification_policy
    on ores_dq_badge_severities_tbl;

create policy badge_severities_modification_policy on ores_dq_badge_severities_tbl
for all
using (tenant_id = ores_iam_current_tenant_id_fn())
with check (tenant_id = ores_iam_current_tenant_id_fn());

-- -----------------------------------------------------------------------------
-- Badge Definitions
-- A tenant-level row, like the severities: published into the tenant by the
-- tenant bootstrap and read in the caller's tenant alone.
-- -----------------------------------------------------------------------------
alter table ores_dq_badge_definitions_tbl enable row level security;

drop policy if exists badge_definitions_read_policy
    on ores_dq_badge_definitions_tbl;

create policy badge_definitions_read_policy on ores_dq_badge_definitions_tbl
for select using (
    tenant_id = ores_iam_current_tenant_id_fn()
);

drop policy if exists badge_definitions_modification_policy
    on ores_dq_badge_definitions_tbl;

create policy badge_definitions_modification_policy on ores_dq_badge_definitions_tbl
for all
using (tenant_id = ores_iam_current_tenant_id_fn())
with check (tenant_id = ores_iam_current_tenant_id_fn());

-- -----------------------------------------------------------------------------
-- Badge Mappings
-- System-owned global registry: seeded by the system tenant and readable by
-- all tenants. Tenants may define their own mappings but cannot modify the
-- system set.
-- -----------------------------------------------------------------------------
alter table ores_dq_badge_mappings_tbl enable row level security;

drop policy if exists badge_mappings_read_policy
    on ores_dq_badge_mappings_tbl;

create policy badge_mappings_read_policy on ores_dq_badge_mappings_tbl
for select using (
    tenant_id = ores_iam_current_tenant_id_fn()
    or tenant_id = ores_utility_system_tenant_id_fn()
);

drop policy if exists badge_mappings_modification_policy
    on ores_dq_badge_mappings_tbl;

create policy badge_mappings_modification_policy on ores_dq_badge_mappings_tbl
for all
using (tenant_id = ores_iam_current_tenant_id_fn())
with check (tenant_id = ores_iam_current_tenant_id_fn());

-- -----------------------------------------------------------------------------
-- Licences
-- The licences the platform's published values come under are installation
-- data: the system tenant owns the rows and every tenant reads them, so a
-- tenant's own rows stay its own and the catalogue stays readable.
-- -----------------------------------------------------------------------------
alter table ores_dq_licences_tbl enable row level security;

drop policy if exists licences_read_policy
    on ores_dq_licences_tbl;

create policy licences_read_policy on ores_dq_licences_tbl
for select using (
    tenant_id = ores_iam_current_tenant_id_fn()
    or tenant_id = ores_utility_system_tenant_id_fn()
);

drop policy if exists licences_modification_policy
    on ores_dq_licences_tbl;

create policy licences_modification_policy on ores_dq_licences_tbl
for all
using (tenant_id = ores_iam_current_tenant_id_fn())
with check (tenant_id = ores_iam_current_tenant_id_fn());

-- -----------------------------------------------------------------------------
-- Dataset Licences
-- -----------------------------------------------------------------------------
alter table ores_dq_dataset_licences_tbl enable row level security;

drop policy if exists dataset_licences_read_policy
    on ores_dq_dataset_licences_tbl;

create policy dataset_licences_read_policy on ores_dq_dataset_licences_tbl
for select using (
    tenant_id = ores_iam_current_tenant_id_fn()
    or tenant_id = ores_utility_system_tenant_id_fn()
);

drop policy if exists dataset_licences_modification_policy
    on ores_dq_dataset_licences_tbl;

create policy dataset_licences_modification_policy on ores_dq_dataset_licences_tbl
for all
using (tenant_id = ores_iam_current_tenant_id_fn())
with check (tenant_id = ores_iam_current_tenant_id_fn());

\ir ./dq_fsm_rls_policies_create.sql
