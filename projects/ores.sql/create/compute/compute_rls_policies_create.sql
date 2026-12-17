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

-- =============================================================================
-- Row-Level Security Policies for Compute Grid Tables
-- =============================================================================
-- Apps and app versions are system-owned global registries: readable by all
-- tenants, writable only by the current tenant (system admin writes them).
-- Hosts, batches, workunits, and results are strictly tenant-scoped.

-- -----------------------------------------------------------------------------
-- Platforms (global registry — the seeded rows belong to the system tenant and
-- every tenant reads them; a tenant writes only rows of its own tenant)
--
-- One policy per command, because a single `for all` policy uses one USING
-- clause for select, update and delete: a tenant could then delete a seeded
-- system row, or re-tenant it to itself. Reads see the system rows; every
-- write is confined to the tenant's own rows.
-- -----------------------------------------------------------------------------
alter table ores_compute_platforms_tbl enable row level security;

drop policy if exists platforms_read_policy
    on ores_compute_platforms_tbl;

create policy platforms_read_policy
on ores_compute_platforms_tbl
for select using (
    tenant_id = ores_iam_current_tenant_id_fn()
    or tenant_id = ores_utility_system_tenant_id_fn()
);

drop policy if exists platforms_insert_policy
    on ores_compute_platforms_tbl;

create policy platforms_insert_policy
on ores_compute_platforms_tbl
for insert with check (
    tenant_id = ores_iam_current_tenant_id_fn()
);

drop policy if exists platforms_update_policy
    on ores_compute_platforms_tbl;

create policy platforms_update_policy
on ores_compute_platforms_tbl
for update using (
    tenant_id = ores_iam_current_tenant_id_fn()
)
with check (
    tenant_id = ores_iam_current_tenant_id_fn()
);

drop policy if exists platforms_delete_policy
    on ores_compute_platforms_tbl;

create policy platforms_delete_policy
on ores_compute_platforms_tbl
for delete using (
    tenant_id = ores_iam_current_tenant_id_fn()
);

-- -----------------------------------------------------------------------------
-- App Version Platforms (tenant-scoped junction table)
-- -----------------------------------------------------------------------------
alter table ores_compute_app_version_platforms_tbl enable row level security;

drop policy if exists app_version_platforms_tenant_isolation_policy
    on ores_compute_app_version_platforms_tbl;

create policy app_version_platforms_tenant_isolation_policy
on ores_compute_app_version_platforms_tbl
for all using (
    tenant_id = ores_iam_current_tenant_id_fn()
    or tenant_id = ores_utility_system_tenant_id_fn()  -- system app version platforms visible to all
)
with check (
    tenant_id = ores_iam_current_tenant_id_fn()
);

-- -----------------------------------------------------------------------------
-- Apps (global registry — system tenant records visible to all tenants)
-- -----------------------------------------------------------------------------
alter table ores_compute_apps_tbl enable row level security;

drop policy if exists apps_tenant_isolation_policy
    on ores_compute_apps_tbl;

create policy apps_tenant_isolation_policy
on ores_compute_apps_tbl
for all using (
    tenant_id = ores_iam_current_tenant_id_fn()
    or tenant_id = ores_utility_system_tenant_id_fn()  -- system apps visible to all
)
with check (
    tenant_id = ores_iam_current_tenant_id_fn()
);

-- -----------------------------------------------------------------------------
-- App Versions (global registry — system tenant records visible to all tenants)
-- -----------------------------------------------------------------------------
alter table ores_compute_app_versions_tbl enable row level security;

drop policy if exists app_versions_tenant_isolation_policy
    on ores_compute_app_versions_tbl;

create policy app_versions_tenant_isolation_policy
on ores_compute_app_versions_tbl
for all using (
    tenant_id = ores_iam_current_tenant_id_fn()
    or tenant_id = ores_utility_system_tenant_id_fn()  -- system app versions visible to all
)
with check (
    tenant_id = ores_iam_current_tenant_id_fn()
);

-- -----------------------------------------------------------------------------
-- App Version Expected Changes (the platform states those of its own versions)
-- -----------------------------------------------------------------------------
-- A tenant reads the platform's expected changes beside its own, and writes only
-- its own, as it reads the platform's app versions.
alter table ores_compute_app_version_expected_changes_tbl enable row level security;

drop policy if exists app_version_expected_changes_tenant_isolation_policy
    on ores_compute_app_version_expected_changes_tbl;

create policy app_version_expected_changes_tenant_isolation_policy
on ores_compute_app_version_expected_changes_tbl
for all using (
    tenant_id = ores_iam_current_tenant_id_fn()
    or tenant_id = ores_utility_system_tenant_id_fn()
)
with check (
    tenant_id = ores_iam_current_tenant_id_fn()
);

-- -----------------------------------------------------------------------------
-- App Defaults (the system tenant's rows are the platform defaults)
-- -----------------------------------------------------------------------------
-- A tenant reads its own defaults and the platform's, and writes only its own,
-- so a tenant may move off a platform default without touching it.
alter table ores_compute_app_defaults_tbl enable row level security;

drop policy if exists app_defaults_tenant_isolation_policy
    on ores_compute_app_defaults_tbl;

create policy app_defaults_tenant_isolation_policy
on ores_compute_app_defaults_tbl
for all using (
    tenant_id = ores_iam_current_tenant_id_fn()
    or tenant_id = ores_utility_system_tenant_id_fn()
)
with check (
    tenant_id = ores_iam_current_tenant_id_fn()
);

-- -----------------------------------------------------------------------------
-- Hosts
-- -----------------------------------------------------------------------------
-- The machines are the installation's and carry the system tenant, so the
-- operator's own session reads them and no tenant does. Entry E3 of the
-- exceptions register states what a tenant may read of the grid.
alter table ores_compute_hosts_tbl enable row level security;

drop policy if exists hosts_tenant_isolation_policy
    on ores_compute_hosts_tbl;

create policy hosts_tenant_isolation_policy
on ores_compute_hosts_tbl
for all using (
    tenant_id = ores_iam_current_tenant_id_fn()
)
with check (
    tenant_id = ores_iam_current_tenant_id_fn()
);

-- -----------------------------------------------------------------------------
-- Batches
-- -----------------------------------------------------------------------------
alter table ores_compute_batches_tbl enable row level security;

drop policy if exists batches_tenant_isolation_policy
    on ores_compute_batches_tbl;

create policy batches_tenant_isolation_policy
on ores_compute_batches_tbl
for all using (
    tenant_id = ores_iam_current_tenant_id_fn()
)
with check (
    tenant_id = ores_iam_current_tenant_id_fn()
);

-- -----------------------------------------------------------------------------
-- Batch Dependencies
-- -----------------------------------------------------------------------------
alter table ores_compute_batch_dependencies_tbl enable row level security;

drop policy if exists batch_dependencies_tenant_isolation_policy
    on ores_compute_batch_dependencies_tbl;

create policy batch_dependencies_tenant_isolation_policy
on ores_compute_batch_dependencies_tbl
for all using (
    tenant_id = ores_iam_current_tenant_id_fn()
)
with check (
    tenant_id = ores_iam_current_tenant_id_fn()
);

-- -----------------------------------------------------------------------------
-- Workunits
-- -----------------------------------------------------------------------------
alter table ores_compute_workunits_tbl enable row level security;

drop policy if exists workunits_tenant_isolation_policy
    on ores_compute_workunits_tbl;

create policy workunits_tenant_isolation_policy
on ores_compute_workunits_tbl
for all using (
    tenant_id = ores_iam_current_tenant_id_fn()
)
with check (
    tenant_id = ores_iam_current_tenant_id_fn()
);

-- -----------------------------------------------------------------------------
-- Results
-- -----------------------------------------------------------------------------
alter table ores_compute_results_tbl enable row level security;

drop policy if exists results_tenant_isolation_policy
    on ores_compute_results_tbl;

create policy results_tenant_isolation_policy
on ores_compute_results_tbl
for all using (
    tenant_id = ores_iam_current_tenant_id_fn()
)
with check (
    tenant_id = ores_iam_current_tenant_id_fn()
);

-- -----------------------------------------------------------------------------
-- Party isolation for the submitted work
-- A batch records the party that submitted it, and its workunits and results
-- copy that party. A session that acts for parties sees only their rows. A
-- session that acts for no party (visible_party_ids is NULL) passes through, as
-- do the services that set only a tenant. Rows from before the party scope
-- carry no party and stay visible within the tenant.
-- -----------------------------------------------------------------------------

-- A session that acts in the tenant's system party administers the tenant, so it sees
-- the work of every party of the tenant. Every other party sees its own work and the
-- parties below it. This is a rule inside one tenant and reads no other tenant's work.
-- The call is wrapped in a select in each policy, so it runs once for a query and not
-- once for a row.
create or replace function ores_compute_session_is_system_party_fn()
returns boolean as $$
    select ores_iam_current_party_id_fn() is not null
       and ores_iam_current_party_id_fn() = ores_iam_system_party_id_fn();
$$ language sql stable;

drop policy if exists batches_party_isolation_policy
    on ores_compute_batches_tbl;

create policy batches_party_isolation_policy
on ores_compute_batches_tbl
as restrictive
for select using (
    ores_iam_visible_party_ids_fn() is null
    or party_id is null
    or party_id = any(ores_iam_visible_party_ids_fn())
    or (select ores_compute_session_is_system_party_fn())
);

drop policy if exists workunits_party_isolation_policy
    on ores_compute_workunits_tbl;

create policy workunits_party_isolation_policy
on ores_compute_workunits_tbl
as restrictive
for select using (
    ores_iam_visible_party_ids_fn() is null
    or party_id is null
    or party_id = any(ores_iam_visible_party_ids_fn())
    or (select ores_compute_session_is_system_party_fn())
);

drop policy if exists results_party_isolation_policy
    on ores_compute_results_tbl;

create policy results_party_isolation_policy
on ores_compute_results_tbl
as restrictive
for select using (
    ores_iam_visible_party_ids_fn() is null
    or party_id is null
    or party_id = any(ores_iam_visible_party_ids_fn())
    or (select ores_compute_session_is_system_party_fn())
);

-- A grid sample row counts one party's work, or the work with no party. A session
-- that acts for parties reads their rows and the rows with no party, so the fleet
-- row and the rows of other tenants' shared fleet stay visible to it. A session in
-- the tenant's system party reads the rows of every party of the tenant.
drop policy if exists grid_samples_party_isolation_policy
    on ores_compute_grid_samples_tbl;

create policy grid_samples_party_isolation_policy
on ores_compute_grid_samples_tbl
as restrictive
for select using (
    ores_iam_visible_party_ids_fn() is null
    or party_id is null
    or party_id = any(ores_iam_visible_party_ids_fn())
    or (select ores_compute_session_is_system_party_fn())
);

-- -----------------------------------------------------------------------------
-- Removed: the system tenant's read of every tenant's work
-- An earlier version let a system-tenant session read every tenant's batches,
-- workunits and results. A cross-tenant aggregate is a tenant's data and is read
-- by entering the tenant, so the policies were withdrawn. The drops stay so a
-- database that was provisioned with them loses them on the next run.
-- -----------------------------------------------------------------------------

drop policy if exists batches_system_read_policy
    on ores_compute_batches_tbl;

drop policy if exists workunits_system_read_policy
    on ores_compute_workunits_tbl;

drop policy if exists results_system_read_policy
    on ores_compute_results_tbl;
