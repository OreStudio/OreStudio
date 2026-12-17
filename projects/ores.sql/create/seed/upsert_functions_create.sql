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

/**
 * Upsert Functions
 *
 * Helper functions for populating the database with reference data in an
 * idempotent manner. Each function checks if a record already exists before
 * inserting, making scripts safe to re-run.
 *
 * Functions are organized by domain:
 * - Data Quality: Datasets, dimensions, catalogs, coding schemes
 * - IAM: Roles, permissions, role-permission assignments
 * - Variability: System settings
 *
 * Naming convention: ores_{component}_{entities}_{action}_fn
 * Examples:
 *   - ores_dq_catalogs_upsert_fn
 *   - ores_iam_permissions_upsert_fn
 *   - ores_iam_role_permissions_assign_fn
 *
 * All functions follow the pattern:
 * 1. Check if record exists (using natural key + valid_to check for temporal tables)
 * 2. If not exists, insert with standard audit columns (modified_by, change_reason_code, etc.)
 */

-- =============================================================================
-- Validation Helpers
-- =============================================================================

/**
 * Validates that a text value is not null or empty (after trimming whitespace).
 * Raises an exception if validation fails.
 *
 * Validation can be disabled at runtime by setting the session variable
 * ores.skip_validation to 'on' (e.g., via recreate_database.sh -n flag).
 *
 * @param p_value The value to validate
 * @param p_field_name Descriptive name of the field (used in error message)
 */
create or replace function ores_seed_validate_not_empty_fn(
    p_value text,
    p_field_name text
) returns void as $$
begin
    -- Check if validation is disabled via session variable
    if current_setting('ores.skip_validation', true) = 'on' then
        return;
    end if;

    if p_value is null or trim(p_value) = '' then
        raise exception '% cannot be empty', p_field_name;
    end if;
end;
$$ language plpgsql;

-- =============================================================================
-- Data Quality: Data Domains
-- =============================================================================

/**
 * Upsert a data domain (e.g., Reference Data, Trade Data, Market Data).
 */
-- compass:except(entity_writes/sql_writer) expires=2027-05-18 approver=marco reason=predates the check
create or replace function ores_dq_data_domains_upsert_fn(
    p_tenant_id uuid,
    p_name text,
    p_description text
) returns void as $$
begin
    perform ores_seed_validate_not_empty_fn(p_name, 'Data domain name');

    -- A create that collides with a live row is refused by the store, so a
    -- seed asks first and leaves an existing row exactly as it is.
    if exists (
        select 1 from ores_dq_data_domains_tbl
        where tenant_id in (p_tenant_id, ores_utility_system_tenant_id_fn())
          and name = p_name
          and valid_to = ores_utility_infinity_timestamp_fn()
    ) then
        raise debug 'Data quality data domain already exists: %', p_name;
        return;
    end if;

    insert into ores_dq_data_domains_tbl (
        tenant_id, name, version, description,
        modified_by, performed_by, change_reason_code, change_commentary, valid_from, valid_to
    )
    values (
        p_tenant_id, p_name, 0, p_description,
        current_user, current_user, 'system.new_record', 'System seed data - data quality data domain',
        current_timestamp, ores_utility_infinity_timestamp_fn()
    );

    raise debug 'Created data quality data domain: %', p_name;
end;
$$ language plpgsql;

-- =============================================================================
-- Data Quality: Subject Areas
-- =============================================================================

/**
 * Upsert a subject area within a data domain.
 */
-- compass:except(entity_writes/sql_writer) expires=2027-05-18 approver=marco reason=predates the check
create or replace function ores_dq_subject_areas_upsert_fn(
    p_tenant_id uuid,
    p_domain_name text,
    p_name text,
    p_description text
) returns void as $$
begin
    perform ores_seed_validate_not_empty_fn(p_name, 'Subject area name');
    perform ores_seed_validate_not_empty_fn(p_domain_name, 'Domain name');

    -- A create that collides with a live row is refused by the store, so a
    -- seed asks first and leaves an existing row exactly as it is.
    if exists (
        select 1 from ores_dq_subject_areas_tbl
        where tenant_id in (p_tenant_id, ores_utility_system_tenant_id_fn())
          and name = p_name
          and domain_name = p_domain_name
          and valid_to = ores_utility_infinity_timestamp_fn()
    ) then
        raise debug 'Data quality subject area already exists: % in domain %', p_name, p_domain_name;
        return;
    end if;

    insert into ores_dq_subject_areas_tbl (
        tenant_id, name, version, domain_name, description,
        modified_by, performed_by, change_reason_code, change_commentary, valid_from, valid_to
    )
    values (
        p_tenant_id, p_name, 0, p_domain_name, p_description,
        current_user, current_user, 'system.new_record', 'System seed data - data quality subject area',
        current_timestamp, ores_utility_infinity_timestamp_fn()
    );

    raise debug 'Created data quality subject area: % in domain %', p_name, p_domain_name;
end;
$$ language plpgsql;

-- =============================================================================
-- Data Quality: Catalogs
-- =============================================================================

/**
 * Upsert a data quality catalog (grouping of related datasets).
 */
-- compass:except(entity_writes/sql_writer) expires=2027-05-18 approver=marco reason=predates the check
create or replace function ores_dq_catalogs_upsert_fn(
    p_tenant_id uuid,
    p_name text,
    p_description text,
    p_owner text default null
) returns void as $$
begin
    perform ores_seed_validate_not_empty_fn(p_name, 'Catalog name');

    -- The insert trigger owns the version column and refuses a create that
    -- collides with a live row. It runs before the conflict arbiter, so an
    -- ON CONFLICT clause cannot make a duplicate create a no-op; the check
    -- this file's header documents is what does.
    if exists (
        select 1 from ores_dq_catalogs_tbl
        where tenant_id in (p_tenant_id, ores_utility_system_tenant_id_fn())
          and name = p_name
          and valid_to = ores_utility_infinity_timestamp_fn()
    ) then
        raise debug 'Data quality catalog already exists: %', p_name;
        return;
    end if;

    insert into ores_dq_catalogs_tbl (
        tenant_id, name, version, description, owner,
        modified_by, performed_by, change_reason_code, change_commentary, valid_from, valid_to
    )
    values (
        p_tenant_id, p_name, 0, p_description, p_owner,
        current_user, current_user, 'system.new_record', 'System seed data - data quality catalog',
        current_timestamp, ores_utility_infinity_timestamp_fn()
    );

    raise debug 'Created data quality catalog: %', p_name;
end;
$$ language plpgsql;

/**
 * Upsert a dataset dependency (declares load order between datasets).
 */
-- compass:except(entity_writes/sql_writer) expires=2027-05-18 approver=marco reason=predates the check
create or replace function ores_dq_dataset_dependencies_upsert_fn(
    p_tenant_id uuid,
    p_dataset_code text,
    p_dependency_code text,
    p_role text
) returns void as $$
begin
    perform ores_seed_validate_not_empty_fn(p_dataset_code, 'Dataset code');
    perform ores_seed_validate_not_empty_fn(p_dependency_code, 'Dependency code');
    perform ores_seed_validate_not_empty_fn(p_role, 'Role');

    insert into ores_dq_dataset_dependencies_tbl (
        tenant_id, dataset_code, dependency_code, role,
        modified_by, change_reason_code, change_commentary,
        valid_from, valid_to
    )
    values (
        p_tenant_id, p_dataset_code, p_dependency_code, p_role,
        current_user, 'system.new_record', 'System seed data - dataset dependency',
        current_timestamp, ores_utility_infinity_timestamp_fn()
    )
    on conflict (tenant_id, dataset_code, dependency_code)
        where valid_to = ores_utility_infinity_timestamp_fn() do nothing;

    if found then
        raise debug 'Created dataset dependency: % depends on % (role: %)', p_dataset_code, p_dependency_code, p_role;
    else
        raise debug 'Dataset dependency already exists: % depends on %', p_dataset_code, p_dependency_code;
    end if;
end;
$$ language plpgsql;

-- =============================================================================
-- Data Quality: Dimensions (Origin, Nature, Treatment)
-- =============================================================================

/**
 * Upsert an origin dimension (Primary, Derived).
 */
-- compass:except(entity_writes/sql_writer) expires=2027-05-18 approver=marco reason=predates the check
create or replace function ores_dq_origin_dimensions_upsert_fn(
    p_tenant_id uuid,
    p_code text,
    p_name text,
    p_description text
) returns void as $$
begin
    perform ores_seed_validate_not_empty_fn(p_code, 'Origin dimension code');

    -- A create that collides with a live row is refused by the store, so a
    -- seed asks first and leaves an existing row exactly as it is.
    if exists (
        select 1 from ores_dq_origin_dimensions_tbl
        where tenant_id in (p_tenant_id, ores_utility_system_tenant_id_fn())
          and code = p_code
          and valid_to = ores_utility_infinity_timestamp_fn()
    ) then
        raise debug 'Data quality origin already exists: %', p_code;
        return;
    end if;

    insert into ores_dq_origin_dimensions_tbl (
        tenant_id, code, version, name, description,
        modified_by, performed_by, change_reason_code, change_commentary, valid_from, valid_to
    )
    values (
        p_tenant_id, p_code, 0, p_name, p_description,
        current_user, current_user, 'system.new_record', 'System seed data - data quality origin dimension',
        current_timestamp, ores_utility_infinity_timestamp_fn()
    );

    raise debug 'Created data quality origin: %', p_code;
end;
$$ language plpgsql;

/**
 * Upsert a nature dimension (Actual, Synthetic, Mock).
 */
-- compass:except(entity_writes/sql_writer) expires=2027-05-18 approver=marco reason=predates the check
create or replace function ores_dq_nature_dimensions_upsert_fn(
    p_tenant_id uuid,
    p_code text,
    p_name text,
    p_description text
) returns void as $$
begin
    perform ores_seed_validate_not_empty_fn(p_code, 'Nature dimension code');

    -- A create that collides with a live row is refused by the store, so a
    -- seed asks first and leaves an existing row exactly as it is.
    if exists (
        select 1 from ores_dq_nature_dimensions_tbl
        where tenant_id in (p_tenant_id, ores_utility_system_tenant_id_fn())
          and code = p_code
          and valid_to = ores_utility_infinity_timestamp_fn()
    ) then
        raise debug 'Data quality nature already exists: %', p_code;
        return;
    end if;

    insert into ores_dq_nature_dimensions_tbl (
        tenant_id, code, version, name, description,
        modified_by, performed_by, change_reason_code, change_commentary, valid_from, valid_to
    )
    values (
        p_tenant_id, p_code, 0, p_name, p_description,
        current_user, current_user, 'system.new_record', 'System seed data - data quality nature dimension',
        current_timestamp, ores_utility_infinity_timestamp_fn()
    );

    raise debug 'Created data quality nature: %', p_code;
end;
$$ language plpgsql;

/**
 * Upsert a treatment dimension (Raw, Masked, Anonymized).
 */
-- compass:except(entity_writes/sql_writer) expires=2027-05-18 approver=marco reason=predates the check
create or replace function ores_dq_treatment_dimensions_upsert_fn(
    p_tenant_id uuid,
    p_code text,
    p_name text,
    p_description text
) returns void as $$
begin
    perform ores_seed_validate_not_empty_fn(p_code, 'Treatment dimension code');

    -- A create that collides with a live row is refused by the store, so a
    -- seed asks first and leaves an existing row exactly as it is.
    if exists (
        select 1 from ores_dq_treatment_dimensions_tbl
        where tenant_id in (p_tenant_id, ores_utility_system_tenant_id_fn())
          and code = p_code
          and valid_to = ores_utility_infinity_timestamp_fn()
    ) then
        raise debug 'Data quality treatment already exists: %', p_code;
        return;
    end if;

    insert into ores_dq_treatment_dimensions_tbl (
        tenant_id, code, version, name, description,
        modified_by, performed_by, change_reason_code, change_commentary, valid_from, valid_to
    )
    values (
        p_tenant_id, p_code, 0, p_name, p_description,
        current_user, current_user, 'system.new_record', 'System seed data - data quality treatment dimension',
        current_timestamp, ores_utility_infinity_timestamp_fn()
    );

    raise debug 'Created data quality treatment: %', p_code;
end;
$$ language plpgsql;

-- =============================================================================
-- Data Quality: Change Reasons
-- =============================================================================

/**
 * Upsert a change reason category (system, common, trade).
 */
-- compass:except(entity_writes/sql_writer) expires=2027-05-18 approver=marco reason=predates the check
create or replace function ores_dq_change_reason_categories_upsert_fn(
    p_tenant_id uuid,
    p_code text,
    p_description text
) returns void as $$
begin
    perform ores_seed_validate_not_empty_fn(p_code, 'Change reason category code');

    -- A create that collides with a live row is refused by the store, so a
    -- seed asks first and leaves an existing row exactly as it is.
    if exists (
        select 1 from ores_dq_change_reason_categories_tbl
        where tenant_id in (p_tenant_id, ores_utility_system_tenant_id_fn())
          and code = p_code
          and valid_to = ores_utility_infinity_timestamp_fn()
    ) then
        raise debug 'Change reason category already exists: %', p_code;
        return;
    end if;

    insert into ores_dq_change_reason_categories_tbl (
        tenant_id, code, description, modified_by, performed_by, change_commentary,
        valid_from, valid_to
    )
    values (
        p_tenant_id, p_code, p_description, current_user, current_user,
        'System seed data - standard regulatory taxonomy',
        current_timestamp, ores_utility_infinity_timestamp_fn()
    );

    raise debug 'Created change reason category: %', p_code;
end;
$$ language plpgsql;

/**
 * Upsert a change reason with full configuration.
 */
-- compass:except(entity_writes/sql_writer) expires=2027-05-18 approver=marco reason=predates the check
create or replace function ores_dq_change_reasons_upsert_fn(
    p_tenant_id uuid,
    p_code text,
    p_description text,
    p_category_code text,
    p_applies_to_new boolean,
    p_applies_to_amend boolean,
    p_applies_to_delete boolean,
    p_requires_commentary boolean,
    p_display_order integer
) returns void as $$
begin
    perform ores_seed_validate_not_empty_fn(p_code, 'Change reason code');

    -- A create that collides with a live row is refused by the store, so a
    -- seed asks first and leaves an existing row exactly as it is.
    if exists (
        select 1 from ores_dq_change_reasons_tbl
        where tenant_id in (p_tenant_id, ores_utility_system_tenant_id_fn())
          and code = p_code
          and valid_to = ores_utility_infinity_timestamp_fn()
    ) then
        raise debug 'Change reason already exists: %', p_code;
        return;
    end if;

    insert into ores_dq_change_reasons_tbl (
        tenant_id, code, description, category_code,
        applies_to_new, applies_to_amend, applies_to_delete, requires_commentary, display_order,
        modified_by, performed_by, change_commentary, valid_from, valid_to
    )
    values (
        p_tenant_id, p_code, p_description, p_category_code,
        p_applies_to_new, p_applies_to_amend, p_applies_to_delete, p_requires_commentary, p_display_order,
        current_user, current_user, 'System seed data - standard regulatory taxonomy',
        current_timestamp, ores_utility_infinity_timestamp_fn()
    );

    raise debug 'Created change reason: %', p_code;
end;
$$ language plpgsql;

-- =============================================================================
-- Data Quality: Coding Schemes
-- =============================================================================

/**
 * Upsert a coding scheme authority type (official, industry, internal).
 */
-- compass:except(entity_writes/sql_writer) expires=2027-05-18 approver=marco reason=predates the check
create or replace function ores_dq_coding_scheme_authority_types_upsert_fn(
    p_tenant_id uuid,
    p_code text,
    p_name text,
    p_description text
) returns void as $$
begin
    perform ores_seed_validate_not_empty_fn(p_code, 'Coding scheme authority type code');

    -- A create that collides with a live row is refused by the store, so a
    -- seed asks first and leaves an existing row exactly as it is.
    if exists (
        select 1 from ores_dq_coding_scheme_authority_types_tbl
        where tenant_id in (p_tenant_id, ores_utility_system_tenant_id_fn())
          and code = p_code
          and valid_to = ores_utility_infinity_timestamp_fn()
    ) then
        raise debug 'Coding scheme authority type already exists: %', p_code;
        return;
    end if;

    insert into ores_dq_coding_scheme_authority_types_tbl (
        tenant_id, code, version, name, description,
        modified_by, performed_by, change_reason_code, change_commentary, valid_from, valid_to
    )
    values (
        p_tenant_id, p_code, 0, p_name, p_description,
        current_user, current_user, 'system.new_record', 'System seed data - coding scheme authority type',
        current_timestamp, ores_utility_infinity_timestamp_fn()
    );

    raise debug 'Created coding scheme authority type: %', p_code;
end;
$$ language plpgsql;

/**
 * Upsert a coding scheme (e.g., ISO 4217, LEI, BIC).
 */
-- compass:except(entity_writes/sql_writer) expires=2027-05-18 approver=marco reason=predates the check
create or replace function ores_dq_coding_schemes_upsert_fn(
    p_tenant_id uuid,
    p_code text,
    p_name text,
    p_authority_type text,
    p_subject_area_name text,
    p_domain_name text,
    p_uri text,
    p_description text
) returns void as $$
begin
    perform ores_seed_validate_not_empty_fn(p_code, 'Coding scheme code');

    -- A create that collides with a live row is refused by the store, so a
    -- seed asks first and leaves an existing row exactly as it is.
    if exists (
        select 1 from ores_dq_coding_schemes_tbl
        where tenant_id in (p_tenant_id, ores_utility_system_tenant_id_fn())
          and code = p_code
          and valid_to = ores_utility_infinity_timestamp_fn()
    ) then
        raise debug 'Coding scheme already exists: %', p_code;
        return;
    end if;

    insert into ores_dq_coding_schemes_tbl (
        tenant_id, code, version, name, authority_type, subject_area_name, domain_name, uri, description,
        modified_by, performed_by, change_reason_code, change_commentary, valid_from, valid_to
    )
    values (
        p_tenant_id, p_code, 0, p_name, p_authority_type, p_subject_area_name, p_domain_name, p_uri, p_description,
        current_user, current_user, 'system.new_record', 'System seed data - coding scheme',
        current_timestamp, ores_utility_infinity_timestamp_fn()
    );

    raise debug 'Created coding scheme: %', p_code;
end;
$$ language plpgsql;

-- =============================================================================
-- Data Quality: Methodologies
-- =============================================================================

/**
 * Upsert a data sourcing methodology.
 */
-- compass:except(entity_writes/sql_writer) expires=2027-05-18 approver=marco reason=predates the check
create or replace function ores_dq_methodologies_upsert_fn(
    p_tenant_id uuid,
    p_name text,
    p_description text,
    p_logic_reference text default null,
    p_implementation_details text default null
) returns void as $$
begin
    perform ores_seed_validate_not_empty_fn(p_name, 'Methodology name');

    -- A create that collides with a live row is refused by the store, so a
    -- seed asks first and leaves an existing row exactly as it is.
    if exists (
        select 1 from ores_dq_methodologies_tbl
        where tenant_id in (p_tenant_id, ores_utility_system_tenant_id_fn())
          and name = p_name
          and valid_to = ores_utility_infinity_timestamp_fn()
    ) then
        raise debug 'dq_methodologies already exists: %', p_name;
        return;
    end if;

    insert into ores_dq_methodologies_tbl (
        tenant_id, id, version, name, description, logic_reference, implementation_details,
        modified_by, performed_by, change_reason_code, change_commentary,
        valid_from, valid_to
    )
    values (
        p_tenant_id, gen_random_uuid(), 0, p_name, p_description, p_logic_reference, p_implementation_details,
        current_user, current_user, 'system.new_record', 'System seed data',
        current_timestamp, ores_utility_infinity_timestamp_fn()
    );

    raise debug 'Created dq_methodologies: %', p_name;
end;
$$ language plpgsql;

-- =============================================================================
-- Data Quality: Datasets and Tags
-- =============================================================================

/**
 * Upsert a dataset.
 *
 * @param p_artefact_type The type of artefact this dataset populates.
 *        Valid values are defined in ores_dq_artefact_types_tbl.
 *        Used by the publication service to determine which population
 *        function to call when publishing the dataset.
 */
-- compass:except(entity_writes/sql_writer) expires=2027-05-18 approver=marco reason=predates the check
create or replace function ores_dq_datasets_upsert_fn(
    p_tenant_id uuid,
    p_code text,
    p_catalog_name text,
    p_subject_area_name text,
    p_domain_name text,
    p_coding_scheme_code text,
    p_origin_code text,
    p_nature_code text,
    p_treatment_code text,
    p_methodology_name text,
    p_name text,
    p_description text,
    p_source_system_id text,
    p_business_context text,
    p_as_of_date date,
    p_license_info text,
    p_artefact_type text
) returns void as $$
declare
    v_methodology_id uuid;
begin
    perform ores_seed_validate_not_empty_fn(p_code, 'Dataset code');
    perform ores_seed_validate_not_empty_fn(p_name, 'Dataset name');
    perform ores_seed_validate_not_empty_fn(p_artefact_type, 'Artefact type');

    -- Get methodology ID (only table that still uses UUID PK)
    select id into v_methodology_id from ores_dq_methodologies_tbl where tenant_id = p_tenant_id and name = p_methodology_name and valid_to = ores_utility_infinity_timestamp_fn();

    if v_methodology_id is null then raise exception 'Methodology not found: %', p_methodology_name; end if;

    insert into ores_dq_datasets_tbl (
        tenant_id, id, version, code, catalog_name, subject_area_name, domain_name, coding_scheme_code,
        origin_code, nature_code, treatment_code, methodology_id,
        name, description, source_system_id, business_context,
        upstream_derivation_id, lineage_depth, as_of_date, ingestion_timestamp, license_info,
        artefact_type,
        modified_by, performed_by, change_reason_code, change_commentary,
        valid_from, valid_to
    )
    values (
        p_tenant_id, gen_random_uuid(), 0, p_code, p_catalog_name, p_subject_area_name, p_domain_name, p_coding_scheme_code,
        p_origin_code, p_nature_code, p_treatment_code, v_methodology_id,
        p_name, p_description, p_source_system_id, p_business_context,
        null, 0, p_as_of_date, current_timestamp, p_license_info,
        p_artefact_type,
        current_user, current_user, 'system.new_record', 'System seed data',
        current_timestamp, ores_utility_infinity_timestamp_fn()
    )
    on conflict (tenant_id, name, subject_area_name, domain_name)
        where valid_to = ores_utility_infinity_timestamp_fn() do nothing;

    if found then
        raise debug 'Created dq_datasets: %', p_name;
    else
        raise debug 'dq_datasets already exists: %', p_name;
    end if;
end;
$$ language plpgsql;

/**
 * Upsert a tag for a dataset.
 */
-- compass:except(entity_writes/sql_writer) expires=2027-05-18 approver=marco reason=predates the check
create or replace function ores_dq_tags_upsert_fn(
    p_tenant_id uuid,
    p_dataset_name text,
    p_subject_area_name text,
    p_domain_name text,
    p_tag_name text,
    p_tag_description text
) returns void as $$
declare
    v_dataset_id uuid;
begin
    perform ores_seed_validate_not_empty_fn(p_tag_name, 'Tag name');

    -- Get dataset ID
    select id into v_dataset_id
    from ores_dq_datasets_tbl
    where tenant_id = p_tenant_id
      and name = p_dataset_name
      and subject_area_name = p_subject_area_name
      and domain_name = p_domain_name
      and valid_to = ores_utility_infinity_timestamp_fn();

    if v_dataset_id is null then
        raise exception 'Dataset not found: name=%, subject_area=%, domain=%',
            p_dataset_name, p_subject_area_name, p_domain_name;
    end if;

    -- Insert tag if it doesn't exist (uses unique constraint for atomicity)
    insert into ores_dq_tags_artefact_tbl (
        tenant_id, dataset_id, tag_id, version, name, description
    ) values (
        p_tenant_id, v_dataset_id, gen_random_uuid(), 0, p_tag_name, p_tag_description
    )
    on conflict (tenant_id, dataset_id, name) do nothing;

    if found then
        raise debug 'Created dq_tag: % for dataset %', p_tag_name, p_dataset_name;
    else
        raise debug 'Tag already exists: % for dataset %', p_tag_name, p_dataset_name;
    end if;
end;
$$ language plpgsql;

-- =============================================================================
-- IAM: Permissions
-- =============================================================================

/**
 * Upsert a permission code.
 */
-- compass:except(entity_writes/sql_writer) expires=2027-05-18 approver=marco reason=predates the check
create or replace function ores_iam_permissions_upsert_fn(
    p_tenant_id uuid,
    p_code text,
    p_description text
) returns void as $$
begin
    perform ores_seed_validate_not_empty_fn(p_code, 'Permission code');

    insert into ores_iam_permissions_tbl (tenant_id, id, code, description, valid_from, valid_to)
    values (p_tenant_id, gen_random_uuid(), p_code, p_description,
            current_timestamp, ores_utility_infinity_timestamp_fn())
    on conflict (tenant_id, code) where valid_to = ores_utility_infinity_timestamp_fn() do nothing;
end;
$$ language plpgsql;

-- =============================================================================
-- IAM: Roles
-- =============================================================================

/**
 * Upsert a role.
 *
 * A member may ask for a role the tenant offers. A service's role and the role
 * that grants everything are not roles a person asks for, so the callers that
 * create those pass p_is_requestable false.
 */
-- compass:except(entity_writes/sql_writer) expires=2027-05-18 approver=marco reason=predates the check
create or replace function ores_iam_roles_upsert_fn(
    p_tenant_id uuid,
    p_name text,
    p_description text,
    p_is_requestable boolean default true
) returns void as $$
begin
    perform ores_seed_validate_not_empty_fn(p_name, 'Role name');

    -- A create that collides with a live row is refused by the store, so a
    -- seed asks first and leaves an existing row exactly as it is.
    if exists (
        select 1 from ores_iam_roles_tbl
        where tenant_id = p_tenant_id
          and name = p_name
          and valid_to = ores_utility_infinity_timestamp_fn()
    ) then
        raise debug 'Role already exists: %', p_name;
        return;
    end if;

    insert into ores_iam_roles_tbl (tenant_id, id, version, name, description, is_requestable,
        modified_by, performed_by, change_reason_code, change_commentary, valid_from, valid_to)
    values (p_tenant_id, gen_random_uuid(), 1, p_name, p_description, p_is_requestable, current_user,
            current_user, 'system.new_record', 'System seed data',
            current_timestamp, ores_utility_infinity_timestamp_fn());

    raise debug 'Created role: %', p_name;
end;
$$ language plpgsql;

/**
 * Nominate the role a registration receives.
 *
 * A tenant that nominates no role refuses every sign-up, because an account
 * that holds nothing is not an account somebody can use. The nomination is the
 * tenant's decision, so a tenant that already nominates a role keeps it, and
 * the seed supplies only the default a deployment starts from.
 *
 * The write states the version it read, so the store closes the row it replaces
 * and the audit trail keeps the closed version.
 */
-- compass:except(entity_writes/sql_writer) expires=2027-05-18 approver=marco reason=a seed helper nominating a flag the repository writer does not expose, and it states the version it read so the store records the replacement
create or replace function ores_iam_roles_nominate_default_fn(
    p_tenant_id uuid,
    p_name text
) returns void as $$
declare
    v_role ores_iam_roles_tbl%rowtype;
begin
    perform ores_seed_validate_not_empty_fn(p_name, 'Role name');

    if exists (
        select 1 from ores_iam_roles_tbl
        where tenant_id = p_tenant_id
          and is_registration_default
          and valid_to = ores_utility_infinity_timestamp_fn()
    ) then
        raise debug 'Tenant already nominates a registration default role';
        return;
    end if;

    select * into v_role
    from ores_iam_roles_tbl
    where tenant_id = p_tenant_id
      and name = p_name
      and valid_to = ores_utility_infinity_timestamp_fn();

    if not found then
        raise warning 'No role named %, so no registration default was nominated', p_name;
        return;
    end if;

    insert into ores_iam_roles_tbl (
        tenant_id, id, version, name, description, is_registration_default,
        is_requestable, modified_by, performed_by, change_reason_code,
        change_commentary
    ) values (
        v_role.tenant_id, v_role.id, v_role.version, v_role.name,
        v_role.description, true, v_role.is_requestable,
        coalesce(ores_iam_current_actor_fn(), current_user), current_user,
        'system.update',
        'Nominated the role a registration receives'
    );

    raise debug 'Nominated role % as the registration default', p_name;
end;
$$ language plpgsql;

/**
 * Nominate the tenant a registration lands in.
 *
 * Only one tenant of an installation receives registrations, because the store
 * admits one marked row and no more. So nominating a tenant takes the mark away
 * from the tenant that held it. The super administrator performs the act: the
 * First run journey confirms the first tenant as the destination, and New tenant
 * asks the same question when an installation grows past one. Provisioning a
 * tenant does not nominate, because a routine act must not take an
 * installation-wide decision.
 *
 * The mark decides when the address a person arrived at names no tenant. An
 * address that names one of its own decides first, which is the multi-tenant
 * case and needs no configuration at all.
 *
 * The writes state the version they read, so the store closes each row it
 * replaces and the audit trail keeps the closed version.
 */
-- compass:except(entity_writes/sql_writer) expires=2027-05-18 approver=marco reason=a seed helper moving a flag the repository writer does not expose as a nomination, and it states the version it read so the store records the replacement
create or replace function ores_iam_tenants_nominate_registration_default_fn(
    p_tenant_id uuid
) returns void as $$
declare
    v_tenant ores_iam_tenants_tbl%rowtype;
    v_actor text;
begin
    -- Two nominations at once would both find the mark free, both clear the
    -- holder and both claim the mark, and the second would break the partial
    -- unique index that admits one marked row. The lock makes them take turns: a
    -- caller that waits here reads the first caller's commit on its next
    -- statement, because each statement takes a fresh snapshot under READ
    -- COMMITTED, the isolation every caller's transaction uses. The shape is the
    -- one ores_iam_create_initial_admin already uses for the bootstrap flag.
    perform pg_advisory_xact_lock(
        hashtextextended('ores_iam_tenants_nominate_registration_default', 0));

    select * into v_tenant
    from ores_iam_tenants_tbl
    where id = p_tenant_id
      and valid_to = ores_utility_infinity_timestamp_fn();

    if not found then
        raise warning 'No tenant holds %, so no registration default was nominated', p_tenant_id;
        return;
    end if;

    if v_tenant.is_registration_default then
        raise debug 'Tenant % already receives registrations', v_tenant.code;
        return;
    end if;

    -- The nomination names the person who performs it, and an account must
    -- hold that name. A caller that names no actor, such as a seed script run
    -- as the database owner, inherits the author of the row it replaces.
    v_actor := coalesce(nullif(ores_iam_current_actor_fn(), ''), v_tenant.modified_by);

    insert into ores_iam_tenants_tbl (
        id, tenant_id, version, code, name, type, description, hostname, status,
        is_registration_default, modified_by, performed_by, change_reason_code,
        change_commentary
    )
    select t.id, t.tenant_id, t.version, t.code, t.name, t.type, t.description,
           t.hostname, t.status, false, v_actor, v_actor, 'system.update',
           'Gave up the registration default to another tenant'
    from ores_iam_tenants_tbl t
    where t.is_registration_default
      and t.id <> p_tenant_id
      and t.valid_to = ores_utility_infinity_timestamp_fn();

    insert into ores_iam_tenants_tbl (
        id, tenant_id, version, code, name, type, description, hostname, status,
        is_registration_default, modified_by, performed_by, change_reason_code,
        change_commentary
    ) values (
        v_tenant.id, v_tenant.tenant_id, v_tenant.version, v_tenant.code,
        v_tenant.name, v_tenant.type, v_tenant.description, v_tenant.hostname,
        v_tenant.status, true, v_actor, v_actor, 'system.update',
        'Receives the registrations this deployment admits');

    raise debug 'Tenant % receives registrations', v_tenant.code;
end;
$$ language plpgsql;

/**
 * Upsert a service account (non-human account for services, algorithms, LLMs).
 *
 * Service accounts:
 * - Belong to the system tenant
 * - Cannot login with a user password: their credential row holds no
 *   password_hash
 * - Authenticate by proving the SHA-256 of their machine password against
 *   the service_password_hash in that same credential row
 * - Account names should match database user names for consistency
 */
-- compass:except(entity_writes/sql_writer) expires=2027-05-18 approver=marco reason=predates the check
create or replace function ores_iam_service_accounts_upsert_fn(
    p_username    text,
    p_email       text,
    p_description text,
    p_password    text default null, -- plaintext DB password; stored as SHA-256 hex
    p_full_name   text default null,
    p_picture_code text default null
) returns void as $$
declare
    v_account_id uuid;
    v_has_credential boolean;
begin
    perform ores_seed_validate_not_empty_fn(p_username, 'Service account username');
    perform ores_seed_validate_not_empty_fn(p_email, 'Service account email');

    select a.id into v_account_id
    from ores_iam_accounts_tbl a
    where a.tenant_id = ores_utility_system_tenant_id_fn()
      and a.username = p_username
      and a.valid_to = ores_utility_infinity_timestamp_fn();

    -- A create that collides with a live row is refused by the store, so a
    -- seed asks first and leaves an existing account exactly as it is. Its
    -- credential is a separate row, and a missing one is the fault this seed
    -- exists to repair: an account with no credential row cannot authenticate
    -- at all, so the seed writes the one it is given rather than leaving the
    -- account unable to sign in.
    if v_account_id is not null then
        select exists (
            select 1 from ores_iam_account_credentials_tbl
            where tenant_id = ores_utility_system_tenant_id_fn()
              and account_id = v_account_id
              and valid_to = ores_utility_infinity_timestamp_fn()
        ) into v_has_credential;

        if v_has_credential then
            raise debug 'Service account already exists: %', p_username;
            return;
        end if;

        raise debug 'Service account exists but holds no credential; writing one: %', p_username;
    else
        v_account_id := gen_random_uuid();

        insert into ores_iam_accounts_tbl (
            id, tenant_id, version, account_type, username, full_name, email,
            picture_code, shared, modified_by, performed_by, change_reason_code,
            change_commentary, valid_from, valid_to
        )
        values (
            v_account_id,
            ores_utility_system_tenant_id_fn(),
            0,
            'service',
            p_username,
            p_full_name,
            p_email,
            p_picture_code,
            true,
            current_user,
            current_user,
            'system.initial_load',
            p_description,
            current_timestamp,
            ores_utility_infinity_timestamp_fn()
        );

        raise debug 'Created service account: %', p_username;
    end if;

    -- A service account holds no interactive password, so the credential row
    -- it gets carries only the service password hash: SHA-256 of the
    -- high-entropy machine credential, which is what the service login path
    -- proves.
    insert into ores_iam_account_credentials_tbl (
        id, tenant_id, version, account_id, service_password_hash,
        modified_by, performed_by, change_reason_code, change_commentary,
        valid_from, valid_to
    )
    values (
        gen_random_uuid(),
        ores_utility_system_tenant_id_fn(),
        0,
        v_account_id,
        case
            when p_password is not null and p_password <> ''
                then encode(sha256(p_password::bytea), 'hex')
            else null
        end,
        current_user,
        current_user,
        'system.initial_load',
        p_description,
        current_timestamp,
        ores_utility_infinity_timestamp_fn()
    );

    raise debug 'Wrote service credential for: %', p_username;
end;
$$ language plpgsql;

/**
 * Assign a role to a service account by username (idempotent).
 */
-- compass:except(entity_writes/sql_writer) expires=2027-05-18 approver=marco reason=predates the check
create or replace function ores_iam_account_role_assign_fn(
    p_tenant_id uuid,
    p_username   text,
    p_role_name  text
) returns void as $$
declare
    v_account_id uuid;
    v_role_id    uuid;
begin
    select id into v_account_id
    from ores_iam_accounts_tbl
    where tenant_id = p_tenant_id
      and username  = p_username
      and valid_to  = ores_utility_infinity_timestamp_fn();

    if v_account_id is null then
        raise exception 'Account not found: %', p_username;
    end if;

    select id into v_role_id
    from ores_iam_roles_tbl
    where tenant_id = p_tenant_id
      and name      = p_role_name
      and valid_to  = ores_utility_infinity_timestamp_fn();

    if v_role_id is null then
        raise exception 'Role not found: %', p_role_name;
    end if;

    -- A version of 0 states no earlier version to match: the trigger numbers the row.
    insert into ores_iam_account_roles_tbl (
        account_id, tenant_id, role_id, version,
        modified_by, performed_by,
        change_reason_code, change_commentary,
        valid_from, valid_to)
    values (
        v_account_id, p_tenant_id, v_role_id, 0,
        current_user, current_user,
        'system.new_record', 'System seed data',
        current_timestamp, ores_utility_infinity_timestamp_fn());
end;
$$ language plpgsql;

/**
 * Assign a permission to a role.
 */
-- compass:except(entity_writes/sql_writer) expires=2027-05-18 approver=marco reason=predates the check
create or replace function ores_iam_role_permissions_assign_fn(
    p_tenant_id uuid,
    p_role_name text,
    p_permission_code text,
    p_assigned_by text default current_user
) returns void as $$
declare
    v_role_id uuid;
    v_permission_id uuid;
begin
    -- Get role ID (roles table uses 'id' column)
    select id into v_role_id
    from ores_iam_roles_tbl
    where tenant_id = p_tenant_id and name = p_role_name and valid_to = ores_utility_infinity_timestamp_fn();

    if v_role_id is null then
        raise exception 'Role not found: %', p_role_name;
    end if;

    -- Get permission ID (permissions table uses 'id' column)
    select id into v_permission_id
    from ores_iam_permissions_tbl
    where tenant_id = p_tenant_id and code = p_permission_code and valid_to = ores_utility_infinity_timestamp_fn();

    if v_permission_id is null then
        raise exception 'Permission not found: %', p_permission_code;
    end if;

    -- Insert assignment if it doesn't exist
    -- A version of 0 states no earlier version to match: the trigger numbers the row.
    insert into ores_iam_role_permissions_tbl (
        role_id, tenant_id, permission_id, version,
        modified_by, performed_by,
        change_reason_code, change_commentary,
        valid_from, valid_to)
    values (
        v_role_id, p_tenant_id, v_permission_id, 0,
        p_assigned_by, p_assigned_by,
        'system.new_record', 'System seed data',
        current_timestamp, ores_utility_infinity_timestamp_fn());
end;
$$ language plpgsql;

-- =============================================================================
-- Variability: System Settings
-- =============================================================================

/**
 * Upsert a system setting (insert if absent; never overwrites an existing value).
 */
-- compass:except(entity_writes/sql_writer) expires=2027-05-18 approver=marco reason=predates the check
create or replace function ores_variability_system_settings_upsert_fn(
    p_tenant_id uuid,
    p_name text,
    p_value text,
    p_data_type text,
    p_description text,
    p_party_id uuid default null
) returns void as $$
begin
    perform ores_seed_validate_not_empty_fn(p_name, 'System setting name');
    perform ores_seed_validate_not_empty_fn(p_data_type, 'System setting data_type');

    -- The table keys a row by a surrogate id, so a seed mints one. The
    -- database does not mint it: the generated insert trigger manages the
    -- version of the row an id names, and an id the store invented would be
    -- one no client could ever address.
    -- A create that collides with a live row is refused by the store, so a
    -- seed asks first and leaves an existing row exactly as it is.
    if exists (
        select 1 from ores_variability_system_settings_tbl
        where tenant_id = p_tenant_id
          and party_id = p_party_id
          and name = p_name
          and valid_to = ores_utility_infinity_timestamp_fn()
    ) then
        raise debug 'System setting already exists: %', p_name;
        return;
    end if;

    insert into ores_variability_system_settings_tbl (
        id, tenant_id, party_id, name, value, data_type, description,
        modified_by, performed_by, change_reason_code, change_commentary,
        valid_from, valid_to)
    values (
        gen_random_uuid(), p_tenant_id, p_party_id, p_name, p_value, p_data_type, p_description,
        current_user, current_user, 'system.new_record', 'System seed data',
        current_timestamp, ores_utility_infinity_timestamp_fn());

    raise debug 'Created system setting: % = % (%)', p_name, p_value, p_data_type;
end;
$$ language plpgsql;

/**
 * Bitemporal update of a system setting: expires the current row and inserts
 * a new one with the supplied value. Used by stored procedures that need to
 * change an existing setting (e.g. exiting bootstrap mode).
 */
-- compass:except(entity_writes/sql_writer) expires=2027-05-18 approver=marco reason=predates the check
create or replace function ores_variability_system_settings_set_fn(
    p_tenant_id uuid,
    p_name text,
    p_value text,
    p_data_type text,
    p_description text,
    p_modified_by text,
    p_change_reason_code text,
    p_commentary text,
    p_party_id uuid default null
) returns void as $$
declare
    v_party_id uuid := coalesce(p_party_id, ores_variability_resolve_system_party_fn(p_tenant_id));
    v_id uuid;
    v_version integer := 0;
begin
    perform ores_seed_validate_not_empty_fn(p_name, 'System setting name');
    perform ores_seed_validate_not_empty_fn(p_data_type, 'System setting data_type');

    -- The generated insert trigger owns versioning: it closes the row the id
    -- names and increments its version. So this reads the current row's id and
    -- version and writes those, rather than closing the row itself and writing
    -- a new one. A fresh id would present the store with a row it has never
    -- seen and reset the version to 1, severing the setting from its own
    -- history; passing version 0 for a row that exists would be refused as a
    -- create that collides with a live row.
    select id, version
      into v_id, v_version
      from ores_variability_system_settings_tbl
     where tenant_id = p_tenant_id
       and party_id = v_party_id
       and name = p_name
       and valid_to = ores_utility_infinity_timestamp_fn();

    insert into ores_variability_system_settings_tbl (
        id, tenant_id, party_id, name, value, data_type, description,
        modified_by, performed_by, change_reason_code, change_commentary,
        version, valid_from, valid_to)
    values (
        coalesce(v_id, gen_random_uuid()), p_tenant_id, v_party_id, p_name, p_value,
        p_data_type, p_description,
        p_modified_by, p_modified_by, p_change_reason_code, p_commentary,
        coalesce(v_version, 0), current_timestamp, ores_utility_infinity_timestamp_fn());

    raise notice 'Updated system setting: % = % (%)', p_name, p_value, p_data_type;
end;
$$ language plpgsql;

/**
 * Seeds a newly-provisioned tenant with a copy of every current
 * "system."-prefixed policy setting from the system tenant, so
 * SettingGatedActionController-gated features don't silently hide for
 * every tenant except system (each such setting only ever existed under
 * the system tenant otherwise, since system_settings_service reads are
 * tenant-scoped with no fallback).
 *
 * Excludes 'system.bootstrap_mode': that name tracks per-tenant
 * provisioning *state* (has this tenant's wizard completed), not a copied
 * policy default, and is seeded explicitly by the caller instead.
 *
 * Insert-if-absent via ores_variability_system_settings_upsert_fn, so
 * this is safe to call even if some settings were already seeded by
 * name elsewhere.
 */
create or replace function ores_variability_seed_tenant_system_settings_fn(
    p_tenant_id uuid
) returns void as $$
declare
    v_setting record;
begin
    -- Restricted to the system tenant's own system-party scope: all
    -- system.* settings are seeded that way today (no party-specific
    -- overrides exist), and this filter makes that invariant enforced
    -- rather than incidental — without it, a future party-scoped
    -- system.* override at the system tenant would be silently
    -- re-scoped to the destination tenant's system party instead of
    -- being skipped.
    for v_setting in
        select name, value, data_type, description
        from ores_variability_system_settings_tbl
        where tenant_id = ores_utility_system_tenant_id_fn()
          and party_id = ores_variability_resolve_system_party_fn(ores_utility_system_tenant_id_fn())
          and name like 'system.%'
          and name <> 'system.bootstrap_mode'
          and valid_to = ores_utility_infinity_timestamp_fn()
    loop
        perform ores_variability_system_settings_upsert_fn(
            p_tenant_id,
            v_setting.name,
            v_setting.value,
            v_setting.data_type,
            v_setting.description);
    end loop;

    raise debug 'Seeded system.* settings for tenant %', p_tenant_id;
end;
$$ language plpgsql;

-- =============================================================================
-- Data Quality: Dataset Bundles
-- =============================================================================

/**
 * Upsert a dataset bundle (named collection of datasets).
 */
-- compass:except(entity_writes/sql_writer) expires=2027-05-18 approver=marco reason=predates the check
create or replace function ores_dq_dataset_bundles_upsert_fn(
    p_tenant_id uuid,
    p_code text,
    p_name text,
    p_level text,
    p_description text
) returns void as $$
begin
    perform ores_seed_validate_not_empty_fn(p_code, 'Dataset bundle code');
    perform ores_seed_validate_not_empty_fn(p_name, 'Dataset bundle name');

    -- A create that collides with a live row is refused by the store, so a
    -- seed asks first and leaves an existing row exactly as it is.
    if exists (
        select 1 from ores_dq_dataset_bundles_tbl
        where tenant_id in (p_tenant_id, ores_utility_system_tenant_id_fn())
          and code = p_code
          and name = p_name
          and valid_to = ores_utility_infinity_timestamp_fn()
    ) then
        raise debug 'Dataset bundle already exists: %', p_code;
        return;
    end if;

    insert into ores_dq_dataset_bundles_tbl (
        tenant_id, id, version, code, name, level, description,
        modified_by, performed_by, change_reason_code, change_commentary,
        valid_from, valid_to
    )
    values (
        p_tenant_id, gen_random_uuid(), 0, p_code, p_name, p_level, p_description,
        current_user, current_user, 'system.new_record', 'System seed data - dataset bundle',
        current_timestamp, ores_utility_infinity_timestamp_fn()
    );

    raise debug 'Created dataset bundle: %', p_code;
end;
$$ language plpgsql;

/**
 * Upsert a dataset bundle member (links a dataset to a bundle).
 */
-- compass:except(entity_writes/sql_writer) expires=2027-05-18 approver=marco reason=predates the check
create or replace function ores_dq_dataset_bundle_members_upsert_fn(
    p_tenant_id uuid,
    p_bundle_code text,
    p_dataset_code text,
    p_display_order integer,
    p_optional boolean default false
) returns void as $$
begin
    perform ores_seed_validate_not_empty_fn(p_bundle_code, 'Bundle code');
    perform ores_seed_validate_not_empty_fn(p_dataset_code, 'Dataset code');

    insert into ores_dq_dataset_bundle_members_tbl (
        tenant_id, bundle_code, dataset_code, version, display_order, optional,
        modified_by, performed_by, change_reason_code, change_commentary,
        valid_from, valid_to
    )
    values (
        p_tenant_id, p_bundle_code, p_dataset_code, 0, p_display_order, p_optional,
        current_user, current_user, 'system.new_record', 'System seed data - dataset bundle member',
        current_timestamp, ores_utility_infinity_timestamp_fn()
    )
    on conflict (tenant_id, bundle_code, dataset_code)
        where valid_to = ores_utility_infinity_timestamp_fn() do nothing;

    if found then
        raise debug 'Added dataset % to bundle %', p_dataset_code, p_bundle_code;
    else
        raise debug 'Dataset % already in bundle %', p_dataset_code, p_bundle_code;
    end if;
end;
$$ language plpgsql;

-- =============================================================================
-- Data Quality: Badge System
-- =============================================================================

/**
 * Upsert a badge severity (secondary, info, success, warning, danger, primary).
 */
-- compass:except(entity_writes/sql_writer) expires=2027-05-18 approver=marco reason=predates the check
create or replace function ores_dq_badge_severities_upsert_fn(
    p_tenant_id uuid,
    p_code text,
    p_name text,
    p_description text,
    p_display_order integer
) returns void as $$
begin
    perform ores_seed_validate_not_empty_fn(p_code, 'Badge severity code');
    perform ores_seed_validate_not_empty_fn(p_name, 'Badge severity name');

    -- A create that collides with a live row is refused by the store, so a
    -- seed asks first and leaves an existing row exactly as it is.
    if exists (
        select 1 from ores_dq_badge_severities_tbl
        where tenant_id = p_tenant_id
          and code = p_code
          and valid_to = ores_utility_infinity_timestamp_fn()
    ) then
        raise debug 'Badge severity already exists: %', p_code;
        return;
    end if;

    insert into ores_dq_badge_severities_tbl (
        tenant_id, code, version, name, description, display_order,
        modified_by, performed_by, change_reason_code, change_commentary,
        valid_from, valid_to
    )
    values (
        p_tenant_id, p_code, 0, p_name, p_description, p_display_order,
        current_user, current_user, 'system.new_record', 'System seed data - badge severity',
        current_timestamp, ores_utility_infinity_timestamp_fn()
    );

    raise debug 'Created badge severity: %', p_code;
end;
$$ language plpgsql;

/**
 * Upsert a badge code domain (e.g. party_status, login_status).
 */
-- compass:except(entity_writes/sql_writer) expires=2027-05-18 approver=marco reason=predates the check
create or replace function ores_dq_code_domains_upsert_fn(
    p_tenant_id uuid,
    p_code text,
    p_name text,
    p_description text,
    p_display_order integer
) returns void as $$
begin
    perform ores_seed_validate_not_empty_fn(p_code, 'Code domain code');
    perform ores_seed_validate_not_empty_fn(p_name, 'Code domain name');

    -- A create that collides with a live row is refused by the store, so a
    -- seed asks first and leaves an existing row exactly as it is.
    if exists (
        select 1 from ores_dq_code_domains_tbl
        where tenant_id = p_tenant_id
          and code = p_code
          and valid_to = ores_utility_infinity_timestamp_fn()
    ) then
        raise debug 'Code domain already exists: %', p_code;
        return;
    end if;

    insert into ores_dq_code_domains_tbl (
        tenant_id, code, version, name, description, display_order,
        modified_by, performed_by, change_reason_code, change_commentary,
        valid_from, valid_to
    )
    values (
        p_tenant_id, p_code, 0, p_name, p_description, p_display_order,
        current_user, current_user, 'system.new_record', 'System seed data - badge code domain',
        current_timestamp, ores_utility_infinity_timestamp_fn()
    );

    raise debug 'Created code domain: %', p_code;
end;
$$ language plpgsql;

/**
 * Upsert a badge definition (visual metadata for a badge).
 */
-- compass:except(entity_writes/sql_writer) expires=2027-05-18 approver=marco reason=predates the check
create or replace function ores_dq_badge_definitions_upsert_fn(
    p_tenant_id uuid,
    p_code text,
    p_name text,
    p_description text,
    p_background_colour text,
    p_text_colour text,
    p_severity_code text,
    p_css_class text,
    p_display_order integer
) returns void as $$
begin
    perform ores_seed_validate_not_empty_fn(p_code, 'Badge definition code');
    perform ores_seed_validate_not_empty_fn(p_name, 'Badge definition name');

    -- A create that collides with a live row is refused by the store, so a
    -- seed asks first and leaves an existing row exactly as it is.
    if exists (
        select 1 from ores_dq_badge_definitions_tbl
        where tenant_id = p_tenant_id
          and code = p_code
          and valid_to = ores_utility_infinity_timestamp_fn()
    ) then
        raise debug 'Badge definition already exists: %', p_code;
        return;
    end if;

    insert into ores_dq_badge_definitions_tbl (
        tenant_id, code, version, name, description,
        background_colour, text_colour, severity_code, css_class, display_order,
        modified_by, performed_by, change_reason_code, change_commentary,
        valid_from, valid_to
    )
    values (
        p_tenant_id, p_code, 0, p_name, p_description,
        p_background_colour, p_text_colour, p_severity_code, p_css_class, p_display_order,
        current_user, current_user, 'system.new_record', 'System seed data - badge definition',
        current_timestamp, ores_utility_infinity_timestamp_fn()
    );

    raise debug 'Created badge definition: %', p_code;
end;
$$ language plpgsql;

/**
 * Upsert a badge mapping (links a code domain + entity code to a badge).
 */
-- compass:except(entity_writes/sql_writer) expires=2027-05-18 approver=marco reason=predates the check
create or replace function ores_dq_badge_mappings_upsert_fn(
    p_tenant_id uuid,
    p_code_domain_code text,
    p_entity_code text,
    p_badge_code text
) returns void as $$
begin
    perform ores_seed_validate_not_empty_fn(p_code_domain_code, 'Code domain code');
    perform ores_seed_validate_not_empty_fn(p_entity_code, 'Entity code');
    perform ores_seed_validate_not_empty_fn(p_badge_code, 'Badge code');

    insert into ores_dq_badge_mappings_tbl (
        tenant_id, code_domain_code, entity_code, version, badge_code,
        modified_by, performed_by, change_reason_code, change_commentary,
        valid_from, valid_to
    )
    values (
        p_tenant_id, p_code_domain_code, p_entity_code, 0, p_badge_code,
        current_user, current_user, 'system.new_record', 'System seed data - badge mapping',
        current_timestamp, ores_utility_infinity_timestamp_fn()
    )
    on conflict (tenant_id, code_domain_code, entity_code)
        where valid_to = ores_utility_infinity_timestamp_fn() do nothing;

    if found then
        raise debug 'Created badge mapping: % / % -> %', p_code_domain_code, p_entity_code, p_badge_code;
    else
        raise debug 'Badge mapping already exists: % / %', p_code_domain_code, p_entity_code;
    end if;
end;
$$ language plpgsql;
