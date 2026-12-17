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
 * System Population Script
 *
 * Seeds the database with governance and catalogue data. Foundation layer
 * data (change reasons, IAM, coding schemes, etc.) is already populated
 * by setup_schema.sql before this script runs.
 *
 * Population Layers:
 *
 * 1. Foundation Layer (already in template - not run here)
 *    - Change Control: Categories and reasons for audit trail
 *    - Reference Data Lookup Tables: Rounding types
 *    - Data Governance Framework: Domains, subject areas, authority types, coding schemes
 *    - IAM: Permissions and roles
 *    - System Configuration: Feature flags
 *
 * 2. Data Governance Layer
 *    - Dimensions: Quality classification (origin, nature, treatment)
 *    - Methodologies: Data sourcing and processing methods
 *    - Artefact Types: Types of data artefacts and their mappings
 *
 * 3. Data Catalogues Layer
 *    - Catalogs: Groupings of datasets by source/domain
 *    - Datasets: Data collection definitions with metadata
 *    - Dataset Dependencies: Relationships between datasets
 *    - Artefact Data: Actual reference data in staging tables
 *
 * NOTE: Production tables (countries, currencies, images) are NOT populated
 * here. Use the "Publish Datasets" feature in the Data Librarian window to
 * publish data from DQ artefact tables to production tables.
 *
 * Usage:
 *   psql -U ores_ddl_user -d your_database -f populate/populate.sql
 */

-- Suppress noisy output during population
\timing off
\pset tuples_only on

\echo '=== Starting System Population ==='
\echo ''

-- The layer runs in one transaction that declares itself a reseed. The seed
-- scripts below state version zero, and the version gate refuses a create that
-- meets a live row, so without this declaration a second run stops on the first
-- row the first run wrote. Declaring the reseed makes the run replace it.
begin;
select ores_utility_allow_version_replace_fn();

-- =============================================================================
-- Data Governance Layer
-- =============================================================================

\echo '--- Data Governance Layer ---'
\ir dq/dq_populate.sql

-- =============================================================================
-- Data Catalogues Layer
-- =============================================================================

\echo ''
\echo '--- Data Catalogues Layer ---'
\ir catalogues/catalogues_populate.sql
\ir ore/ore_sample_counterparties_dataset_populate.sql
\ir ore/ore_sample_netting_dataset_populate.sql
\ir ore/ore_sample_portfolios_dataset_populate.sql

-- =============================================================================
-- Acme Corporation Dataset (self-published DQ artefact; synthetic reference-data
-- tenant used to demo/exercise the full system end to end. Must follow the
-- catalogues layer, since it references the 'OreStudio Code Generation
-- Methodology'. Publish-from-dq wiring lands with the server-side-
-- orchestration follow-up task.)
-- =============================================================================

\echo ''
\echo '--- Acme Corporation Dataset ---'
\ir acme/acme_catalog_populate.sql
\ir acme/acme_dataset_populate.sql
\ir acme/acme_bundle_populate.sql
\ir acme/acme_dataset_dependency_populate.sql
\ir acme/acme_staff_photos_populate.sql
\ir acme/acme_lei_entities_artefact_populate.sql
\ir acme/acme_lei_relationships_artefact_populate.sql
\ir acme/acme_group_netting_agreements_artefact_populate.sql
\ir acme/acme_group_netting_sets_artefact_populate.sql
\ir acme/acme_group_csas_artefact_populate.sql
\ir acme/acme_uk_netting_agreements_artefact_populate.sql
\ir acme/acme_uk_netting_sets_artefact_populate.sql
\ir acme/acme_uk_csas_artefact_populate.sql
\ir acme/acme_us_netting_agreements_artefact_populate.sql
\ir acme/acme_us_netting_sets_artefact_populate.sql
\ir acme/acme_us_csas_artefact_populate.sql
\ir acme/acme_hk_netting_agreements_artefact_populate.sql
\ir acme/acme_hk_netting_sets_artefact_populate.sql
\ir acme/acme_hk_csas_artefact_populate.sql
\ir acme/acme_group_party_contact_informations_artefact_populate.sql
\ir acme/acme_group_party_countries_artefact_populate.sql
\ir acme/acme_group_party_currencies_artefact_populate.sql
\ir acme/acme_group_party_counterparties_artefact_populate.sql
\ir acme/acme_uk_party_contact_informations_artefact_populate.sql
\ir acme/acme_uk_party_countries_artefact_populate.sql
\ir acme/acme_uk_party_currencies_artefact_populate.sql
\ir acme/acme_uk_party_counterparties_artefact_populate.sql
\ir acme/acme_us_party_contact_informations_artefact_populate.sql
\ir acme/acme_us_party_countries_artefact_populate.sql
\ir acme/acme_us_party_currencies_artefact_populate.sql
\ir acme/acme_us_party_counterparties_artefact_populate.sql
\ir acme/acme_hk_party_contact_informations_artefact_populate.sql
\ir acme/acme_hk_party_countries_artefact_populate.sql
\ir acme/acme_hk_party_currencies_artefact_populate.sql
\ir acme/acme_hk_party_counterparties_artefact_populate.sql
\ir acme/acme_group_report_definitions_artefact_populate.sql
\ir acme/acme_uk_report_definitions_artefact_populate.sql
\ir acme/acme_us_report_definitions_artefact_populate.sql
\ir acme/acme_hk_report_definitions_artefact_populate.sql
\ir acme/acme_group_pricing_engines_artefact_populate.sql
\ir acme/acme_uk_pricing_engines_artefact_populate.sql
\ir acme/acme_us_pricing_engines_artefact_populate.sql
\ir acme/acme_hk_pricing_engines_artefact_populate.sql
\ir acme/acme_group_todays_market_artefact_populate.sql
\ir acme/acme_uk_todays_market_artefact_populate.sql
\ir acme/acme_us_todays_market_artefact_populate.sql
\ir acme/acme_hk_todays_market_artefact_populate.sql
\ir acme/acme_group_curve_configuration_artefact_populate.sql
\ir acme/acme_uk_curve_configuration_artefact_populate.sql
\ir acme/acme_us_curve_configuration_artefact_populate.sql
\ir acme/acme_hk_curve_configuration_artefact_populate.sql
\ir acme/acme_group_risk_report_configs_artefact_populate.sql
\ir acme/acme_group_engine_settings_artefact_populate.sql
\ir acme/acme_uk_risk_report_configs_artefact_populate.sql
\ir acme/acme_uk_engine_settings_artefact_populate.sql
\ir acme/acme_us_risk_report_configs_artefact_populate.sql
\ir acme/acme_us_engine_settings_artefact_populate.sql
\ir acme/acme_hk_risk_report_configs_artefact_populate.sql
\ir acme/acme_hk_engine_settings_artefact_populate.sql
\ir acme/acme_group_business_units_artefact_populate.sql
\ir acme/acme_group_portfolios_artefact_populate.sql
\ir acme/acme_group_books_artefact_populate.sql
\ir acme/acme_group_accounts_artefact_populate.sql
\ir acme/acme_group_account_contact_informations_artefact_populate.sql
\ir acme/acme_uk_business_units_artefact_populate.sql
\ir acme/acme_uk_portfolios_artefact_populate.sql
\ir acme/acme_uk_books_artefact_populate.sql
\ir acme/acme_uk_accounts_artefact_populate.sql
\ir acme/acme_uk_account_contact_informations_artefact_populate.sql
\ir acme/acme_us_business_units_artefact_populate.sql
\ir acme/acme_us_portfolios_artefact_populate.sql
\ir acme/acme_us_books_artefact_populate.sql
\ir acme/acme_us_accounts_artefact_populate.sql
\ir acme/acme_us_account_contact_informations_artefact_populate.sql
\ir acme/acme_hk_business_units_artefact_populate.sql
\ir acme/acme_hk_portfolios_artefact_populate.sql
\ir acme/acme_hk_books_artefact_populate.sql
\ir acme/acme_hk_accounts_artefact_populate.sql
\ir acme/acme_hk_account_contact_informations_artefact_populate.sql
\ir acme/acme_party_logo_populate.sql
\ir acme/acme_demo_counterparty_logo_populate.sql

-- =============================================================================
-- Northwind Traders Dataset (self-published DQ artefact; the second
-- demonstration tenant: a fictional UK trading company built from the classic
-- Northwind Traders sample. Lighter than ACME -- one legal entity, one party,
-- nine staff and seven books -- and it carries its own report configuration
-- documents, so its reports run. Generated by
-- projects/ores.seeder/datasets/northwind_traders/generate_sql.py.)
-- =============================================================================

\echo ''
\echo '--- Northwind Traders Dataset ---'
\ir northwind/northwind_catalog_populate.sql
\ir northwind/northwind_dataset_populate.sql
\ir northwind/northwind_bundle_populate.sql
\ir northwind/northwind_dataset_dependency_populate.sql
\ir northwind/northwind_staff_photos_populate.sql
\ir northwind/northwind_lei_entities_artefact_populate.sql
\ir northwind/northwind_lei_relationships_artefact_populate.sql
\ir northwind/northwind_business_units_artefact_populate.sql
\ir northwind/northwind_portfolios_artefact_populate.sql
\ir northwind/northwind_books_artefact_populate.sql
\ir northwind/northwind_accounts_artefact_populate.sql
\ir northwind/northwind_account_contact_informations_artefact_populate.sql
\ir northwind/northwind_party_contact_informations_artefact_populate.sql
\ir northwind/northwind_party_countries_artefact_populate.sql
\ir northwind/northwind_party_currencies_artefact_populate.sql
\ir northwind/northwind_party_counterparties_artefact_populate.sql
\ir northwind/northwind_pricing_engines_artefact_populate.sql
\ir northwind/northwind_todays_market_artefact_populate.sql
\ir northwind/northwind_curve_configuration_artefact_populate.sql
\ir northwind/northwind_risk_report_configs_artefact_populate.sql
\ir northwind/northwind_engine_settings_artefact_populate.sql
\ir northwind/northwind_report_definitions_artefact_populate.sql

-- =============================================================================
-- Smokehouse Dataset (self-published DQ artefact; the smallest tenant that
-- exercises the publishing lifecycle: one legal entity, one business unit, one
-- portfolio and three books, each approved for the one product its trade
-- carries. Generated by
-- projects/ores.seeder/datasets/smokehouse/generate_sql.py.)
-- =============================================================================

\echo ''
\echo '--- Smokehouse Dataset ---'
\ir smokehouse/smokehouse_catalog_populate.sql
\ir smokehouse/smokehouse_dataset_populate.sql
\ir smokehouse/smokehouse_bundle_populate.sql
\ir smokehouse/smokehouse_dataset_dependency_populate.sql
\ir smokehouse/smokehouse_lei_entities_artefact_populate.sql
\ir smokehouse/smokehouse_lei_relationships_artefact_populate.sql
\ir smokehouse/smokehouse_business_units_artefact_populate.sql
\ir smokehouse/smokehouse_portfolios_artefact_populate.sql
\ir smokehouse/smokehouse_books_artefact_populate.sql
\ir smokehouse/smokehouse_party_counterparties_artefact_populate.sql
\ir smokehouse/smokehouse_pricing_engines_artefact_populate.sql
\ir smokehouse/smokehouse_todays_market_artefact_populate.sql
\ir smokehouse/smokehouse_curve_configuration_artefact_populate.sql
\ir smokehouse/smokehouse_risk_report_configs_artefact_populate.sql
\ir smokehouse/smokehouse_engine_settings_artefact_populate.sql
\ir smokehouse/smokehouse_report_definitions_artefact_populate.sql

-- =============================================================================
-- Badge Severities Dataset (self-published DQ artefact; must follow the
-- catalogues layer, since it references the 'ORE' catalog. Feeds the
-- publish-from-dq pipeline so any tenant can get its own copy of the
-- badge severities catalogue.)
-- =============================================================================

\echo ''
\echo '--- Badge Severities Dataset ---'
\ir dq/dq_badge_severities_dataset_populate.sql
\ir dq/dq_badge_severities_artefact_populate.sql

-- =============================================================================
-- Badge Definitions Dataset (self-published DQ artefact; must follow the
-- catalogues layer, since it references the 'ORE' catalog. Feeds the
-- publish-from-dq pipeline so any tenant can get its own copy of the
-- badge definitions catalogue.)
-- =============================================================================

\echo ''
\echo '--- Badge Definitions Dataset ---'
\ir dq/dq_badge_definitions_dataset_populate.sql
\ir dq/dq_badge_definitions_artefact_populate.sql

-- =============================================================================
-- Code Domains Dataset (self-published DQ artefact; must follow the
-- catalogues layer, since it references the 'ORE' catalog. Feeds the
-- publish-from-dq pipeline so any tenant can get its own copy of the
-- code domains catalogue.)
-- =============================================================================

\echo ''
\echo '--- Code Domains Dataset ---'
\ir dq/dq_code_domains_dataset_populate.sql
\ir dq/dq_code_domains_artefact_populate.sql

-- =============================================================================
-- Badge Mappings Dataset (self-published DQ artefact; must follow the
-- catalogues layer, since it references the 'ORE' catalog. Feeds the
-- publish-from-dq pipeline so any tenant can get its own copy of the
-- badge mappings catalogue.)
-- =============================================================================

\echo ''
\echo '--- Badge Mappings Dataset ---'
\ir dq/dq_badge_mappings_dataset_populate.sql
\ir dq/dq_badge_mappings_artefact_populate.sql

-- The asset-class taxonomy's own DQ artefacts, generated from
-- ores.refdata.asset_class_catalogue. The fragment looks each of the three
-- datasets up itself, so it runs once after all three mirrors are seeded.
\ir dq/dq_asset_class_artefact_populate.sql

-- =============================================================================
-- Reporting Layer
-- =============================================================================

\echo ''
\echo '--- Reporting Layer ---'
\ir reporting/reporting_populate.sql

-- =============================================================================
-- Telemetry Layer
-- =============================================================================

\echo ''
\echo '--- Telemetry Layer ---'
\ir telemetry/telemetry_expected_services_populate.sql

-- =============================================================================
-- Synthetic Layer
-- =============================================================================

\echo ''
\echo '--- Synthetic Layer ---'
\ir synthetic/synthetic_populate.sql

-- =============================================================================
-- Market Data Layer
-- =============================================================================

\echo ''
\echo '--- Market Data Layer ---'
\ir marketdata/marketdata_populate.sql

\echo ''
\echo '--- Synthetic Calibration Policies ---'
\ir synthetic/synthetic_calibration_policies_populate.sql

-- =============================================================================
-- Refdata Layer
-- =============================================================================

\echo ''
\echo '--- Refdata Layer ---'
\ir refdata/refdata_populate.sql

\echo ''
\echo '--- Derived Source Quotes (read from the refdata blueprints) ---'
\ir marketdata/marketdata_derived_inventory_populate.sql

\echo ''
\echo '--- Synthetic Feeds: Latent Volatility Surfaces (read from the refdata blueprints) ---'
\ir synthetic/synthetic_feeds_latent_populate.sql
\ir marketdata/marketdata_vendor_volatility_instruments_populate.sql
\ir marketdata/marketdata_vendor_swaption_instruments_populate.sql
\ir marketdata/marketdata_vendor_cap_floor_instruments_populate.sql

\echo ''
\echo '--- Market Data: Fixing Publishers (read from the staged configs and currency pairs) ---'
\ir marketdata/marketdata_fixing_publishers_instruments_populate.sql

-- =============================================================================
-- FSM Layer (must precede Trading — activity types reference FSM transitions)
-- =============================================================================

\echo ''
\echo '--- FSM Layer ---'
\ir dq/dq_fsm_populate.sql

-- =============================================================================
-- FpML Layer (must precede Reference Data Publication -- business centres are
-- published from fpml.business_center, and a party is rejected without them)
-- =============================================================================

\echo ''
\echo '--- FpML Layer ---'
\ir fpml/fpml_populate.sql

-- =============================================================================
-- Trading Layer
-- =============================================================================

\echo ''
\echo '--- Trading Layer ---'
-- The catalogue used to live in every tenant. Remove the copies before the seed
-- states the one copy in the system tenant.
\ir trading/trading_product_type_copies_cleanup.sql
\ir trading/populate_trading.sql

-- =============================================================================
-- Compute Layer
-- =============================================================================

\echo ''
\echo '--- Compute Layer ---'
\ir compute/compute_platforms_seed.sql
\ir compute/compute_ore_app_seed.sql
\ir compute/compute_ore_app_expected_changes_seed.sql

-- Housekeeping as platform data. The datasets register first, because the
-- artefact rows name the dataset they belong to, and both publish into the
-- system tenant as members of system_core.
\echo ''
\echo '--- Housekeeping Datasets ---'
\ir scheduler/scheduler_job_definitions_dataset_populate.sql
\ir scheduler/scheduler_retention_policies_dataset_populate.sql
\ir scheduler/scheduler_retained_stores_dataset_populate.sql
\ir scheduler/scheduler_job_definitions_artefact_populate.sql
-- The catalogue stages first: the policies the installation ships with are
-- derived from the default bounds it states, so one statement of a default
-- serves both.
\ir scheduler/scheduler_retained_stores_artefact_populate.sql
\ir scheduler/scheduler_retention_policies_artefact_populate.sql
-- The notices housekeeping raises are the scheduler's own kinds, seeded beside
-- the stores they are about.
\ir scheduler/scheduler_notification_kinds_populate.sql

-- =============================================================================
-- Analytics Layer
-- =============================================================================

\echo ''
\echo '--- Analytics Layer ---'
\ir analytics/populate_analytics.sql

-- =============================================================================
-- Publication (last)
--
-- The reference-data catalogues every installation holds are published here,
-- once every artefact row is staged, so the database leaves bring-up with its
-- platform and world data in place. A tenant reads those rows where they lie;
-- the tenants are provisioned afterwards, and a tenant's own bundles are
-- published then.
-- =============================================================================

\echo ''
\echo '--- Publishing the platform and world levels ---'
\ir dq/dq_bootstrap_publish_populate.sql

-- The unsecured families' blueprints name output series by id, so their series are
-- written once the reference data that derives the blueprints has run.
\echo ''
\echo '--- Unsecured Curve Output Series ---'
\ir marketdata/marketdata_market_series_unsecured_curves_populate.sql

-- The USD-collateral families name their output series and their basis ladders by id, so
-- both are written once the reference data that derives the blueprints has run.
\echo ''
\echo '--- USD-Collateral Curve Series ---'
\ir marketdata/marketdata_market_series_usd_collateral_curves_populate.sql

-- The administrators publish the term indices the platform computes, so their
-- fixing addresses are installed once the dataset publish above has written the
-- collections that name them, and each series is seeded with the derivation that
-- says the run computed it.
\echo ''
\echo '--- Derivation of the Curve Output Series ---'
\ir marketdata/marketdata_ir_curve_output_series_derivation_populate.sql

\echo ''
\echo '--- Computed Fixing Series ---'
\ir marketdata/marketdata_market_series_computed_fixings_populate.sql

\echo ''
\echo '--- Computed Fixing Instruments ---'
\ir synthetic/synthetic_ir_curve_computed_fixing_instruments_populate.sql


-- The tenor convention resolutions name tenor schedules, and a schedule row
-- exists only once the world publish above has written it.
\echo ''
\echo '--- Tenor Convention Resolutions ---'
\ir refdata/refdata_tenor_convention_resolutions_populate.sql

-- The twin recipes name scripts of ORE's library, and a script exists only once
-- the world publish above has written it.
\echo ''
\echo '--- Script Twin Recipes ---'
\ir trading/trading_script_twin_inputs_populate.sql

\echo ''
\echo '=== System Population Complete ==='

-- Summary - restore normal output format
\pset tuples_only off

\echo ''
\echo '--- Overall Summary ---'

-- Foundation
select 'Foundation: Change Reason Categories' as entity, count(*) as count
from ores_dq_change_reason_categories_tbl where valid_to = ores_utility_infinity_timestamp_fn()
union all
select 'Foundation: Change Reasons', count(*)
from ores_dq_change_reasons_tbl where valid_to = ores_utility_infinity_timestamp_fn()
union all
select 'Foundation: Rounding Types', count(*)
from ores_refdata_rounding_types_tbl
union all
select 'Foundation: Data Domains', count(*)
from ores_dq_data_domains_tbl where valid_to = ores_utility_infinity_timestamp_fn()
union all
select 'Foundation: Subject Areas', count(*)
from ores_dq_subject_areas_tbl where valid_to = ores_utility_infinity_timestamp_fn()
union all
select 'Foundation: Coding Scheme Authority Types', count(*)
from ores_dq_coding_scheme_authority_types_tbl where valid_to = ores_utility_infinity_timestamp_fn()
union all
select 'Foundation: Coding Schemes', count(*)
from ores_dq_coding_schemes_tbl where valid_to = ores_utility_infinity_timestamp_fn()
union all
select 'Foundation: Permissions', count(*)
from ores_iam_permissions_tbl where valid_to = ores_utility_infinity_timestamp_fn()
union all
select 'Foundation: Roles', count(*)
from ores_iam_roles_tbl where valid_to = ores_utility_infinity_timestamp_fn()
union all
select 'Foundation: System Settings', count(*)
from ores_variability_system_settings_tbl where name like 'system.%' and valid_to = ores_utility_infinity_timestamp_fn()
-- Governance
union all
select 'Governance: Origin Dimensions', count(*)
from ores_dq_origin_dimensions_tbl where valid_to = ores_utility_infinity_timestamp_fn()
union all
select 'Governance: Nature Dimensions', count(*)
from ores_dq_nature_dimensions_tbl where valid_to = ores_utility_infinity_timestamp_fn()
union all
select 'Governance: Treatment Dimensions', count(*)
from ores_dq_treatment_dimensions_tbl where valid_to = ores_utility_infinity_timestamp_fn()
union all
select 'Governance: Methodologies', count(*)
from ores_dq_methodologies_tbl where valid_to = ores_utility_infinity_timestamp_fn()
union all
select 'Governance: Artefact Types', count(*)
from ores_dq_artefact_types_tbl
-- Catalogues
union all
select 'Catalogues: Catalogs', count(*)
from ores_dq_catalogs_tbl where valid_to = ores_utility_infinity_timestamp_fn()
union all
select 'Catalogues: Datasets', count(*)
from ores_dq_datasets_tbl where valid_to = ores_utility_infinity_timestamp_fn()
union all
select 'Catalogues: Dataset Dependencies', count(*)
from ores_dq_dataset_dependencies_tbl where valid_to = ores_utility_infinity_timestamp_fn()
union all
select 'Catalogues: Artefact Images', count(*)
from ores_dq_images_artefact_tbl
union all
select 'Catalogues: Artefact Countries', count(*)
from ores_dq_countries_artefact_tbl
union all
select 'Catalogues: Artefact Currencies', count(*)
from ores_dq_currencies_artefact_tbl
union all
select 'Catalogues: Artefact IP Ranges', count(*)
from ores_dq_ip2country_artefact_tbl
-- Compute
union all
select 'Compute: Apps', count(*)
from ores_compute_apps_tbl where valid_to = ores_utility_infinity_timestamp_fn()
union all
select 'Compute: App Versions', count(*)
from ores_compute_app_versions_tbl where valid_to = ores_utility_infinity_timestamp_fn()
union all
select 'Compute: Platforms', count(*)
from ores_compute_platforms_tbl where valid_to = ores_utility_infinity_timestamp_fn()
-- Analytics
union all
select 'Analytics: Pricing Engine Types', count(*)
from ores_analytics_pricing_engine_types_tbl where valid_to = ores_utility_infinity_timestamp_fn()
union all
select 'Analytics: Pricing Model Engine Pairs', count(*)
from ores_analytics_pricing_model_engine_pairs_tbl where valid_to = ores_utility_infinity_timestamp_fn()
union all
select 'Analytics: Pricing Pair Settings', count(*)
from ores_analytics_pricing_pair_settings_tbl where valid_to = ores_utility_infinity_timestamp_fn()
union all
select 'Analytics: Pricing Models', count(*)
from ores_analytics_pricing_models_tbl where valid_to = ores_utility_infinity_timestamp_fn()
union all
select 'Analytics: Pricing Methods', count(*)
from ores_analytics_pricing_methods_tbl where valid_to = ores_utility_infinity_timestamp_fn()
union all
select 'Analytics: Sensitivity Templates', count(*)
from ores_analytics_sensitivity_templates_tbl where valid_to = ores_utility_infinity_timestamp_fn()
union all
select 'Analytics: Sensitivity Methods', count(*)
from ores_analytics_sensitivity_methods_tbl where valid_to = ores_utility_infinity_timestamp_fn()
union all
select 'Analytics: Sensitivity Asset Classes', count(*)
from ores_analytics_sensitivity_asset_classes_tbl where valid_to = ores_utility_infinity_timestamp_fn()
order by entity;

commit;

-- -----------------------------------------------------------------------------
-- Identity providers, last, because they are one row per tenant that exists and
-- a tenant created later in this script must get its door too.
-- -----------------------------------------------------------------------------
\ir iam/iam_identity_providers_populate.sql
