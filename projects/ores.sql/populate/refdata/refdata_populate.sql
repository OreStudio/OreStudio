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
 * Refdata Component Population Script
 *
 * Seeds DQ artefact/dataset data for curated (non-ISO) reference data, so
 * it can be published from the Librarian into a party. All scripts are
 * idempotent.
 */

\echo '=== Refdata Component Population ==='
\echo ''

\echo '--- Currency Pairs Seed Data ---'
\ir ./refdata_currency_pairs_seed_populate.sql

\echo ''
\echo '--- Currency Pair Conventions Seed Data ---'
\ir ./refdata_currency_pair_conventions_seed_populate.sql

\echo ''
\echo '--- Instrument Conventions Seed Data ---'
\ir ./refdata_conventions_artefact_populate.sql

\echo ''
\echo '--- CRM Topology Bundles Seed Data ---'
\ir ./refdata_crm_topology_bundles_populate.sql

\echo ''
\echo '--- Calendar Types Seed Data ---'
\ir ./refdata_calendar_types_seed_populate.sql

\echo ''
\echo '--- Commodities Seed Data ---'
\ir ./refdata_commodities_seed_populate.sql
\ir ./refdata_equity_underlyings_seed_populate.sql

\echo ''
\echo '--- Calendars Seed Data ---'
\ir ./refdata_calendars_seed_populate.sql

\echo ''
\echo '--- Tenor Schedules Seed Data ---'
\ir ./refdata_tenor_schedules_seed_populate.sql

\echo ''
\echo '--- Calendar Events Seed Data ---'
\ir ./refdata_calendar_exceptions_seed_populate.sql
\ir ./refdata_calendar_events_seed_populate.sql

\echo ''
\echo '--- Currency Countries Seed Data ---'
\ir ./refdata_currency_countries_seed_populate.sql

-- The calendars derive from the countries' artefact rows, so the countries
-- seed stages first.
\echo ''
\echo '--- Currency Calendars Seed Data ---'
\ir ./refdata_currency_calendars_seed_populate.sql

\echo ''
\echo '--- Currency Groups Seed Data ---'
\ir ./refdata_currency_groups_seed_populate.sql

\echo ''
\echo '--- Currency Group Members Seed Data ---'
\ir ./refdata_currency_currency_groups_seed_populate.sql

\echo ''
\echo '--- Currency Pair Convention Calendars Seed Data ---'
\ir ./refdata_currency_pair_convention_calendars_seed_populate.sql

\echo ''
\echo '--- IR Curve Bootstrap Configs Seed Data ---'
\ir ./refdata_ir_curve_bootstrap_configs_populate.sql
\ir ./refdata_ir_curve_overnight_configs_populate.sql
\ir ./refdata_ir_curve_bootstrap_ibor_configs_populate.sql
\ir ./refdata_ir_curve_unsecured_families_populate.sql
\ir ./refdata_ir_curve_usd_collateral_families_populate.sql

\echo ''
\echo '--- FX Volatility Surface Blueprints ---'
\ir ./refdata_fx_vol_surface_blueprints_artefact_populate.sql

\echo ''
\echo '--- FX Forward Blueprints ---'
\ir ./refdata_fx_forward_blueprints_artefact_populate.sql

\echo ''
\echo '--- Interest Rate Volatility Surface Blueprints ---'
\ir ./refdata_ir_vol_surface_blueprints_populate.sql

\echo ''
\ir ./refdata_floating_index_types_populate.sql

\echo ''
\echo '--- Curve Configuration Columns ---'
\ir ./refdata_curve_configuration_columns_populate.sql

\echo ''
\ir ./refdata_leg_types_populate.sql

\echo ''
\echo '--- Refdata Dataset Dependencies ---'
\ir ./refdata_dataset_dependency_populate.sql

\echo ''
\echo '=== Refdata Component Population Complete ==='
