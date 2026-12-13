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
 * Market Data Component Population Script
 *
 * Seeds DQ artefact/dataset data for market data reference vintages, so
 * they can be published from the Librarian into a party. All scripts are
 * idempotent.
 */

\echo '=== Market Data Component Population ==='
\echo ''

\echo '--- Market Data Catalogue ---'
\ir ./marketdata_adapters_artefact_populate.sql
\ir ./marketdata_suppliers_artefact_populate.sql
\ir ./marketdata_catalogue_populate.sql

\echo '--- Market Data Vendor Instruments and Mappings ---'
\ir ./marketdata_vendor_instruments_populate.sql
\ir ./marketdata_official_catalogue_populate.sql
\ir ./marketdata_overnight_rates_catalogue_populate.sql
\ir ./marketdata_treasury_par_yields_catalogue_populate.sql
\ir ./marketdata_orestudio_provider_populate.sql
\ir ./marketdata_derived_catalogue_populate.sql
\ir ./marketdata_ir_vol_surface_series_populate.sql
\ir ./marketdata_cap_floor_surface_series_populate.sql
\ir ./marketdata_fixing_publishers_catalogue_populate.sql

\echo '--- FX Driver Rates Seed Data: 2016 Vintages ---'
\ir ./marketdata_fx_driver_rates_populate.sql

\echo '--- FX Driver Rates Seed Data: 2026-05-05 Vintage ---'
\ir ./marketdata_fx_driver_rates_2026_populate.sql

\echo '--- IR Deposit Rates Seed Data: 2016-02-05 Vintage ---'
\ir ./marketdata_ir_deposit_rates_populate.sql

\echo '--- Public History Cache: dataset and bundle registration ---'
\ir ./marketdata_public_history_cache_populate.sql

\echo '--- Public History Cache: the publishers'' answers, one file per publisher ---'
\ir ./public_history_ecb_answers_populate.sql
\ir ./public_history_imf_answers_populate.sql
\ir ./public_history_boc_answers_populate.sql
\ir ./public_history_tcmb_answers_populate.sql
\ir ./public_history_ustreasury_answers_populate.sql

\echo '--- Public History Cache: the horizon each cache states, read from its answers ---'
\ir ./marketdata_public_history_horizon_populate.sql

\echo ''
\echo '--- FOMC Segment Market Series Seed Data ---'
\ir ./marketdata_market_series_ir_curve_populate.sql
\ir ./marketdata_market_series_ibor_curves_populate.sql
\ir ./marketdata_market_series_overnight_curves_populate.sql

\echo ''
\echo '--- Series Classification Rules ---'
\ir ./marketdata_series_classification_rules_populate.sql

\echo ''
\echo '--- Series Identity Shapes ---'
\ir ./marketdata_series_identity_shapes_populate.sql

\echo ''
\echo '--- Series Identity Shape Entries ---'
\ir ./marketdata_series_identity_shape_entries_populate.sql

\echo ''
\echo '--- Notification Kinds: a curve published and withdrawn ---'
\ir ./marketdata_notification_kinds_populate.sql

\echo ''
\echo '=== Market Data Component Population Complete ==='
