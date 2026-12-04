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
 * pgTAP tests for the oresmd columns of the synthetic and reporting stores.
 *
 * A synthetic feed states the item it produces or reads by an oresmd URI, and a
 * reporting row states the item it could not read. The five columns name the
 * grammar validator in their models' Validations tables, and this file holds a
 * case per column: the check reaches the column only when the table's insert
 * trigger calls the function, so an unwired column is what these cases catch.
 *
 * The grammar itself is proved once, in marketdata_oresmd_uri_grammar_test.sql,
 * which also asserts that every rendered call in the store resolves to a
 * signature that exists.
 */

begin;
select plan(5);

select ok(
    exists (select 1 from pg_trigger t
            where t.tgname = 'ores_synthetic_fx_spot_generation_configs_insert_trg'
              and pg_get_functiondef(t.tgfoid) like '%ores_marketdata_validate_oresmd_uri_fn%'),
    'the fx spot generation config insert trigger validates oresmd_uri');

select ok(
    exists (select 1 from pg_trigger t
            where t.tgname = 'ores_synthetic_fx_vol_surface_feeds_insert_trg'
              and pg_get_functiondef(t.tgfoid) like '%ores_marketdata_validate_oresmd_uri_fn%'),
    'the fx vol surface feed insert trigger validates spot_oresmd_uri');

select ok(
    exists (select 1 from pg_trigger t
            where t.tgname = 'ores_synthetic_variance_calibration_inputs_insert_trg'
              and pg_get_functiondef(t.tgfoid) like '%ores_marketdata_validate_oresmd_uri_fn%'),
    'the variance calibration input insert trigger validates fixing_uri');

select ok(
    exists (select 1 from pg_trigger t
            where t.tgname = 'ores_reporting_report_address_market_readinesses_insert_trg'
              and pg_get_functiondef(t.tgfoid) like '%ores_marketdata_validate_oresmd_uri_fn%'),
    'the address market readiness insert trigger validates oresmd_uri');

select ok(
    exists (select 1 from pg_trigger t
            where t.tgname = 'ores_reporting_report_trade_market_gaps_insert_trg'
              and pg_get_functiondef(t.tgfoid) like '%ores_marketdata_validate_oresmd_uri_fn%'),
    'the trade market gap insert trigger validates oresmd_uri');

select * from finish();
rollback;
