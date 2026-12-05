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
 * pgTAP tests for the oresmd columns of the synthetic store.
 *
 * A synthetic feed states the item it produces or reads by an oresmd URI. Three
 * columns hold one, and each names the grammar validator in its model's
 * Validations table. A case asserts the call its table's insert trigger makes,
 * including the column, so an unwired table and a trigger that names the
 * validator while passing it the wrong column are both caught.
 *
 * The grammar itself is proved once, in marketdata_oresmd_uri_grammar_test.sql,
 * which also asserts that every rendered call in the store resolves to a
 * signature that exists and hands the grammar an address column.
 */

begin;
select plan(3);

select ok(
    exists (select 1 from pg_trigger t
            where t.tgname = 'ores_synthetic_fx_spot_generation_configs_insert_trg'
              and pg_get_functiondef(t.tgfoid) ~
                  'ores_marketdata_validate_oresmd_uri_fn\(NEW\.tenant_id, NEW\.oresmd_uri\)'),
    'the fx spot generation config insert trigger validates oresmd_uri');

select ok(
    exists (select 1 from pg_trigger t
            where t.tgname = 'ores_synthetic_fx_vol_surface_feeds_insert_trg'
              and pg_get_functiondef(t.tgfoid) ~
                  'ores_marketdata_validate_oresmd_uri_fn\(NEW\.tenant_id, NEW\.spot_oresmd_uri\)'),
    'the fx vol surface feed insert trigger validates spot_oresmd_uri');

select ok(
    exists (select 1 from pg_trigger t
            where t.tgname = 'ores_synthetic_variance_calibration_inputs_insert_trg'
              and pg_get_functiondef(t.tgfoid) ~
                  'ores_marketdata_validate_oresmd_uri_fn\(NEW\.tenant_id, NEW\.fixing_uri\)'),
    'the variance calibration input insert trigger validates fixing_uri');

select * from finish();
rollback;
