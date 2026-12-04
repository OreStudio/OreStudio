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
 * pgTAP tests for the oresmd columns of the reference data store.
 *
 * Reference data states the conventions a market datum is read under, and each
 * convention row names the item it belongs to by an oresmd URI. Every one of the
 * twenty-three columns names the grammar validator in its model's Validations
 * table, and this file holds a case per column: the check reaches the column
 * only when the table's insert trigger calls the function, so the absence of the
 * wiring is what these cases catch.
 *
 * The grammar itself is proved once, in marketdata_oresmd_uri_grammar_test.sql,
 * because one function serves every column of every component.
 */

begin;
select plan(23);

select ok(
    exists (select 1 from pg_trigger t
            where t.tgname = 'ores_refdata_average_ois_conventions_insert_trg'
              and pg_get_functiondef(t.tgfoid) like '%ores_marketdata_validate_oresmd_uri_fn%'),
    'the average_ois_conventions insert trigger validates oresmd_uri');

select ok(
    exists (select 1 from pg_trigger t
            where t.tgname = 'ores_refdata_bma_basis_swap_conventions_insert_trg'
              and pg_get_functiondef(t.tgfoid) like '%ores_marketdata_validate_oresmd_uri_fn%'),
    'the bma_basis_swap_conventions insert trigger validates oresmd_uri');

select ok(
    exists (select 1 from pg_trigger t
            where t.tgname = 'ores_refdata_bond_yield_conventions_insert_trg'
              and pg_get_functiondef(t.tgfoid) like '%ores_marketdata_validate_oresmd_uri_fn%'),
    'the bond_yield_conventions insert trigger validates oresmd_uri');

select ok(
    exists (select 1 from pg_trigger t
            where t.tgname = 'ores_refdata_cds_conventions_insert_trg'
              and pg_get_functiondef(t.tgfoid) like '%ores_marketdata_validate_oresmd_uri_fn%'),
    'the cds_conventions insert trigger validates oresmd_uri');

select ok(
    exists (select 1 from pg_trigger t
            where t.tgname = 'ores_refdata_cms_spread_option_conventions_insert_trg'
              and pg_get_functiondef(t.tgfoid) like '%ores_marketdata_validate_oresmd_uri_fn%'),
    'the cms_spread_option_conventions insert trigger validates oresmd_uri');

select ok(
    exists (select 1 from pg_trigger t
            where t.tgname = 'ores_refdata_commodity_forward_conventions_insert_trg'
              and pg_get_functiondef(t.tgfoid) like '%ores_marketdata_validate_oresmd_uri_fn%'),
    'the commodity_forward_conventions insert trigger validates oresmd_uri');

select ok(
    exists (select 1 from pg_trigger t
            where t.tgname = 'ores_refdata_conventions_insert_trg'
              and pg_get_functiondef(t.tgfoid) like '%ores_marketdata_validate_oresmd_uri_fn%'),
    'the conventions insert trigger validates oresmd_uri');

select ok(
    exists (select 1 from pg_trigger t
            where t.tgname = 'ores_refdata_currency_pair_conventions_insert_trg'
              and pg_get_functiondef(t.tgfoid) like '%ores_marketdata_validate_oresmd_uri_fn%'),
    'the currency_pair_conventions insert trigger validates oresmd_uri');

select ok(
    exists (select 1 from pg_trigger t
            where t.tgname = 'ores_refdata_deposit_conventions_insert_trg'
              and pg_get_functiondef(t.tgfoid) like '%ores_marketdata_validate_oresmd_uri_fn%'),
    'the deposit_conventions insert trigger validates oresmd_uri');

select ok(
    exists (select 1 from pg_trigger t
            where t.tgname = 'ores_refdata_fra_conventions_insert_trg'
              and pg_get_functiondef(t.tgfoid) like '%ores_marketdata_validate_oresmd_uri_fn%'),
    'the fra_conventions insert trigger validates oresmd_uri');

select ok(
    exists (select 1 from pg_trigger t
            where t.tgname = 'ores_refdata_future_conventions_insert_trg'
              and pg_get_functiondef(t.tgfoid) like '%ores_marketdata_validate_oresmd_uri_fn%'),
    'the future_conventions insert trigger validates oresmd_uri');

select ok(
    exists (select 1 from pg_trigger t
            where t.tgname = 'ores_refdata_fx_option_conventions_insert_trg'
              and pg_get_functiondef(t.tgfoid) like '%ores_marketdata_validate_oresmd_uri_fn%'),
    'the fx_option_conventions insert trigger validates oresmd_uri');

select ok(
    exists (select 1 from pg_trigger t
            where t.tgname = 'ores_refdata_ibor_index_conventions_insert_trg'
              and pg_get_functiondef(t.tgfoid) like '%ores_marketdata_validate_oresmd_uri_fn%'),
    'the ibor_index_conventions insert trigger validates oresmd_uri');

select ok(
    exists (select 1 from pg_trigger t
            where t.tgname = 'ores_refdata_inflation_swap_conventions_insert_trg'
              and pg_get_functiondef(t.tgfoid) like '%ores_marketdata_validate_oresmd_uri_fn%'),
    'the inflation_swap_conventions insert trigger validates oresmd_uri');

select ok(
    exists (select 1 from pg_trigger t
            where t.tgname = 'ores_refdata_intraday_power_load_conventions_insert_trg'
              and pg_get_functiondef(t.tgfoid) like '%ores_marketdata_validate_oresmd_uri_fn%'),
    'the intraday_power_load_conventions insert trigger validates oresmd_uri');

select ok(
    exists (select 1 from pg_trigger t
            where t.tgname = 'ores_refdata_ois_conventions_insert_trg'
              and pg_get_functiondef(t.tgfoid) like '%ores_marketdata_validate_oresmd_uri_fn%'),
    'the ois_conventions insert trigger validates oresmd_uri');

select ok(
    exists (select 1 from pg_trigger t
            where t.tgname = 'ores_refdata_overnight_index_conventions_insert_trg'
              and pg_get_functiondef(t.tgfoid) like '%ores_marketdata_validate_oresmd_uri_fn%'),
    'the overnight_index_conventions insert trigger validates oresmd_uri');

select ok(
    exists (select 1 from pg_trigger t
            where t.tgname = 'ores_refdata_swap_conventions_insert_trg'
              and pg_get_functiondef(t.tgfoid) like '%ores_marketdata_validate_oresmd_uri_fn%'),
    'the swap_conventions insert trigger validates oresmd_uri');

select ok(
    exists (select 1 from pg_trigger t
            where t.tgname = 'ores_refdata_swap_index_conventions_insert_trg'
              and pg_get_functiondef(t.tgfoid) like '%ores_marketdata_validate_oresmd_uri_fn%'),
    'the swap_index_conventions insert trigger validates oresmd_uri');

select ok(
    exists (select 1 from pg_trigger t
            where t.tgname = 'ores_refdata_tenor_basis_two_swap_conventions_insert_trg'
              and pg_get_functiondef(t.tgfoid) like '%ores_marketdata_validate_oresmd_uri_fn%'),
    'the tenor_basis_two_swap_conventions insert trigger validates oresmd_uri');

select ok(
    exists (select 1 from pg_trigger t
            where t.tgname = 'ores_refdata_tenor_conventions_insert_trg'
              and pg_get_functiondef(t.tgfoid) like '%ores_marketdata_validate_oresmd_uri_fn%'),
    'the tenor_conventions insert trigger validates oresmd_uri');

select ok(
    exists (select 1 from pg_trigger t
            where t.tgname = 'ores_refdata_zero_conventions_insert_trg'
              and pg_get_functiondef(t.tgfoid) like '%ores_marketdata_validate_oresmd_uri_fn%'),
    'the zero_conventions insert trigger validates oresmd_uri');

select ok(
    exists (select 1 from pg_trigger t
            where t.tgname = 'ores_refdata_zero_inflation_index_conventions_insert_trg'
              and pg_get_functiondef(t.tgfoid) like '%ores_marketdata_validate_oresmd_uri_fn%'),
    'the zero_inflation_index_conventions insert trigger validates oresmd_uri');

select * from finish();
rollback;
