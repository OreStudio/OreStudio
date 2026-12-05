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
 * pgTAP tests for the oresmd columns of the reporting store.
 *
 * A reporting row states the item a party could not read, by an oresmd URI. Two
 * columns hold one: the market readiness row and the trade market gap. Neither
 * table carried any validation before the grammar was wired into it, so a case
 * asserts the call the insert trigger makes, including the column.
 *
 * The grammar itself is proved once, in marketdata_oresmd_uri_grammar_test.sql,
 * which also asserts that every rendered call in the store resolves to a
 * signature that exists and hands the grammar an address column.
 */

begin;
select plan(2);

select ok(
    exists (select 1 from pg_trigger t
            where t.tgname = 'ores_reporting_report_address_market_readinesses_insert_trg'
              and pg_get_functiondef(t.tgfoid) ~
                  'ores_marketdata_validate_oresmd_uri_fn\(NEW\.tenant_id, NEW\.oresmd_uri\)'),
    'the address market readiness insert trigger validates oresmd_uri');

select ok(
    exists (select 1 from pg_trigger t
            where t.tgname = 'ores_reporting_report_trade_market_gaps_insert_trg'
              and pg_get_functiondef(t.tgfoid) ~
                  'ores_marketdata_validate_oresmd_uri_fn\(NEW\.tenant_id, NEW\.oresmd_uri\)'),
    'the trade market gap insert trigger validates oresmd_uri');

select * from finish();
rollback;
