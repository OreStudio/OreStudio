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
 * pgTAP tests for the market data a set of trades names.
 *
 * Tests cover:
 * - A leg's index address is a requirement of its trade, named by its column
 * - An FX average forward requires the FX fixing it averages over
 * - A leg with no index states no requirement
 * - A trade outside the set states none
 * - A read before the leg was written finds none
 * - Every column the function names can be read
 * - Every trade column named for an index is one the function reads
 *
 * Run with: pg_prove -d <database> test/trading_market_references_test.sql
 */

begin;

select plan(8);

select set_config('app.current_tenant_id', ores_utility_system_tenant_id_fn()::text, true);

create temp table t_ctx on commit drop as
select (select id from ores_refdata_parties_tbl
        where tenant_id = ores_utility_system_tenant_id_fn() and short_code = 'system_party'
          and valid_to = ores_utility_infinity_timestamp_fn()) as party_id,
       now() - interval '1 second' as before_booking;

select set_config('app.current_party_id', (select party_id from t_ctx)::text, true);
select set_config('app.visible_party_ids', '{' || (select party_id from t_ctx)::text || '}', true);

create or replace function pg_temp.book_leg(p_trade uuid, p_activity uuid,
    p_leg_type text, p_index text)
returns void as $$
    insert into ores_trading_trades_tbl (id, tenant_id, party_id, trade_type,
        counterparty_scope, booking_nature, entry_channel, origin,
        external_version, modified_by, performed_by, change_reason_code, change_commentary)
    select p_trade, ores_utility_system_tenant_id_fn(), party_id, 'Swap',
        'intra_entity', 'actual', 'manual', 'api', 0,
        current_user, current_user, 'system.new_record', 'Market references pgTAP fixture'
    from t_ctx;

    insert into ores_trading_trade_activities_tbl (id, tenant_id, party_id,
        activity_type_code, actor, occurred_at, comment,
        modified_by, performed_by, change_reason_code, change_commentary)
    select p_activity, ores_utility_system_tenant_id_fn(), party_id,
        'new_booking', current_user, now(), 'booked by test',
        current_user, current_user, 'system.new_record', 'Market references pgTAP fixture'
    from t_ctx;

    insert into ores_trading_swap_legs_tbl (trade_id, tenant_id, version, party_id,
        trade_activity_id, leg_number, leg_type_code, currency, floating_index_code,
        modified_by, performed_by, change_reason_code, change_commentary)
    select p_trade, ores_utility_system_tenant_id_fn(), 0, party_id,
        p_activity, 1, p_leg_type, 'GBP', p_index,
        current_user, current_user, 'system.new_record', 'Market references pgTAP fixture'
    from t_ctx;
$$ language sql;

create or replace function pg_temp.book_fx_average(p_trade uuid, p_activity uuid, p_index text)
returns void as $$
    insert into ores_trading_trades_tbl (id, tenant_id, party_id, trade_type,
        counterparty_scope, booking_nature, entry_channel, origin,
        external_version, modified_by, performed_by, change_reason_code, change_commentary)
    select p_trade, ores_utility_system_tenant_id_fn(), party_id, 'FxAverageForward',
        'intra_entity', 'actual', 'manual', 'api', 0,
        current_user, current_user, 'system.new_record', 'Market references pgTAP fixture'
    from t_ctx;

    insert into ores_trading_trade_activities_tbl (id, tenant_id, party_id,
        activity_type_code, actor, occurred_at, comment,
        modified_by, performed_by, change_reason_code, change_commentary)
    select p_activity, ores_utility_system_tenant_id_fn(), party_id,
        'new_booking', current_user, now(), 'booked by test',
        current_user, current_user, 'system.new_record', 'Market references pgTAP fixture'
    from t_ctx;

    insert into ores_trading_fx_asian_forward_instruments_tbl (trade_id, tenant_id, version,
        trade_type_code, party_id, trade_activity_id, fx_index,
        modified_by, performed_by, change_reason_code, change_commentary)
    select p_trade, ores_utility_system_tenant_id_fn(), 0, 'FxAverageForward', party_id,
        p_activity, p_index,
        current_user, current_user, 'system.new_record', 'Market references pgTAP fixture'
    from t_ctx;
$$ language sql;

select pg_temp.book_leg('00000000-0000-0000-0000-0000000e1001', '00000000-0000-0000-0000-0000000e2001',
    'Floating', 'oresmd://ir/GBP?type=fixing&index=ibor&name=SONIA');
select pg_temp.book_leg('00000000-0000-0000-0000-0000000e1002', '00000000-0000-0000-0000-0000000e2002',
    'Fixed', null);
select pg_temp.book_leg('00000000-0000-0000-0000-0000000e1003', '00000000-0000-0000-0000-0000000e2003',
    'Floating', 'oresmd://ir/EUR?type=fixing&index=ibor&name=ESTR');

select pg_temp.book_fx_average('00000000-0000-0000-0000-0000000e1004',
    '00000000-0000-0000-0000-0000000e2004',
    'oresmd://fx/GBP?type=fixing&index=fx&source=WMR1600LON&ccy=USD');

select results_eq(
    $$select trade_id, oresmd_uri, source
      from ores_trading_market_references_fn(ores_utility_system_tenant_id_fn(),
          array['00000000-0000-0000-0000-0000000e1001']::uuid[])$$,
    $$values ('00000000-0000-0000-0000-0000000e1001'::uuid,
              'oresmd://ir/GBP?type=fixing&index=ibor&name=SONIA'::text,
              'ores_trading_swap_legs_tbl.floating_index_code'::text)$$,
    'a floating leg requires the index its address names, from the column that holds it');

select is_empty(
    $$select 1 from ores_trading_market_references_fn(ores_utility_system_tenant_id_fn(),
          array['00000000-0000-0000-0000-0000000e1002']::uuid[])$$,
    'a fixed leg requires no index');

select is(
    (select count(*)::int from ores_trading_market_references_fn(ores_utility_system_tenant_id_fn(),
         array['00000000-0000-0000-0000-0000000e1001', '00000000-0000-0000-0000-0000000e1002']::uuid[])
     where oresmd_uri like '%name=ESTR%'),
    0,
    'a trade outside the set states none of its requirements');

select is_empty(
    format($$select 1 from ores_trading_market_references_fn(ores_utility_system_tenant_id_fn(),
          array['00000000-0000-0000-0000-0000000e1001']::uuid[], %L::timestamptz)$$,
          (select before_booking from t_ctx)),
    'a read before the leg was written finds no requirement');

select lives_ok(
    $$select * from ores_trading_market_references_fn(ores_utility_system_tenant_id_fn(),
          array[gen_random_uuid()])$$,
    'every table and column the function names exists and reads as text');

select results_eq(
    $$select trade_id, oresmd_uri, source
      from ores_trading_market_references_fn(ores_utility_system_tenant_id_fn(),
          array['00000000-0000-0000-0000-0000000e1004']::uuid[])$$,
    $$values ('00000000-0000-0000-0000-0000000e1004'::uuid,
              'oresmd://fx/GBP?type=fixing&index=fx&source=WMR1600LON&ccy=USD'::text,
              'ores_trading_fx_asian_forward_instruments_tbl.fx_index'::text)$$,
    'an FX average forward requires the FX fixing it averages over');

-- A column named for an index holds a fixing the trade needs, so the function
-- must read it. The exceptions hold no address: a quantity, a term and a
-- script variable. The bond issue tables are keyed by issue, not by trade.
-- The match is on the name, so an address column whose name holds no "index",
-- such as an underlying or a credit curve, is not checked here.
select is_empty(
    $$select c.table_name::text, c.column_name::text
      from information_schema.columns c
      where c.table_schema = current_schema()
        and c.table_name like 'ores_trading_%_tbl'
        and c.column_name like '%index%'
        and c.data_type = 'text'
        and (c.table_name, c.column_name) not in (
            ('ores_trading_composite_instruments_tbl', 'underlying_index_quantity'),
            ('ores_trading_index_cds_option_instruments_tbl', 'index_term'),
            ('ores_trading_script_calibrations_tbl', 'index_variable'))
        and c.table_name not like 'ores_trading_bond_issue_%'
      except
      select table_name, column_name from ores_trading_market_reference_columns_fn()$$,
    'every trade column named for an index is one the function reads');

-- A column named for an underlying holds the address of the underlying's
-- fixings or quotes, so the function must read it too. The bond issue tables
-- are keyed by issue, not by trade.
select is_empty(
    $$select c.table_name::text, c.column_name::text
      from information_schema.columns c
      where c.table_schema = current_schema()
        and c.table_name like 'ores_trading_%_tbl'
        and c.column_name ~ '(^|_)underlying[0-9]?(_name|_code)?$'
        and c.data_type = 'text'
        and c.table_name not like 'ores_trading_bond_issue_%'
      except
      select table_name, column_name from ores_trading_market_reference_columns_fn()$$,
    'every trade column named for an underlying is one the function reads');

select * from finish();

rollback;
