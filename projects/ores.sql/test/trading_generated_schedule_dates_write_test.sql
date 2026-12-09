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
 * pgTAP tests for the write function of generated schedule dates.
 *
 * =ores_trading_generated_schedule_dates_write_fn= stores the dates of a run of
 * the schedule generation in one call under the replica role, so the row
 * triggers do not run and the function states their rules for the whole set.
 * The tests assert that it keeps those rules:
 *
 * - a new set is created, and the counts say so;
 * - the same set again adds no row, because an unchanged row is skipped;
 * - a changed date closes the current row and writes a new one;
 * - a set that holds a key twice, a row of a tenant that does not exist or is
 *   not the session's, column arrays of different lengths and a set over the
 *   bound are refused;
 * - the replica role ends with the call;
 * - PUBLIC cannot call it;
 * - a direct insert by a writer role still runs the insert trigger.
 *
 * The function checks no trade, so the cases name a trade that does not exist.
 *
 * Run with: pg_prove -d <database> test/trading_generated_schedule_dates_write_test.sql
 */

begin;

select plan(16);

select set_config('app.current_tenant_id', ores_utility_system_tenant_id_fn()::text, true);

create temp table t_trade on commit drop as
select '00000000-0000-0000-0000-0000000fd100'::uuid as id;

create temp table t_counts (action text, row_count bigint) on commit drop;

-- One fixing schedule of the first swap leg of the trade: the dates in order.
create or replace function pg_temp.write_set(p_sequences integer[], p_dates date[])
returns setof t_counts as $$
    select * from ores_trading_generated_schedule_dates_write_fn(
        p_id              => array(select gen_random_uuid() from unnest(p_dates)),
        p_tenant_id       => array(select ores_utility_system_tenant_id_fn() from unnest(p_dates)),
        p_trade_id        => array(select (select id from t_trade) from unnest(p_dates)),
        p_owner_role      => array(select 'swap'::text from unnest(p_dates)),
        p_owner_number    => array(select 1 from unnest(p_dates)),
        p_generated_kind  => array(select 'fixing_dates'::text from unnest(p_dates)),
        p_sequence_number => p_sequences,
        p_schedule_date   => p_dates,
        p_is_regular      => array(select null::boolean from unnest(p_dates)));
$$ language sql;

select results_eq(
    $$select action, row_count from pg_temp.write_set(
        array[1, 2, 3],
        array['2031-01-02', '2031-04-02', '2031-07-02']::date[]) order by action$$,
    $$values ('created', 3::bigint), ('skipped', 0::bigint), ('updated', 0::bigint)$$,
    'a new set is created');

select is(
    (select count(*) from ores_trading_generated_schedule_dates_tbl
     where trade_id = (select id from t_trade)
       and valid_to = ores_utility_infinity_timestamp_fn()),
    3::bigint,
    'the set is the current rows of its keys');

select results_eq(
    $$select action, row_count from pg_temp.write_set(
        array[1, 2, 3],
        array['2031-01-02', '2031-04-02', '2031-07-02']::date[]) order by action$$,
    $$values ('created', 0::bigint), ('skipped', 3::bigint), ('updated', 0::bigint)$$,
    'the same set again is skipped');

-- The close is stamped with the transaction's time, as the insert trigger
-- stamps it, so the earlier rows must look older than this transaction for the
-- change to close them.
update ores_trading_generated_schedule_dates_tbl
set valid_from = valid_from - interval '1 hour'
where trade_id = (select id from t_trade);

select results_eq(
    $$select action, row_count from pg_temp.write_set(
        array[2], array['2031-04-03']::date[]) order by action$$,
    $$values ('created', 0::bigint), ('skipped', 0::bigint), ('updated', 1::bigint)$$,
    'a changed date replaces the current row');

select results_eq(
    $$select schedule_date, valid_to = ores_utility_infinity_timestamp_fn()
      from ores_trading_generated_schedule_dates_tbl
      where trade_id = (select id from t_trade) and sequence_number = 2
      order by valid_to$$,
    $$values ('2031-04-02'::date, false), ('2031-04-03'::date, true)$$,
    'the replaced row is closed and kept as history');

select throws_ok(
    $$select * from pg_temp.write_set(
        array[4, 4], array['2031-10-02', '2031-10-03']::date[])$$,
    '23505',
    null,
    'a set that holds a key twice is refused');

select throws_ok(
    $$select * from ores_trading_generated_schedule_dates_write_fn(
        p_id              => array[gen_random_uuid()],
        p_tenant_id       => array['00000000-0000-0000-0000-0000000fd0ee'::uuid],
        p_trade_id        => array[(select id from t_trade)],
        p_owner_role      => array['swap'],
        p_owner_number    => array[1],
        p_generated_kind  => array['fixing_dates'],
        p_sequence_number => array[5],
        p_schedule_date   => array['2032-01-02'::date],
        p_is_regular      => array[null::boolean])$$,
    '23503',
    null,
    'a row of a tenant that does not exist is refused');

-- Another tenant exists once one is provisioned. The session is the system
-- tenant's, so a row of that tenant is outside the policy the function states.
create temp table t_other on commit drop as
select id from ores_iam_tenants_tbl
where id <> ores_utility_system_tenant_id_fn()
  and valid_to = ores_utility_infinity_timestamp_fn()
  and status = 'active'
order by id
limit 1;

select case when exists (select 1 from t_other) then
    throws_ok(
        format($$select * from ores_trading_generated_schedule_dates_write_fn(
            p_id              => array[gen_random_uuid()],
            p_tenant_id       => array[%L::uuid],
            p_trade_id        => array[(select id from t_trade)],
            p_owner_role      => array['swap'],
            p_owner_number    => array[1],
            p_generated_kind  => array['fixing_dates'],
            p_sequence_number => array[5],
            p_schedule_date   => array['2032-01-02'::date],
            p_is_regular      => array[null::boolean])$$, (select id from t_other)),
        '42501',
        null,
        'a row of another tenant is refused')
else
    skip('no second tenant is provisioned', 1)
end;

select throws_ok(
    $$select * from ores_trading_generated_schedule_dates_write_fn(
        p_id              => array[gen_random_uuid(), gen_random_uuid()],
        p_tenant_id       => array[ores_utility_system_tenant_id_fn()],
        p_trade_id        => array[(select id from t_trade)],
        p_owner_role      => array['swap'],
        p_owner_number    => array[1],
        p_generated_kind  => array['fixing_dates'],
        p_sequence_number => array[5],
        p_schedule_date   => array['2032-01-02'::date],
        p_is_regular      => array[null::boolean])$$,
    '22023',
    null,
    'column arrays of different lengths are refused');

select throws_ok(
    $$select * from ores_trading_generated_schedule_dates_write_fn(
        p_id              => array_fill(ores_utility_nil_uuid_fn(), array[100001]),
        p_tenant_id       => array[]::uuid[],
        p_trade_id        => array[]::uuid[],
        p_owner_role      => array[]::text[],
        p_owner_number    => array[]::integer[],
        p_generated_kind  => array[]::text[],
        p_sequence_number => array[]::integer[],
        p_schedule_date   => array[]::date[],
        p_is_regular      => array[]::boolean[])$$,
    '54000',
    null,
    'a set over the bound is refused');

select is(
    (select count(*) from ores_trading_generated_schedule_dates_tbl
     where trade_id = (select id from t_trade)),
    4::bigint,
    'a refused set writes nothing');

select is(current_setting('session_replication_role'), 'origin',
    'the replica role ends with the call');

select is(
    (select count(*) from ores_trading_generated_schedule_dates_write_fn(
        p_id => array[]::uuid[], p_tenant_id => array[]::uuid[],
        p_trade_id => array[]::uuid[], p_owner_role => array[]::text[],
        p_owner_number => array[]::integer[], p_generated_kind => array[]::text[],
        p_sequence_number => array[]::integer[], p_schedule_date => array[]::date[],
        p_is_regular => array[]::boolean[])),
    0::bigint,
    'an empty set writes nothing and counts nothing');

select ok(
    not exists (
        select 1
        from pg_proc p, aclexplode(coalesce(p.proacl, acldefault('f', p.proowner))) a
        where p.proname = 'ores_trading_generated_schedule_dates_write_fn'
          and a.grantee = 0
          and a.privilege_type = 'EXECUTE'),
    'PUBLIC cannot call the write function');

select ok(
    (select prosecdef from pg_proc
     where proname = 'ores_trading_generated_schedule_dates_write_fn'),
    'the write function runs as its owner');

-- The tests run as a writer role, which may call the function and may not take
-- the replica role itself, so a write of its own still runs the triggers.
insert into ores_trading_generated_schedule_dates_tbl (
    id, tenant_id, trade_id, owner_role, owner_number, generated_kind, sequence_number,
    schedule_date, valid_from, valid_to)
select gen_random_uuid(), ores_utility_system_tenant_id_fn(), (select id from t_trade),
       'swap', 1, 'fixing_dates', 9, '2033-01-03', '2000-01-01',
       ores_utility_infinity_timestamp_fn();

select is(
    (select valid_from from ores_trading_generated_schedule_dates_tbl
     where trade_id = (select id from t_trade) and sequence_number = 9),
    current_timestamp,
    'a direct insert by a writer role still runs the insert trigger');

select * from finish();

rollback;
