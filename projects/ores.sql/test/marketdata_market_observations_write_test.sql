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
 * pgTAP tests for the write function of market observations.
 *
 * =ores_marketdata_market_observations_write_fn= stores a set of observations in one call
 * under the replica role, so the row triggers do not run and the function states
 * their rules for the whole set. The tests assert that it keeps those rules:
 *
 * - a new set is created, and the counts say so;
 * - the same set again adds no row, because an unchanged row is skipped;
 * - a changed value closes the current row and writes a new one;
 * - a set that holds a key twice, a row of a tenant that does not exist or is
 *   not the session's, column arrays of different lengths and a set over the
 *   bound are refused;
 * - the replica role ends with the call;
 * - PUBLIC cannot call it;
 * - a writer role cannot take the replica role itself, so its own inserts still
 *   run the triggers.
 *
 * Run with: pg_prove -d <database> test/marketdata_market_observations_write_test.sql
 */

begin;

select plan(17);

select set_config('app.current_tenant_id', ores_utility_system_tenant_id_fn()::text, true);

create temp table t_party on commit drop as
select ores_iam_account_parties_system_party_id_fn(ores_utility_system_tenant_id_fn()) as id;

create temp table t_series on commit drop as
select '00000000-0000-0000-0000-0000000fb001'::uuid as id;

create temp table t_point on commit drop as
select 'oresmd://fx/EUR?type=quote&instrument=fx_option&quote=rate_lnvol&ccy=USD&expiry=1M&strike_label=ATM'::text as uri;

create temp table t_feed on commit drop as
select '00000000-0000-0000-0000-0000000fb002'::uuid as id;

create temp table t_counts (action text, row_count bigint) on commit drop;

create or replace function pg_temp.write_set(p_values text[], p_dates date[])
returns setof t_counts as $$
    select * from ores_marketdata_market_observations_write_fn(
        p_id          => array(select gen_random_uuid() from unnest(p_values)),
        p_tenant_id   => array(select ores_utility_system_tenant_id_fn() from unnest(p_values)),
        p_party_id    => array(select (select id from t_party) from unnest(p_values)),
        p_series_id   => array(select (select id from t_series) from unnest(p_values)),
        p_observation_datetime => array(select d::timestamptz from unnest(p_dates) d),
        p_oresmd_uri  => array(select (select uri from t_point) from unnest(p_values)),
        p_value       => p_values,
        p_source      => array(select null::text from unnest(p_values)),
        p_feed_id     => array(select (select id from t_feed) from unnest(p_values)));
$$ language sql;

select results_eq(
    $$select action, row_count from pg_temp.write_set(
        array['1.0', '2.0', '3.0'],
        array['2026-01-02', '2026-01-05', '2026-01-06']::date[]) order by action$$,
    $$values ('created', 3::bigint), ('skipped', 0::bigint), ('updated', 0::bigint)$$,
    'a new set is created');

select is(
    (select count(*) from ores_marketdata_market_observations_tbl
     where series_id = (select id from t_series)
       and valid_to = ores_utility_infinity_timestamp_fn()),
    3::bigint,
    'the set is the current rows of its keys');

select results_eq(
    $$select action, row_count from pg_temp.write_set(
        array['1.0', '2.0', '3.0'],
        array['2026-01-02', '2026-01-05', '2026-01-06']::date[]) order by action$$,
    $$values ('created', 0::bigint), ('skipped', 3::bigint), ('updated', 0::bigint)$$,
    'the same set again is skipped');

-- The close is stamped with the transaction's time, as the insert trigger
-- stamps it, so the earlier rows must look older than this transaction for the
-- change to close them.
update ores_marketdata_market_observations_tbl
set valid_from = valid_from - interval '1 hour'
where series_id = (select id from t_series);

select results_eq(
    $$select action, row_count from pg_temp.write_set(
        array['1.5'], array['2026-01-02']::date[]) order by action$$,
    $$values ('created', 0::bigint), ('skipped', 0::bigint), ('updated', 1::bigint)$$,
    'a changed value replaces the current row');

select results_eq(
    $$select value, valid_to = ores_utility_infinity_timestamp_fn()
      from ores_marketdata_market_observations_tbl
      where series_id = (select id from t_series) and observation_datetime = '2026-01-02'::timestamptz
      order by valid_to$$,
    $$values ('1.0', false), ('1.5', true)$$,
    'the replaced row is closed and kept as history');

select throws_ok(
    $$select * from pg_temp.write_set(
        array['4.0', '4.1'], array['2026-02-02', '2026-02-02']::date[])$$,
    '23505',
    null,
    'a set that holds a key twice is refused');

select throws_ok(
    $$select * from ores_marketdata_market_observations_write_fn(
        p_id          => array[gen_random_uuid()],
        p_tenant_id   => array['00000000-0000-0000-0000-0000000fb0ee'::uuid],
        p_party_id    => array[(select id from t_party)],
        p_series_id   => array[(select id from t_series)],
        p_observation_datetime => array['2026-03-02'::timestamptz],
        p_oresmd_uri  => array[(select uri from t_point)],
        p_value       => array['5.0'],
        p_source      => array[null::text],
        p_feed_id     => array[(select id from t_feed)])$$,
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
        format($$select * from ores_marketdata_market_observations_write_fn(
            p_id          => array[gen_random_uuid()],
            p_tenant_id   => array[%L::uuid],
            p_party_id    => array[(select id from t_party)],
            p_series_id   => array[(select id from t_series)],
            p_observation_datetime => array['2026-03-02'::timestamptz],
            p_oresmd_uri  => array[(select uri from t_point)],
            p_value       => array['5.0'],
            p_source      => array[null::text],
            p_feed_id     => array[(select id from t_feed)])$$, (select id from t_other)),
        '42501',
        null,
        'a row of another tenant is refused')
else
    skip('no second tenant is provisioned', 1)
end;

select throws_ok(
    $$select * from ores_marketdata_market_observations_write_fn(
        p_id          => array[gen_random_uuid(), gen_random_uuid()],
        p_tenant_id   => array[ores_utility_system_tenant_id_fn()],
        p_party_id    => array[(select id from t_party)],
        p_series_id   => array[(select id from t_series)],
        p_observation_datetime => array['2026-03-03'::timestamptz],
        p_oresmd_uri  => array[(select uri from t_point)],
        p_value       => array['6.0'],
        p_source      => array[null::text],
        p_feed_id     => array[(select id from t_feed)])$$,
    '22023',
    null,
    'column arrays of different lengths are refused');

select throws_ok(
    $$select * from ores_marketdata_market_observations_write_fn(
        p_id          => array_fill(ores_utility_nil_uuid_fn(), array[100001]),
        p_tenant_id   => array[]::uuid[],
        p_party_id    => array[]::uuid[],
        p_series_id   => array[]::uuid[],
        p_observation_datetime => array[]::timestamptz[],
        p_oresmd_uri  => array[]::text[],
        p_value       => array[]::text[],
        p_source      => array[]::text[],
        p_feed_id     => array[]::uuid[])$$,
    '54000',
    null,
    'a set over the bound is refused');

select is(
    (select count(*) from ores_marketdata_market_observations_tbl
     where series_id = (select id from t_series)),
    4::bigint,
    'a refused set writes nothing');

select is(current_setting('session_replication_role'), 'origin',
    'the replica role ends with the call');

select is(
    (select count(*) from ores_marketdata_market_observations_write_fn(
        p_id => array[]::uuid[], p_tenant_id => array[]::uuid[],
        p_party_id => array[]::uuid[], p_series_id => array[]::uuid[],
        p_observation_datetime => array[]::timestamptz[], p_oresmd_uri => array[]::text[],
        p_value => array[]::text[], p_source => array[]::text[], p_feed_id => array[]::uuid[])),
    0::bigint,
    'an empty set writes nothing and counts nothing');

select ok(
    not exists (
        select 1
        from pg_proc p, aclexplode(coalesce(p.proacl, acldefault('f', p.proowner))) a
        where p.proname = 'ores_marketdata_market_observations_write_fn'
          and a.grantee = 0
          and a.privilege_type = 'EXECUTE'),
    'PUBLIC cannot call the write function');

select ok(
    (select prosecdef from pg_proc where proname = 'ores_marketdata_market_observations_write_fn'),
    'the write function runs as its owner');

-- The tests run as a writer role, which may call the function and may not take
-- the replica role itself, so a write of its own still runs the triggers.
select throws_ok(
    $$set session_replication_role = replica$$,
    '42501',
    null,
    'a writer role cannot set the replica role');

insert into ores_marketdata_market_observations_tbl (
    id, tenant_id, party_id, series_id, observation_datetime, oresmd_uri, value, source, feed_id,
    valid_from, valid_to)
select gen_random_uuid(), ores_utility_system_tenant_id_fn(), (select id from t_party),
       (select id from t_series), '2026-04-01', (select uri from t_point), '7.0', null,
       (select id from t_feed), '2000-01-01', ores_utility_infinity_timestamp_fn();

select is(
    (select valid_from from ores_marketdata_market_observations_tbl
     where series_id = (select id from t_series) and observation_datetime = '2026-04-01'::timestamptz),
    current_timestamp,
    'a direct insert by a writer role still runs the insert trigger');

select * from finish();

rollback;
