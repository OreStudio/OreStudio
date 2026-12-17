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
 * pgTAP tests for the write function of calendar dates.
 *
 * =ores_refdata_calendar_dates_write_fn= stores the days of calendars in one
 * call under the replica role, so the row triggers do not run and the function
 * states their rules for the whole set. Calendar dates keep versions and
 * history, so the function also checks each row's claim. The tests assert that
 * it keeps those rules:
 *
 * - a new set is created, and the counts say so;
 * - the same set again adds no row, because an unchanged row is skipped;
 * - a changed day closes the current row and writes the next version;
 * - a row that claims to be new is refused when its key is current;
 * - a row that claims a version other than the current one is refused;
 * - a set that holds a key twice, a row whose author holds no account, column
 *   arrays of different lengths and a set over the bound are refused, and a
 *   refused set writes nothing;
 * - the replica role ends with the call;
 * - PUBLIC cannot call it.
 *
 * Run with: pg_prove -d <database> test/refdata_calendar_dates_write_test.sql
 */

begin;

select plan(15);

select set_config('app.current_tenant_id', ores_utility_system_tenant_id_fn()::text, true);

create temp table t_cal on commit drop as
select 'PGTAP-WRITE-' || substr(md5(random()::text), 1, 8) as code,
       (select username from ores_iam_accounts_tbl
        where valid_to = ores_utility_infinity_timestamp_fn()
        order by username limit 1) as author;

create temp table t_counts (action text, row_count bigint) on commit drop;

-- The days of the test calendar, each row claiming the version given.
create or replace function pg_temp.write_set(
    p_dates date[], p_business boolean[], p_versions integer[])
returns setof t_counts as $$
    select * from ores_refdata_calendar_dates_write_fn(
        p_calendar_code      => array(select (select code from t_cal) from unnest(p_dates)),
        p_tenant_id          => array(select ores_utility_system_tenant_id_fn()::text from unnest(p_dates)),
        p_date               => p_dates,
        p_version            => p_versions,
        p_is_business_day    => p_business,
        p_source             => array(select 'quantlib_computed'::text from unnest(p_dates)),
        p_modified_by        => array(select (select author from t_cal) from unnest(p_dates)),
        p_performed_by       => array(select 'system'::text from unnest(p_dates)),
        p_change_reason_code => array(select 'system.calendar_materialisation'::text from unnest(p_dates)),
        p_change_commentary  => array(select 'pgTAP'::text from unnest(p_dates)),
        p_closed_by          => array(select null::text from unnest(p_dates)));
$$ language sql;

select results_eq(
    $$select action, row_count from pg_temp.write_set(
        array['2031-01-02', '2031-01-03', '2031-01-04']::date[],
        array[true, true, false], array[0, 0, 0]) order by action$$,
    $$values ('created', 3::bigint), ('skipped', 0::bigint), ('updated', 0::bigint)$$,
    'a new set is created');

select results_eq(
    $$select version, modified_by from ores_refdata_calendar_dates_tbl
      where calendar_code = (select code from t_cal)
        and valid_to = ores_utility_infinity_timestamp_fn()
      order by date$$,
    $$select 1, author from t_cal cross join generate_series(1, 3)$$,
    'the set is the first version of its keys');

select results_eq(
    $$select action, row_count from pg_temp.write_set(
        array['2031-01-02', '2031-01-03', '2031-01-04']::date[],
        array[true, true, false], array[1, 1, 1]) order by action$$,
    $$values ('created', 0::bigint), ('skipped', 3::bigint), ('updated', 0::bigint)$$,
    'the same set again is skipped');

select results_eq(
    $$select action, row_count from pg_temp.write_set(
        array['2031-01-03']::date[], array[false], array[1]) order by action$$,
    $$values ('created', 0::bigint), ('skipped', 0::bigint), ('updated', 1::bigint)$$,
    'a changed day replaces the current row');

select results_eq(
    $$select version, is_business_day, valid_to = ores_utility_infinity_timestamp_fn()
      from ores_refdata_calendar_dates_tbl
      where calendar_code = (select code from t_cal) and date = '2031-01-03'
      order by version$$,
    $$values (1, true, false), (2, false, true)$$,
    'the replaced row is closed and the next version is current');

select throws_ok(
    $$select * from pg_temp.write_set(array['2031-01-02']::date[], array[false], array[0])$$,
    '23505',
    null,
    'a row that claims to be new is refused when its key is current');

select throws_ok(
    $$select * from pg_temp.write_set(array['2031-01-02']::date[], array[false], array[7])$$,
    'P0002',
    null,
    'a row that claims another version is refused');

select throws_ok(
    $$select * from pg_temp.write_set(
        array['2031-02-03', '2031-02-03']::date[], array[true, false], array[0, 0])$$,
    '23505',
    null,
    'a set that holds a key twice is refused');

-- A tenant that holds only service accounts is in bootstrap mode, where the
-- validator accepts any author, so a person's account makes it judge one.
insert into ores_iam_accounts_tbl (
    id, tenant_id, version, account_type, username, email, shared,
    modified_by, performed_by, change_reason_code, change_commentary
) values (
    'a2000000-0000-0000-0000-0000000000c1'::uuid, ores_utility_system_tenant_id_fn(), 0,
    'user', 'calendar_write_probe', 'calendar_write_probe@system.ores', false,
    current_user, current_user, 'system.test', 'Calendar write probe'
);

select throws_ok(
    $$select * from ores_refdata_calendar_dates_write_fn(
        p_calendar_code      => array[(select code from t_cal)],
        p_tenant_id          => array[ores_utility_system_tenant_id_fn()::text],
        p_date               => array['2031-02-04'::date],
        p_version            => array[0],
        p_is_business_day    => array[true],
        p_source             => array['quantlib_computed'],
        p_modified_by        => array['pgtap-no-such-account'],
        p_performed_by       => array['system'],
        p_change_reason_code => array['system.calendar_materialisation'],
        p_change_commentary  => array['pgTAP'],
        p_closed_by          => array[null::text])$$,
    '23503',
    null,
    'a row whose author holds no account is refused');

select throws_ok(
    $$select * from pg_temp.write_set(
        array['2031-02-05', '2031-02-06']::date[], array[true], array[0, 0])$$,
    '22023',
    null,
    'column arrays of different lengths are refused');

select throws_ok(
    $$select * from pg_temp.write_set(
        array(select d::date from generate_series(
            '2040-01-01'::date, '2040-01-01'::date + 100000, interval '1 day') d),
        array(select true from generate_series(1, 100001)),
        array(select 0 from generate_series(1, 100001)))$$,
    '54000',
    null,
    'a set over the bound is refused');

select is(
    (select count(*) from ores_refdata_calendar_dates_tbl
     where calendar_code = (select code from t_cal)),
    4::bigint,
    'a refused set writes nothing');

select is(current_setting('session_replication_role'), 'origin',
    'the replica role ends with the call');

select ok(
    not exists (
        select 1
        from pg_proc p, aclexplode(coalesce(p.proacl, acldefault('f', p.proowner))) a
        where p.proname = 'ores_refdata_calendar_dates_write_fn'
          and a.grantee = 0
          and a.privilege_type = 'EXECUTE'),
    'PUBLIC cannot call the write function');

select ok(
    (select prosecdef from pg_proc where proname = 'ores_refdata_calendar_dates_write_fn'),
    'the write function runs as its owner');

select * from finish();

rollback;
