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
 * pgTAP tests for the history guard of calendar dates.
 *
 * Calendar dates carry no exclusion constraint on their validity ranges. A
 * trigger lets an update close a current row and nothing else, so the history
 * stays append-only and two rows of a day cannot overlap. The tests assert:
 *
 * - the table has no exclusion constraint;
 * - a write over a current day closes it and writes the next version;
 * - a delete closes the current day;
 * - an update of a closed row, of a row's start, of its key or of any other
 *   column is refused.
 *
 * Run with: pg_prove -d <database> test/refdata_calendar_dates_history_guard_test.sql
 */

begin;

select plan(8);

select set_config('app.current_tenant_id', ores_utility_system_tenant_id_fn()::text, true);

create temp table t_cal on commit drop as
select 'PGTAP-GUARD-' || substr(md5(random()::text), 1, 8) as code,
       (select username from ores_iam_accounts_tbl
        where valid_to = ores_utility_infinity_timestamp_fn()
        order by username limit 1) as author;

create or replace function pg_temp.write_day(p_date date, p_business boolean, p_version integer)
returns void as $$
    insert into ores_refdata_calendar_dates_tbl (
        calendar_code, tenant_id, date, version, is_business_day, source,
        modified_by, performed_by, change_reason_code, change_commentary,
        valid_from, valid_to)
    values ((select code from t_cal), ores_utility_system_tenant_id_fn(), p_date,
            p_version, p_business, 'quantlib_computed', (select author from t_cal),
            'system', 'system.calendar_materialisation', 'pgTAP',
            clock_timestamp(), ores_utility_infinity_timestamp_fn());
$$ language sql;

select is(
    (select count(*) from pg_constraint
     where conrelid = 'ores_refdata_calendar_dates_tbl'::regclass and contype = 'x'),
    0::bigint,
    'the calendar dates carry no exclusion constraint');

select pg_temp.write_day('2031-02-03', true, 0);

select lives_ok(
    $$select pg_temp.write_day('2031-02-03', false, 1)$$,
    'a write over a current day closes it');

select results_eq(
    $$select version, valid_to = ores_utility_infinity_timestamp_fn()
      from ores_refdata_calendar_dates_tbl
      where calendar_code = (select code from t_cal) and date = '2031-02-03'
      order by version$$,
    $$values (1, false), (2, true)$$,
    'the closed day keeps version 1 and the current day is version 2');

select pg_temp.write_day('2031-02-04', true, 0);

select lives_ok(
    $$delete from ores_refdata_calendar_dates_tbl
      where calendar_code = (select code from t_cal) and date = '2031-02-04'$$,
    'a delete closes the current day');

select throws_ok(
    $$update ores_refdata_calendar_dates_tbl
      set valid_to = valid_to + interval '1 hour'
      where calendar_code = (select code from t_cal) and date = '2031-02-03' and version = 1$$,
    '55000', null,
    'an update of a closed row is refused');

select throws_ok(
    $$update ores_refdata_calendar_dates_tbl
      set valid_from = valid_from - interval '1 day'
      where calendar_code = (select code from t_cal) and date = '2031-02-03' and version = 2$$,
    '55000', null,
    'an update of the start of a current row is refused');

select throws_ok(
    $$update ores_refdata_calendar_dates_tbl
      set date = '2031-02-05'
      where calendar_code = (select code from t_cal) and date = '2031-02-03' and version = 2$$,
    '55000', null,
    'an update of the key of a current row is refused');

select throws_ok(
    $$update ores_refdata_calendar_dates_tbl
      set is_business_day = true
      where calendar_code = (select code from t_cal) and date = '2031-02-03' and version = 2$$,
    '55000', null,
    'an update of another column of a current row is refused');

select * from finish();
rollback;
