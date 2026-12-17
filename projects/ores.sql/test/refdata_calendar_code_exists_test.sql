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
 * pgTAP tests for the calendar checks the insert triggers ask.
 *
 * - A seeded platform code is a calendar, and an ORE name is not.
 * - NullCalendar is a calendar with no row.
 * - An expression is valid when every comma member is a calendar, white space
 *   aside, and refused when one member is not or is empty.
 *
 * Run as ORES_TEST_DB_USER: pg_prove -d <database> test/refdata_calendar_code_exists_test.sql
 */

begin;

select plan(9);

select set_config('app.current_tenant_id', ores_utility_system_tenant_id_fn()::text, true);

select ok(ores_refdata_calendar_code_exists_fn('SouthAfrica'), 'a seeded code is a calendar');
select ok(not ores_refdata_calendar_code_exists_fn('ZAR'), 'an ORE name is not a calendar');
select ok(ores_refdata_calendar_code_exists_fn('NullCalendar'),
          'NullCalendar is a calendar with no row');
select ok(ores_refdata_calendar_expression_valid_fn('TARGET'), 'one code is an expression');
select ok(ores_refdata_calendar_expression_valid_fn(
              'UnitedStates.Settlement, UnitedKingdom.Settlement'),
          'codes joined by commas are an expression');
select ok(not ores_refdata_calendar_expression_valid_fn('US,UK'),
          'ORE names joined by commas are refused');
select ok(not ores_refdata_calendar_expression_valid_fn('TARGET,UK'),
          'one ORE member refuses the expression');
select ok(not ores_refdata_calendar_expression_valid_fn('TARGET,'),
          'an empty member refuses the expression');
select ok(not ores_refdata_calendar_expression_valid_fn(''), 'an empty expression is refused');

select * from finish();
rollback;
