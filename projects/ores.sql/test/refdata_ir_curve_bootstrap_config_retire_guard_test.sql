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
 * A curve blueprint cannot be retired while a live blueprint discounts off it.
 * A projection can be retired, an anchor whose members are gone can be retired,
 * and a new version of an anchor still closes the old one.
 *
 * Run as ORES_TEST_DB_USER: pg_prove -d <database> test/refdata_ir_curve_bootstrap_config_retire_guard_test.sql
 */

begin;

select plan(6);

select set_config('app.current_tenant_id', ores_utility_system_tenant_id_fn()::text, true);

create temporary table t_family as
select c.id, c.name, c.curve_family_role
from ores_refdata_ir_curve_bootstrap_configs_tbl c
where c.tenant_id = ores_utility_system_tenant_id_fn()
  and c.currency_code = 'USD'
  and c.funding_basis_code = 'UNSECURED'
  and c.valid_to = ores_utility_infinity_timestamp_fn();

select ok(
    (select count(*) from t_family where curve_family_role = 'PROJECTION') > 0,
    'the USD unsecured family has an anchor with members'
);

select throws_like(
    $$delete from ores_refdata_ir_curve_bootstrap_configs_tbl
      where id = (select id from t_family where curve_family_role = 'FUNDING')$$,
    'Cannot remove the curve blueprint USD-LIBOR-6M-UNSECURED: % discounts off it.%',
    'an anchor that members discount off cannot be retired'
);

select lives_ok(
    $$insert into ores_refdata_ir_curve_bootstrap_configs_tbl
      select * from ores_refdata_ir_curve_bootstrap_configs_tbl
      where id = (select id from t_family where curve_family_role = 'FUNDING')
        and valid_to = ores_utility_infinity_timestamp_fn()$$,
    'a new version of an anchor with members closes the old one'
);

select lives_ok(
    $$delete from ores_refdata_ir_curve_bootstrap_configs_tbl
      where id in (select id from t_family where curve_family_role = 'PROJECTION')$$,
    'a member that nothing discounts off can be retired'
);

select lives_ok(
    $$delete from ores_refdata_ir_curve_bootstrap_configs_tbl
      where id = (select id from t_family where curve_family_role = 'FUNDING')$$,
    'an anchor whose members are retired can be retired'
);

select is(
    (select count(*)::int from ores_refdata_ir_curve_bootstrap_configs_tbl c
     where c.id in (select id from t_family)
       and c.valid_to = ores_utility_infinity_timestamp_fn()),
    0,
    'the whole family is retired'
);

drop table t_family;

select * from finish();

rollback;
