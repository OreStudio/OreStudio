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
 * pgTAP tests for the tenant a registration lands in.
 *
 * Only one tenant of an installation receives registrations, because the store
 * admits one marked row and no more. The super administrator nominates it, and
 * the nomination takes the mark away from the tenant that held it, because the
 * tenant somebody has just created is the one a stranger should join.
 * Provisioning a tenant does not nominate: see
 * iam_tenant_provision_contract_test.sql.
 *
 * The tests nominate tenants that this database already holds, so the assertions
 * about a second nomination need two active tenants and skip without them.
 * Everything is rolled back.
 *
 * Run as ORES_TEST_DB_USER, never as the owner role, which bypasses row-level
 * security: pg_prove -d <database> test/iam_registration_default_tenant_test.sql
 */

begin;

select plan(5);

select set_config('app.current_tenant_id', ores_utility_system_tenant_id_fn()::text, true);
select set_config('app.current_actor',
    coalesce((select username from ores_iam_accounts_tbl
              where shared and valid_to = ores_utility_infinity_timestamp_fn()
              order by username limit 1), ''),
    true);

create temporary table t_two on commit drop as
select id, code from ores_iam_tenants_tbl
where status = 'active'
  and valid_to = ores_utility_infinity_timestamp_fn()
order by code
limit 2;

-- A nomination of the first tenant, which does nothing when none exists.
select ores_iam_tenants_nominate_registration_default_fn(id)
from t_two
order by code
limit 1;

select case when (select count(*) from t_two) < 2
    then skip('fewer than two active tenants are provisioned', 3)
    else collect_tap(
        ok((select is_registration_default from ores_iam_tenants_tbl
            where id = (select id from t_two order by code limit 1)
              and valid_to = ores_utility_infinity_timestamp_fn()),
           'the nominated tenant receives the registrations'),
        is((select count(*)::int from ores_iam_tenants_tbl
            where is_registration_default
              and valid_to = ores_utility_infinity_timestamp_fn()),
           1,
           'one tenant receives the registrations and no more'),
        is((select ores_iam_current_tenant_id_fn()::text from t_two order by code limit 1),
           ores_utility_system_tenant_id_fn()::text,
           'a tenant row belongs to the system tenant'))
    end;

-- The second nomination, which is the act of provisioning a later tenant.
select ores_iam_tenants_nominate_registration_default_fn(id)
from t_two
order by code
offset 1
limit 1;

select case when (select count(*) from t_two) < 2
    then skip('fewer than two active tenants are provisioned', 2)
    else collect_tap(
        ok((select is_registration_default from ores_iam_tenants_tbl
            where id = (select id from t_two order by code offset 1 limit 1)
              and valid_to = ores_utility_infinity_timestamp_fn()),
           'the mark moves to the tenant just nominated'),
        ok(not (select is_registration_default from ores_iam_tenants_tbl
                where id = (select id from t_two order by code limit 1)
                  and valid_to = ores_utility_infinity_timestamp_fn()),
           'the tenant that held the mark gives it up'))
    end;

select * from finish();

rollback;
