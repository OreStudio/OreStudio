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
 * pgTAP tests of the bootstrap rule of the account username validator.
 *
 * While a tenant holds only service accounts it is in bootstrap mode: the
 * validator accepts any author, and an empty one becomes the role the
 * validator runs as, because the first provisioning step writes before any
 * person exists. Once a person's account exists the validator refuses an
 * unknown author and an empty one.
 *
 * Run as ORES_TEST_DB_USER: pg_prove -d <database> test/iam_account_username_bootstrap_test.sql
 */

begin;

select plan(4);

select set_config('app.current_tenant_id', ores_utility_system_tenant_id_fn()::text, true);

create temporary table t_tenant on commit drop as
select tenant_id as id from ores_iam_provision_tenant_fn(
    'production', 'test_username_bootstrap', 'Username Bootstrap Fixture',
    'test_username_bootstrap');

select set_config('app.current_tenant_id', (select id::text from t_tenant), true);

select is(
    ores_iam_validate_account_username_fn('pgtap-no-such-account'),
    'pgtap-no-such-account',
    'A tenant with no person accepts an author no account holds');

select is(
    ores_iam_validate_account_username_fn(''),
    (select pg_get_userbyid(proowner)::text from pg_proc
     where proname = 'ores_iam_validate_account_username_fn'),
    'A tenant with no person takes an empty author as the role the validator runs as');

insert into ores_iam_accounts_tbl (
    id, tenant_id, version, account_type, username, email, shared,
    modified_by, performed_by, change_reason_code, change_commentary
) values (
    'a2000000-0000-0000-0000-0000000000c2'::uuid, (select id from t_tenant), 0,
    'user', 'username_bootstrap_probe', 'username_bootstrap_probe@system.ores', false,
    current_user, current_user, 'system.test', 'Username bootstrap probe'
);

select throws_ok(
    $$ select ores_iam_validate_account_username_fn('pgtap-no-such-account') $$,
    '23503', null,
    'A tenant with a person refuses an author no account holds');

select throws_ok(
    $$ select ores_iam_validate_account_username_fn('') $$,
    '23502', null,
    'A tenant with a person refuses an empty author');

select * from finish();

rollback;
