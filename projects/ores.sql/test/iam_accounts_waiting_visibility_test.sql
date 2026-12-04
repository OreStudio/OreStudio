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
 * pgTAP tests for an account that a sign-up left waiting.
 *
 * A sign-up writes an account with no party, because the decision that admits
 * the person is the act that gives them their parties. The party rule limits a
 * person to the accounts of their parties, so it hides the waiting account from
 * every person of the tenant, and the screen that takes the decision has
 * nothing to show. The rule therefore passes the account to the person who may
 * decide accounts, and to nobody else: the account holds no party to share and
 * names no colleague.
 *
 * The decision needs the permission =iam::accounts:update=, so the tests grant
 * it to a probe account and read as that account and as a person without it.
 * The permission is a seeded row: a database that seeds none skips the
 * assertions that need it.
 *
 * Run as ORES_TEST_DB_USER, never as the owner role, which bypasses row-level
 * security: pg_prove -d <database> test/iam_accounts_waiting_visibility_test.sql
 */

begin;

select plan(7);

select set_config('app.current_tenant_id', ores_utility_system_tenant_id_fn()::text, true);
select set_config('app.current_actor', '', true);

create temporary table t_decide on commit drop as
select id, tenant_id from ores_iam_permissions_tbl
where code = 'iam::accounts:update'
  and valid_to = ores_utility_infinity_timestamp_fn()
limit 1;

-- Three people in one tenant: one who decides accounts, one who does not, and
-- one who is still waiting. None of them holds a party, which is what a
-- registration leaves behind.
insert into ores_iam_accounts_tbl (
    id, tenant_id, version, username, account_type, account_status, email, shared,
    modified_by, performed_by, change_reason_code, change_commentary
) values
    ('a1000000-0000-0000-0000-0000000000d1'::uuid, ores_utility_system_tenant_id_fn(), 0,
     'waiting_decider_probe', 'user', 'active', 'decider@probe.ores', false,
     current_user, current_user, 'system.test', 'Waiting visibility probe'),
    ('a1000000-0000-0000-0000-0000000000d2'::uuid, ores_utility_system_tenant_id_fn(), 0,
     'waiting_plain_probe', 'user', 'active', 'plain@probe.ores', false,
     current_user, current_user, 'system.test', 'Waiting visibility probe'),
    ('a1000000-0000-0000-0000-0000000000d3'::uuid, ores_utility_system_tenant_id_fn(), 0,
     'waiting_person_probe', 'user', 'pending', 'waiting@probe.ores', false,
     current_user, current_user, 'system.test', 'Waiting visibility probe'),
    ('a1000000-0000-0000-0000-0000000000d4'::uuid, ores_utility_system_tenant_id_fn(), 0,
     'waiting_past_probe', 'user', 'active', 'past@probe.ores', false,
     current_user, current_user, 'system.test', 'Waiting visibility probe');

-- The permission reaches the decider through a role of its own, so the probe
-- does not lean on a seeded role that a future seed may rename.
insert into ores_iam_roles_tbl (
    id, tenant_id, version, name, description, is_registration_default,
    is_requestable, modified_by, performed_by, change_reason_code, change_commentary
) select
    'a1000000-0000-0000-0000-0000000000e1'::uuid, ores_utility_system_tenant_id_fn(), 0,
    'WaitingDeciderProbe', 'Decides the accounts a sign-up left waiting', false,
    false, current_user, current_user, 'system.test', 'Waiting visibility probe'
where exists (select 1 from t_decide);

insert into ores_iam_role_permissions_tbl (
    role_id, tenant_id, permission_id, version, modified_by, performed_by,
    change_reason_code, change_commentary
) select
    'a1000000-0000-0000-0000-0000000000e1'::uuid, d.tenant_id, d.id, 0,
    current_user, current_user, 'system.test', 'Waiting visibility probe'
from t_decide d;

insert into ores_iam_account_roles_tbl (
    account_id, tenant_id, role_id, version, modified_by, performed_by,
    change_reason_code, change_commentary
) select
    'a1000000-0000-0000-0000-0000000000d1'::uuid, ores_utility_system_tenant_id_fn(),
    'a1000000-0000-0000-0000-0000000000e1'::uuid, 0,
    current_user, current_user, 'system.test', 'Waiting visibility probe'
where exists (select 1 from t_decide);

select set_config('app.current_actor', 'waiting_decider_probe', true);

select case when not exists(select 1 from t_decide)
    then skip('the database seeds no permission to decide accounts', 3)
    else collect_tap(
        ok(ores_iam_actor_covers_fn('iam::accounts:update'),
           'the decider holds the permission to decide accounts'),
        is((select count(*)::int from ores_iam_accounts_tbl
            where username = 'waiting_person_probe'),
           1,
           'the decider reads the account a sign-up left waiting'),
        is((select count(*)::int from ores_iam_accounts_tbl
            where username = 'waiting_past_probe'),
           0,
           'the decider reads no account that has left waiting without a party'))
    end;

select set_config('app.current_actor', 'waiting_plain_probe', true);

select collect_tap(
    ok(not ores_iam_actor_covers_fn('iam::accounts:update'),
       'a person without the permission to decide accounts does not hold it'),
    is((select count(*)::int from ores_iam_accounts_tbl
        where username = 'waiting_person_probe'),
       0,
       'a person who may not decide reads no account that waits'),
    is((select count(*)::int from ores_iam_accounts_tbl
        where username = 'waiting_plain_probe'),
       1,
       'a person who may not decide still reads their own account'));

select set_config('app.current_actor', '', true);

select is((select count(*)::int from ores_iam_accounts_tbl
           where username = 'waiting_person_probe'),
          1,
          'a session with no actor reads the account that waits');

select * from finish();

rollback;
