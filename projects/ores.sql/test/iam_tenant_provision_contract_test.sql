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
 * pgTAP tests for what provisioning a tenant does and does not decide.
 *
 * Provisioning a tenant copies a template into the tenant it creates, so it
 * writes nothing outside that tenant. The tenant that receives registrations is
 * an installation-wide choice the super administrator makes, so provisioning
 * leaves the mark alone.
 *
 * The mark matters because the store admits one marked row, and every
 * installation-wide mark is one row. A provision that claimed it would make two
 * provisions at once contend for that row: both find it free, both claim it, and
 * the second breaks tenants_registration_default_tenant_uniq_idx. Suites that
 * provision a fixture tenant in parallel are where that showed, and a run lost
 * whichever suite lost the race. This test states the property that makes the
 * parallel case safe: the provision touches no shared row.
 *
 * Everything is rolled back, so the tenants it provisions are not kept.
 *
 * Run as ORES_TEST_DB_USER, never as the owner role, which bypasses row-level
 * security: pg_prove -d <database> test/iam_tenant_provision_contract_test.sql
 */

begin;

select plan(5);

select set_config('app.current_tenant_id', ores_utility_system_tenant_id_fn()::text, true);

-- The tenants that receive registrations before any of this runs. An
-- installation nominates at most one, and none is a valid answer: a deployment
-- that has not chosen refuses registration rather than guessing.
create temporary table t_marked_before on commit drop as
select id from ores_iam_tenants_tbl
where is_registration_default
  and valid_to = ores_utility_infinity_timestamp_fn();

-- Two tenants, provisioned the way a fixture or a journey provisions one. The
-- codes carry the suite name so a second run of this file in one database does
-- not collide on the unique code.
create temporary table t_provisioned on commit drop as
select tenant_id as id from ores_iam_provision_tenant_fn(
    'production', 'test_provision_contract_a', 'Provision Contract A',
    'test_provision_contract_a');

insert into t_provisioned (id)
select tenant_id from ores_iam_provision_tenant_fn(
    'production', 'test_provision_contract_b', 'Provision Contract B',
    'test_provision_contract_b');

select is(
    (select count(*)::int from t_provisioned),
    2,
    'two tenants are provisioned in a row, and both answer with an id');

select is(
    (select count(*)::int from ores_iam_tenants_tbl t
     join t_provisioned p on p.id = t.id
     where t.status = 'bootstrapping'
       and t.valid_to = ores_utility_infinity_timestamp_fn()),
    2,
    'each provisioned tenant holds one live row, in the state provisioning leaves it');

select is(
    (select count(*)::int from ores_iam_tenants_tbl
     where is_registration_default
       and valid_to = ores_utility_infinity_timestamp_fn()),
    (select count(*)::int from t_marked_before),
    'provisioning two tenants moved no registration mark');

select is(
    (select count(*)::int from ores_iam_tenants_tbl t
     join t_provisioned p on p.id = t.id
     where t.is_registration_default),
    0,
    'neither provisioned tenant became the one that receives registrations');

-- The capability the provisioner gave up is still there, reachable by an act
-- rather than by creating a tenant. This file runs as the test database user, so
-- it states that the function performs the move and not that the caller is
-- entitled to; the entitlement is the write policy's to enforce.
select ores_iam_tenants_nominate_registration_default_fn(
    (select id from t_provisioned order by id limit 1));

select is(
    (select count(*)::int from ores_iam_tenants_tbl
     where is_registration_default
       and valid_to = ores_utility_infinity_timestamp_fn()
       and id = (select id from t_provisioned order by id limit 1)),
    1,
    'an act can still nominate the tenant a registration lands in');

select * from finish();

rollback;
