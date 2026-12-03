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
 * A dataset whose licences are not accepted is refused, and a publisher that
 * changes its terms loses the acceptance it had.
 *
 * The licence names the authority whose record decides, so the refusal reads
 * the publisher's own record and holds no acceptance of its own. A licence
 * whose terms change is cleared by the trigger, which is asserted here too:
 * without it a row would keep an acceptance after its publisher changed the
 * terms, and a reader that tests for a digest being present would accept terms
 * nobody saw.
 *
 * Run with: pg_prove -d <database> test/dq_licence_refusal_test.sql
 */

begin;

select plan(7);

select set_config('app.current_tenant_id', ores_utility_system_tenant_id_fn()::text, true);

create temporary table t_actor on commit drop as
select username from ores_iam_accounts_tbl
where valid_to = ores_utility_infinity_timestamp_fn()
order by username
limit 1;

-- A publisher fixture: its terms, its credit and no acceptance yet.
create temporary table t_provider (code text, terms_url text, terms_credit text) on commit drop;
insert into t_provider values (
    'zz_licence_fixture', 'https://example.org/terms/zz', 'Source: fixture publisher');

create temporary table t_licence on commit drop as
select 'zz_licence_fixture'::text as code, 'Fixture licence'::text as name;

insert into ores_marketdata_providers_tbl (
    code, tenant_id, version, name, kind, description, terms_url, terms_credit,
    allows_storage, terms_accepted_digest,
    modified_by, performed_by, change_reason_code, change_commentary)
select p.code, ores_utility_system_tenant_id_fn(), 0, 'Fixture publisher', 'reference',
    'A publisher that exists only for this test.', p.terms_url, p.terms_credit,
    true, '',
    current_user, current_user, 'system.new_record', 'Licence refusal pgTAP fixture'
from t_provider p;

insert into ores_dq_licences_tbl (
    tenant_id, code, version, name, description, terms_url, credit,
    acceptance_authority, acceptance_code,
    modified_by, performed_by, change_reason_code, change_commentary)
select ores_utility_system_tenant_id_fn(), l.code, 0, l.name,
    'A licence that exists only for this test.',
    p.terms_url, p.terms_credit, 'marketdata', p.code,
    current_user, current_user, 'system.new_record', 'Licence refusal pgTAP fixture'
from t_licence l, t_provider p;

-- The fixture names a dataset that carries no other licence, so the refusal
-- answers for this one licence alone.
insert into ores_dq_dataset_licences_tbl (
    tenant_id, licence_code, dataset_code, display_order, version,
    modified_by, performed_by, change_reason_code, change_commentary)
select ores_utility_system_tenant_id_fn(), l.code, 'marketdata.suppliers', 1, 0,
    current_user, current_user, 'system.new_record', 'Licence refusal pgTAP fixture'
from t_licence l;

select throws_ok(
    $$select ores_dq_refuse_unaccepted_licences_fn('marketdata.suppliers')$$,
    'P0001',
    null,
    'a dataset whose licence has no acceptance is refused');

select throws_like(
    $$select ores_dq_refuse_unaccepted_licences_fn('marketdata.suppliers')$$,
    '%zz_licence_fixture%',
    'the refusal names the code a person accepts');

select throws_like(
    $$select ores_dq_refuse_unaccepted_licences_fn('marketdata.suppliers')$$,
    '%https://example.org/terms/zz%',
    'the refusal names the terms page a person must read');

select lives_ok(
    $$select ores_dq_refuse_unaccepted_licences_fn('marketdata.adapters')$$,
    'a dataset that names no licence is not refused');

-- The publisher accepts: a new version carries the digest and the account.
select ores_utility_allow_version_replace_fn();

insert into ores_marketdata_providers_tbl (
    code, tenant_id, version, name, kind, description, terms_url, terms_credit,
    allows_storage, terms_accepted_digest, terms_accepted_by, terms_accepted_at,
    modified_by, performed_by, change_reason_code, change_commentary)
select p.code, ores_utility_system_tenant_id_fn(), 1, 'Fixture publisher', 'reference',
    'A publisher that exists only for this test.', p.terms_url, p.terms_credit,
    true, repeat('a', 64), a.username, now(),
    current_user, current_user, 'system.update', 'Fixture accepts its terms'
from t_provider p, t_actor a;

select lives_ok(
    $$select ores_dq_refuse_unaccepted_licences_fn('marketdata.suppliers')$$,
    'a dataset whose licence is accepted is not refused');

-- The publisher changes its terms: the trigger clears the acceptance, so the
-- next install is refused again without any reader recomputing the digest.
insert into ores_marketdata_providers_tbl (
    code, tenant_id, version, name, kind, description, terms_url, terms_credit,
    allows_storage, terms_accepted_digest, terms_accepted_by, terms_accepted_at,
    modified_by, performed_by, change_reason_code, change_commentary)
select p.code, ores_utility_system_tenant_id_fn(), 2, 'Fixture publisher', 'reference',
    'A publisher that exists only for this test.', p.terms_url, 'Source: changed',
    true, repeat('a', 64), a.username, now(),
    current_user, current_user, 'system.update', 'Fixture changes its credit'
from t_provider p, t_actor a;

select is(
    (select terms_accepted_digest from ores_marketdata_providers_tbl
     where code = 'zz_licence_fixture'
       and valid_to = ores_utility_infinity_timestamp_fn()),
    ''::text,
    'a change to the terms clears the acceptance');

select throws_ok(
    $$select ores_dq_refuse_unaccepted_licences_fn('marketdata.suppliers')$$,
    'P0001',
    null,
    'the install is refused again once the acceptance is cleared');

select * from finish();

rollback;
