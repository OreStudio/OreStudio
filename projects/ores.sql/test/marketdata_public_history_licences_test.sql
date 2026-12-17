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
 * The public history cache names its publishers, and says why it holds them.
 *
 * The first cases read the seeded corpus: each cache dataset names the licence
 * of the publisher whose values it carries, and the bundle's credits are the
 * union of its members' licences.
 *
 * The refusal is proved against a publisher this test creates for itself. It
 * cannot be proved against a seeded one, because whether a seeded publisher has
 * accepted its terms depends on what else has run against the database: a
 * provisioned tenant accepts them for real, and the refusal then does not
 * happen. The fixture rows exist for this transaction only.
 *
 * Run with: pg_prove -d <database> test/marketdata_public_history_licences_test.sql
 */

begin;

select plan(8);

select set_config('app.current_tenant_id', ores_utility_system_tenant_id_fn()::text, true);

select results_eq(
    $$select dl.dataset_code, dl.licence_code
      from ores_dq_dataset_licences_tbl dl
      where dl.dataset_code like 'marketdata.public_history%'
        and dl.valid_to = ores_utility_infinity_timestamp_fn()
      order by dl.dataset_code$$,
    $$values ('marketdata.public_history_boc', 'boc'),
             ('marketdata.public_history_ecb', 'ecb'),
             ('marketdata.public_history_imf', 'imf'),
             ('marketdata.public_history_tcmb', 'tcmb'),
             ('marketdata.public_history_ustreasury', 'ustreasury')$$,
    'each cache dataset names its publisher''s licence, and only its own');

select is(
    (select count(*)::int from ores_dq_datasets_tbl
     where code like 'marketdata.public_history%'
       and valid_to = ores_utility_infinity_timestamp_fn()
       and coalesce(license_info, '') <> ''),
    5,
    'every cache dataset states its licence as text too');

select is(
    (select count(*)::int from ores_dq_datasets_tbl
     where code like 'marketdata.public_history%'
       and valid_to = ores_utility_infinity_timestamp_fn()
       and license_info like '%Terms:%'
       and license_info like '%not published onward%'),
    5,
    'each dataset says where the terms are and that it is not published onward');

select results_eq(
    $$select licence_code from ores_dq_bundle_credits_fn('historical_frankfurter_cached')$$,
    $$values ('boc'), ('ecb'), ('imf'), ('tcmb'), ('ustreasury')$$,
    'the bundle''s credits name every publisher whose values it carries');

select is(
    (select description from ores_dq_dataset_bundles_tbl
     where code = 'historical_frankfurter_cached'
       and valid_to = ores_utility_infinity_timestamp_fn())::text,
    'The publishers'' answers the official adapter replays instead of asking for the same years again, kept to spare their API calls. They are not published onward, and a member is read only where its publisher''s terms have been accepted.',
    'the bundle says what the values are for and when it may be installed');

select is(
    (select count(*)::int from ores_dq_bundle_credits_fn('no_such_bundle')),
    0,
    'a bundle that carries nothing credits nobody');

-- The publisher, its licence and the dataset that names it are this test's
-- own. The seeded corpus cannot be used here: a provisioned tenant has accepted
-- the publishers' terms for real, so a refusal asserted against a seeded
-- dataset depends on what else has run against the database. These rows exist
-- for this transaction only, and the rollback removes them.
select ores_utility_allow_version_replace_fn();

insert into ores_marketdata_providers_tbl (
    code, tenant_id, version, name, kind, description, display_order,
    precedence, terms_url, terms_credit, allows_storage,
    modified_by, performed_by, change_reason_code, change_commentary)
values (
    'pgtap-licence-publisher', ores_utility_system_tenant_id_fn(), 0,
    'pgTAP licence publisher', 'reference',
    'A publisher that exists only for the licence-refusal case.',
    0, 0, 'https://example.org/pgtap-terms', 'pgTAP', true,
    current_user, current_user, 'system.test',
    'Public history licence pgTAP fixture');

insert into ores_dq_licences_tbl (
    code, tenant_id, version, name, description, terms_url, credit,
    acceptance_authority, acceptance_code,
    modified_by, performed_by, change_reason_code, change_commentary)
values (
    'pgtap-licence', ores_utility_system_tenant_id_fn(), 0,
    'pgTAP licence', 'Terms a test publisher states for its own values.',
    'https://example.org/pgtap-terms', 'pgTAP', 'marketdata',
    'pgtap-licence-publisher',
    current_user, current_user, 'system.test',
    'Public history licence pgTAP fixture');

insert into ores_dq_dataset_licences_tbl (
    licence_code, tenant_id, dataset_code, version, display_order,
    modified_by, performed_by, change_reason_code, change_commentary)
values (
    'pgtap-licence', ores_utility_system_tenant_id_fn(),
    'pgtap.licence_refusal', 0, 0,
    current_user, current_user, 'system.test',
    'Public history licence pgTAP fixture');

select throws_like(
    $$select ores_dq_refuse_unaccepted_licences_fn('pgtap.licence_refusal')$$,
    '%pgtap-licence%',
    'an install is refused while its publisher has not accepted');

-- The publisher accepts, and the same install is then allowed through. The
-- acceptance is written the way the service writes it, so the check reads what
-- the service would have left behind.
update ores_marketdata_providers_tbl
set terms_accepted_digest = repeat('a', 64),
    terms_accepted_by = (select username from ores_iam_accounts_tbl
                         where valid_to = ores_utility_infinity_timestamp_fn()
                         order by username limit 1),
    terms_accepted_at = now()
where code = 'pgtap-licence-publisher'
  and tenant_id = ores_utility_system_tenant_id_fn()
  and valid_to = ores_utility_infinity_timestamp_fn();

select lives_ok(
    $$select ores_dq_refuse_unaccepted_licences_fn('pgtap.licence_refusal')$$,
    'the install proceeds once its publisher has accepted');

select * from finish();

rollback;
