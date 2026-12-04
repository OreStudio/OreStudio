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
 * Each dataset names the licence of the publisher whose values it carries, the
 * bundle's credits are the union of its members' licences, and the install is
 * the ordinary one, so a publisher whose terms are not accepted refuses it.
 *
 * Run with: pg_prove -d <database> test/marketdata_public_history_licences_test.sql
 */

begin;

select plan(10);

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
             ('marketdata.public_history_tcmb', 'tcmb')$$,
    'each cache dataset names its publisher''s licence, and only its own');

select is(
    (select count(*)::int from ores_dq_datasets_tbl
     where code like 'marketdata.public_history%'
       and valid_to = ores_utility_infinity_timestamp_fn()
       and coalesce(license_info, '') <> ''),
    4,
    'every cache dataset states its licence as text too');

select is(
    (select count(*)::int from ores_dq_datasets_tbl
     where code like 'marketdata.public_history%'
       and valid_to = ores_utility_infinity_timestamp_fn()
       and license_info like '%Terms:%'
       and license_info like '%not published onward%'),
    4,
    'each dataset says where the terms are and that it is not published onward');

select results_eq(
    $$select licence_code from ores_dq_bundle_credits_fn('historical_frankfurter_cached')$$,
    $$values ('boc'), ('ecb'), ('imf'), ('tcmb')$$,
    'the bundle''s credits name every publisher whose values it carries');

select is(
    (select description from ores_dq_dataset_bundles_tbl
     where code = 'historical_frankfurter_cached'
       and valid_to = ores_utility_infinity_timestamp_fn())::text,
    'The public fixings history read through Frankfurter, cached to spare the publishers'' API calls. It is not published onward, and it may be installed only where the terms of every publisher it carries have been accepted.',
    'the bundle says what the values are for and when it may be installed');

select is(
    (select count(*)::int from ores_dq_bundle_credits_fn('no_such_bundle')),
    0,
    'a bundle that carries nothing credits nobody');

select throws_like(
    $$select ores_dq_refuse_unaccepted_licences_fn('marketdata.public_history_ecb')$$,
    '%(ecb)%',
    'the cache install is refused while its publisher has not accepted');

-- The install step carries a dataset id, not a code, so the refusal is read the
-- way the step reads it: through the dataset row the id names.
select throws_like(
    $q$select ores_dq_refuse_unaccepted_licences_fn(d.code)
from ores_dq_datasets_tbl d
where d.id = (select id from ores_dq_datasets_tbl
              where code = 'marketdata.public_history_ecb'
                and valid_to = ores_utility_infinity_timestamp_fn())
  and d.valid_to = ores_utility_infinity_timestamp_fn()$q$,
    '%(ecb)%',
    'the install step refuses by dataset id, which is what the workflow carries');

-- The publisher accepts, and the same install is then allowed through. The
-- row is written the way the service writes it, so the check reads what the
-- service would have left behind.
select ores_utility_allow_version_replace_fn();

insert into ores_marketdata_providers_tbl (
    code, tenant_id, version, name, kind, description, display_order, precedence,
    terms_url, terms_credit, allows_storage, terms_accepted_digest,
    terms_accepted_by, terms_accepted_at,
    modified_by, performed_by, change_reason_code, change_commentary)
select p.code, p.tenant_id, 0, p.name, p.kind, p.description, p.display_order,
    p.precedence, p.terms_url, p.terms_credit, p.allows_storage, repeat('a', 64),
    a.username, now(), current_user, current_user, 'system.update',
    'Cache licence pgTAP fixture'
from ores_marketdata_providers_tbl p
cross join (select username from ores_iam_accounts_tbl
            where valid_to = ores_utility_infinity_timestamp_fn()
            order by username limit 1) a
where p.code = 'ecb' and p.valid_to = ores_utility_infinity_timestamp_fn();

select lives_ok(
    $$select ores_dq_refuse_unaccepted_licences_fn('marketdata.public_history_ecb')$$,
    'the cache install proceeds once its publisher has accepted');

select lives_ok(
    $q$select ores_dq_refuse_unaccepted_licences_fn(d.code)
from ores_dq_datasets_tbl d
where d.id = (select id from ores_dq_datasets_tbl
              where code = 'marketdata.public_history_ecb'
                and valid_to = ores_utility_infinity_timestamp_fn())
  and d.valid_to = ores_utility_infinity_timestamp_fn()$q$,
    'the install step proceeds by dataset id once its publisher has accepted');

select * from finish();

rollback;
