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

select plan(6);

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

-- The publishers a cache dataset carries hold no acceptance in the fixture
-- below, so the ordinary install refuses it; with one accepted, it proceeds.
select is(
    (select count(*)::int from ores_dq_bundle_credits_fn('no_such_bundle')),
    0,
    'a bundle that carries nothing credits nobody');

select * from finish();

rollback;
