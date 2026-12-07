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
 * A cache's answers are read one at a time, in order, and only under accepted
 * terms; a body that is not the one its digest names is refused as it loads.
 *
 * The fixture holds two answers of a dataset that names no licence of its own,
 * so the refusal answers for the fixture licence alone.
 *
 * Run with: pg_prove -d <database> test/dq_cached_answer_read_test.sql
 */

begin;

select plan(8);

select set_config('app.current_tenant_id', ores_utility_system_tenant_id_fn()::text, true);

create temporary table t_dataset on commit drop as
select id from ores_dq_datasets_tbl
where code = 'marketdata.adapters'
  and tenant_id = ores_utility_system_tenant_id_fn()
  and valid_to = ores_utility_infinity_timestamp_fn();

insert into ores_dq_cached_answers_artefact_tbl (
    dataset_id, tenant_id, request, first_date, last_date, body, sha256, fetched_at)
select t.id, ores_utility_system_tenant_id_fn(), 'https://example.org/' || y,
    make_date(y, 1, 2), make_date(y, 12, 31), '[' || y || ']',
    encode(sha256(convert_to('[' || y || ']', 'UTF8')), 'hex'), now()
from t_dataset t, generate_series(2020, 2021) y;

select is(
    (select body from ores_dq_read_cached_answer_fn(
        'marketdata.adapters', date '2020-06-01', date '2021-12-31')),
    '[2020]',
    'the first answer that holds a day of the window is answered');

select is(
    (select body from ores_dq_read_cached_answer_fn(
        'marketdata.adapters', date '2021-01-01', date '2021-12-31')),
    '[2021]',
    'a window that starts after an answer skips it');

select is(
    (select count(*)::int from ores_dq_read_cached_answer_fn(
        'marketdata.adapters', date '2022-01-01', date '2022-12-31')),
    0,
    'a window past the last answer is answered with none');

select throws_ok(
    $$insert into ores_dq_cached_answers_artefact_tbl (
          dataset_id, tenant_id, request, first_date, last_date, body, sha256, fetched_at)
      select id, ores_utility_system_tenant_id_fn(), 'https://example.org/2019',
          date '2019-01-02', date '2019-12-31', '[2019]', repeat('0', 64), now()
      from t_dataset$$,
    '23514',
    null,
    'a body that is not the one its digest names is refused');

-- A publisher whose terms nobody accepted, licensing the fixture's answers.
insert into ores_marketdata_providers_tbl (
    code, tenant_id, version, name, kind, description, terms_url, terms_credit,
    allows_storage, terms_accepted_digest,
    modified_by, performed_by, change_reason_code, change_commentary)
values ('zz_answer_fixture', ores_utility_system_tenant_id_fn(), 0, 'Fixture publisher',
    'reference', 'A publisher that exists only for this test.',
    'https://example.org/terms/answers', 'Source: fixture publisher', true, '',
    current_user, current_user, 'system.new_record', 'Cached answer pgTAP fixture');

insert into ores_dq_licences_tbl (
    tenant_id, code, version, name, description, terms_url, credit,
    acceptance_authority, acceptance_code,
    modified_by, performed_by, change_reason_code, change_commentary)
values (ores_utility_system_tenant_id_fn(), 'zz_answer_fixture', 0, 'Fixture licence',
    'A licence that exists only for this test.', 'https://example.org/terms/answers',
    'Source: fixture publisher', 'marketdata', 'zz_answer_fixture',
    current_user, current_user, 'system.new_record', 'Cached answer pgTAP fixture');

insert into ores_dq_dataset_licences_tbl (
    tenant_id, licence_code, dataset_code, display_order, version,
    modified_by, performed_by, change_reason_code, change_commentary)
values (ores_utility_system_tenant_id_fn(), 'zz_answer_fixture', 'marketdata.adapters', 1, 0,
    current_user, current_user, 'system.new_record', 'Cached answer pgTAP fixture');

select throws_ok(
    $$select * from ores_dq_read_cached_answer_fn(
        'marketdata.adapters', date '2020-01-01', date '2021-12-31')$$,
    'P0001',
    null,
    'a cache whose licence has no acceptance is not read');

select throws_like(
    $$select * from ores_dq_read_cached_answer_fn(
        'marketdata.adapters', date '2020-01-01', date '2021-12-31')$$,
    '%https://example.org/terms/answers%',
    'the refusal names the terms page a person must read');

select ores_utility_allow_version_replace_fn();

insert into ores_marketdata_providers_tbl (
    code, tenant_id, version, name, kind, description, terms_url, terms_credit,
    allows_storage, terms_accepted_digest, terms_accepted_by, terms_accepted_at,
    modified_by, performed_by, change_reason_code, change_commentary)
select 'zz_answer_fixture', ores_utility_system_tenant_id_fn(), 1, 'Fixture publisher',
    'reference', 'A publisher that exists only for this test.',
    'https://example.org/terms/answers', 'Source: fixture publisher', true, repeat('a', 64),
    a.username, now(),
    current_user, current_user, 'system.update', 'Fixture accepts its terms'
from (select username from ores_iam_accounts_tbl
      where valid_to = ores_utility_infinity_timestamp_fn()
      order by username limit 1) a;

select lives_ok(
    $$select * from ores_dq_read_cached_answer_fn(
        'marketdata.adapters', date '2020-01-01', date '2021-12-31')$$,
    'a cache whose licence is accepted is read');

select is(
    (select request from ores_dq_read_cached_answer_fn(
        'marketdata.adapters', date '2020-01-01', date '2021-12-31')),
    'https://example.org/2020',
    'the answer carries the request that produced it');

select * from finish();

rollback;
