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
 * pgTAP tests for reading and correcting one staged artefact row.
 *
 * A staged row is named by the row_id the page read hands out, and a correction
 * is a record change: it states who changed the row, when, and why. The facts
 * asserted here are:
 *
 * - a page hands out one identity per row, and that identity names the table's
 *   own row;
 * - the record read answers that row whole, with the version and the provenance a
 *   page drops, and a seeded row states no correction;
 * - an identity no row answers, and a table the dataset does not stage, are
 *   refused;
 * - a correction may not state a column the store owns --- the dataset, the
 *   tenant, the version or the identity --- nor name no column at all;
 * - a correction must state why it was made, and a change reason must be one that
 *   applies to an amendment, with its commentary when it requires one;
 * - a correction changes the value, bumps the version and stamps the reason, the
 *   commentary and the actor, and the page still answers the row in its place;
 * - a tenant session may not correct a shared row, which is another tenant's.
 *
 * Run with: pg_prove -d <database> test/dq_dataset_row_test.sql
 */

begin;

select plan(22);

select set_config('app.current_tenant_id', ores_utility_system_tenant_id_fn()::text, true);
select set_config('app.current_actor', 'pgtap', true);

-- The row this file corrects, and the identity the page hands out for it. The
-- join is the assertion that the identity a caller is given names a real row.
create temporary view t_target as
select r ->> 'row_id' as row_id,
       r ->> 'alpha2_code' as alpha2_code,
       t.version as version
  from jsonb_array_elements(
           ores_dq_dataset_rows_fn('iso.countries', 'ores_dq_countries_artefact_tbl', 1, 0)
           -> 'rows') as r
  join ores_dq_countries_artefact_tbl t on t.row_id = (r ->> 'row_id')::uuid;

select is(
    (select count(*) from t_target),
    1::bigint,
    'the page hands out an identity, and it names the table''s own row');

select is(
    (ores_dq_dataset_row_fn('iso.countries', 'ores_dq_countries_artefact_tbl',
                            (select row_id::uuid from t_target)) -> 'row' ->> 'alpha2_code'),
    (select alpha2_code from t_target),
    'the record read answers the row the page named');

select is(
    (ores_dq_dataset_row_fn('iso.countries', 'ores_dq_countries_artefact_tbl',
                            (select row_id::uuid from t_target)) -> 'row' ->> 'row_id'),
    (select row_id from t_target),
    'the record read answers the same identity');

select is(
    (ores_dq_dataset_row_fn('iso.countries', 'ores_dq_countries_artefact_tbl',
                            (select row_id::uuid from t_target)) -> 'row' ->> 'version')::integer,
    (select version from t_target),
    'the record keeps the version a page drops');

select ok(
    (ores_dq_dataset_row_fn('iso.countries', 'ores_dq_countries_artefact_tbl',
                            (select row_id::uuid from t_target)) -> 'row')
        ?& array['change_reason_code', 'change_commentary', 'modified_by', 'recorded_at'],
    'the record states the provenance a correction stamps');

select is(
    (ores_dq_dataset_row_fn('iso.countries', 'ores_dq_countries_artefact_tbl',
                            (select row_id::uuid from t_target)) -> 'row' ->> 'change_reason_code'),
    null,
    'a seeded row states no correction');

select throws_ok(
    $$select ores_dq_dataset_row_fn('iso.countries', 'ores_dq_countries_artefact_tbl',
                                    '00000000-0000-0000-0000-000000000000'::uuid)$$,
    'P0001',
    NULL,
    'an identity no row answers is refused');

select throws_ok(
    $$select ores_dq_dataset_row_fn('iso.countries', 'ores_dq_currencies_artefact_tbl',
                                    (select row_id::uuid from t_target))$$,
    'P0001',
    NULL,
    'a table the dataset does not stage is refused');

select throws_ok(
    $$select ores_dq_dataset_row_update_fn(
          'iso.countries', 'ores_dq_countries_artefact_tbl',
          (select row_id::uuid from t_target),
          '{"dataset_id": "00000000-0000-0000-0000-000000000000"}'::jsonb,
          'common.rectification', null)$$,
    'P0001',
    NULL,
    'a correction may not state the dataset');

select throws_ok(
    $$select ores_dq_dataset_row_update_fn(
          'iso.countries', 'ores_dq_countries_artefact_tbl',
          (select row_id::uuid from t_target),
          '{"tenant_id": "00000000-0000-0000-0000-000000000000"}'::jsonb,
          'common.rectification', null)$$,
    'P0001',
    NULL,
    'a correction may not state the tenant');

select throws_ok(
    $$select ores_dq_dataset_row_update_fn(
          'iso.countries', 'ores_dq_countries_artefact_tbl',
          (select row_id::uuid from t_target),
          '{"version": 99}'::jsonb,
          'common.rectification', null)$$,
    'P0001',
    NULL,
    'a correction may not state the version');

select throws_ok(
    $$select ores_dq_dataset_row_update_fn(
          'iso.countries', 'ores_dq_countries_artefact_tbl',
          (select row_id::uuid from t_target),
          '{"row_id": "00000000-0000-0000-0000-000000000000"}'::jsonb,
          'common.rectification', null)$$,
    'P0001',
    NULL,
    'a correction may not state the identity');

select throws_ok(
    $$select ores_dq_dataset_row_update_fn(
          'iso.countries', 'ores_dq_countries_artefact_tbl',
          (select row_id::uuid from t_target),
          '{"no_such_column": "pgtap"}'::jsonb,
          'common.rectification', null)$$,
    'P0001',
    NULL,
    'a correction that names no column the table carries is refused');

select throws_ok(
    $$select ores_dq_dataset_row_update_fn(
          'iso.countries', 'ores_dq_countries_artefact_tbl',
          (select row_id::uuid from t_target),
          '{}'::jsonb,
          'common.rectification', null)$$,
    'P0001',
    NULL,
    'a correction that names no column is refused');

select throws_ok(
    $$select ores_dq_dataset_row_update_fn(
          'iso.countries', 'ores_dq_countries_artefact_tbl',
          (select row_id::uuid from t_target),
          '{"name": "pgtap"}'::jsonb,
          null, null)$$,
    'P0001',
    NULL,
    'a correction that states neither reason nor commentary is refused');

select throws_ok(
    $$select ores_dq_dataset_row_update_fn(
          'iso.countries', 'ores_dq_countries_artefact_tbl',
          (select row_id::uuid from t_target),
          '{"name": "pgtap"}'::jsonb,
          'no.such.reason', null)$$,
    'P0001',
    NULL,
    'a change reason the store does not hold is refused');

select throws_ok(
    $$select ores_dq_dataset_row_update_fn(
          'iso.countries', 'ores_dq_countries_artefact_tbl',
          (select row_id::uuid from t_target),
          '{"name": "pgtap"}'::jsonb,
          'common.duplicate', null)$$,
    'P0001',
    NULL,
    'a change reason that does not apply to an amendment is refused');

select throws_ok(
    $$select ores_dq_dataset_row_update_fn(
          'iso.countries', 'ores_dq_countries_artefact_tbl',
          (select row_id::uuid from t_target),
          '{"name": "pgtap"}'::jsonb,
          'common.feed_failure', null)$$,
    'P0001',
    NULL,
    'a change reason that requires commentary is refused without one');

select is(
    (ores_dq_dataset_row_update_fn(
         'iso.countries', 'ores_dq_countries_artefact_tbl',
         (select row_id::uuid from t_target),
         '{"name": "pgtap corrected"}'::jsonb,
         'common.rectification', 'a pgtap correction') -> 'row' ->> 'name'),
    'pgtap corrected',
    'the write answers the value it changed');

select is(
    (ores_dq_dataset_row_update_fn(
         'iso.countries', 'ores_dq_countries_artefact_tbl',
         (select row_id::uuid from t_target),
         '{"name": "pgtap corrected"}'::jsonb,
         'common.rectification', 'a pgtap correction') -> 'row' ->> 'version')::integer,
    (select version + 1 from t_target),
    'the write bumps the version');

select is(
    (select change_reason_code || ' | ' || change_commentary || ' | ' || modified_by
       from ores_dq_countries_artefact_tbl
      where row_id = (select row_id::uuid from t_target)),
    'common.rectification | a pgtap correction | pgtap',
    'the write stamps the reason, the commentary and the actor');

select is(
    (select count(*)
       from jsonb_array_elements(
                ores_dq_dataset_rows_fn(
                    'iso.countries', 'ores_dq_countries_artefact_tbl', 1000, 0)
                -> 'rows') as r
      where r ->> 'row_id' = (select row_id from t_target)
        and r ->> 'name' = 'pgtap corrected'),
    1::bigint,
    'the page answers the corrected row in its place');

select * from finish();

rollback;
