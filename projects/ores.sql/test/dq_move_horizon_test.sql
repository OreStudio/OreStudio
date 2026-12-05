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
 * Moving a cache's horizon records a new version of the dataset, answers the
 * band to fetch, and does nothing on a second run for the same release.
 *
 * The cache seed states the horizon its rows reach, so the move below asks for
 * the day after it: that day is today or earlier on any machine whose clock is
 * at or past the last day the snapshot holds, which is what the release
 * procedure assumes.
 *
 * Run with: pg_prove -d <database> test/dq_move_horizon_test.sql
 */

begin;

select plan(10);

select set_config('app.current_tenant_id', ores_utility_system_tenant_id_fn()::text, true);

create temporary table t_before on commit drop as
select as_of_date::date as horizon, version
from ores_dq_datasets_tbl
where code = 'marketdata.public_history_ecb'
  and valid_to = ores_utility_infinity_timestamp_fn();

-- A row the move must leave alone: it is older than the horizon the move
-- starts from, so nothing in the band covers it. It names a currency the
-- snapshot does not hold, because the snapshot holds every currency the
-- publisher quotes on every day it quoted them, and a fixture that shared one
-- of its rows would be asserting against the snapshot rather than against the
-- move.
insert into ores_dq_market_fixings_artefact_tbl (
    dataset_id, tenant_id, oresmd_uri, fixing_date, value, source)
select d.id, ores_utility_system_tenant_id_fn(),
    'oresmd://fx/EUR?type=fixing&index=fx&source=ECB&ccy=ZZZ', b.horizon - 1, 0.5, 'ECB'
from ores_dq_datasets_tbl d, t_before b
where d.code = 'marketdata.public_history_ecb'
  and d.valid_to = ores_utility_infinity_timestamp_fn()
on conflict do nothing;

-- The first move is taken once: a second call would find the horizon already
-- moved and answer that it moved nothing, which test six asserts rather than a
-- way to read the first answer twice.
create temporary table t_move on commit drop as
select * from ores_dq_move_horizon_fn(
    'marketdata.public_history_ecb', (select horizon from t_before) + 1);

select is(
    (select band_days from t_move),
    1,
    'the step answers the band between the old horizon and the new one');

select is(
    (select band_start from t_move),
    (select horizon + 1 from t_before),
    'the band starts the day after the old horizon');

select is(
    (select as_of_date::date from ores_dq_datasets_tbl
     where code = 'marketdata.public_history_ecb'
       and valid_to = ores_utility_infinity_timestamp_fn()),
    (select horizon + 1 from t_before),
    'the dataset now states the new horizon');

select is(
    (select version from ores_dq_datasets_tbl
     where code = 'marketdata.public_history_ecb'
       and valid_to = ores_utility_infinity_timestamp_fn()),
    (select version + 1 from t_before),
    'the move writes a new version of the dataset rather than rewriting it');

select is(
    (select count(*)::int from ores_dq_datasets_tbl
     where code = 'marketdata.public_history_ecb'),
    2,
    'the version the move replaced is still readable');

select is(
    (select moved from ores_dq_move_horizon_fn(
        'marketdata.public_history_ecb', (select horizon from t_before) + 1)),
    false,
    'a second run for the same release moves nothing');

select is(
    (select moved from ores_dq_move_horizon_fn(
        'marketdata.public_history_ecb', (select horizon from t_before))),
    false,
    'the step refuses to move a horizon backwards');

select is(
    (select a.value from ores_dq_market_fixings_artefact_tbl a
     join ores_dq_datasets_tbl d on d.id = a.dataset_id
     where d.code = 'marketdata.public_history_ecb'
       and d.valid_to = ores_utility_infinity_timestamp_fn()
       and a.oresmd_uri = 'oresmd://fx/EUR?type=fixing&index=fx&source=ECB&ccy=ZZZ'
       and a.fixing_date = (select horizon from t_before) - 1),
    0.5::numeric,
    'a row before the old horizon keeps the value it held');

select throws_ok(
    'select * from ores_dq_move_horizon_fn(''no_such_dataset_at_all'', current_date)',
    'P0001',
    'Dataset not found: no_such_dataset_at_all',
    'the step refuses a dataset the store does not hold');

select throws_like(
    'select * from ores_dq_move_horizon_fn(''marketdata.public_history_ecb'', current_date + 1)',
    'Horizon % is ahead of today%',
    'the step refuses a horizon a fetch cannot reach');

select * from finish();

rollback;
