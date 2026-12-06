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
 * Each public-history cache states the horizon its answers reach, and holds
 * answers at all.
 *
 * The horizon divides a cache from its publisher: the official adapter replays
 * the answers up to it and asks the publisher for the days after it. A horizon
 * past the last answer would leave those days to neither, and this is the check
 * that fails when the two drift apart. It compares the stated horizon with the
 * last day the dataset's answers hold, so it does not depend on which snapshot
 * the database was seeded from.
 *
 * Run with: pg_prove -d <database> test/marketdata_public_history_horizon_test.sql
 */

begin;

select plan(9);
-- The five publishers the cache holds a snapshot of.
create temporary table t_cache on commit drop as
select d.id, d.code, d.as_of_date::date as stated
from ores_dq_datasets_tbl d
where d.code in (
        'marketdata.public_history_ecb',
        'marketdata.public_history_imf',
        'marketdata.public_history_boc',
        'marketdata.public_history_tcmb',
        'marketdata.public_history_ustreasury')
  and d.valid_to = ores_utility_infinity_timestamp_fn();

select ok(
    (select count(*) from t_cache) = 5,
    'the cache holds one dataset per publisher');

select ok(
    (select count(*)
     from t_cache c
     where exists (
         select 1 from ores_dq_cached_answers_artefact_tbl a where a.dataset_id = c.id)) = 5,
    'every cache dataset holds answers, so every horizon has answers behind it');

select ok(
    (select count(*)
     from t_cache c
     join lateral (
         select max(a.last_date) as last
         from ores_dq_cached_answers_artefact_tbl a
         where a.dataset_id = c.id) l on true
     where c.stated = l.last) = 5,
    'every cache dataset states the last day its answers hold as its horizon');

select ok(
    (select stated from t_cache where code = 'marketdata.public_history_ecb') =
    (select max(a.last_date) from ores_dq_cached_answers_artefact_tbl a
     join t_cache c on c.id = a.dataset_id
     where c.code = 'marketdata.public_history_ecb'),
    'the ECB cache states the horizon its own answers reach');

select ok(
    (select stated from t_cache where code = 'marketdata.public_history_imf') =
    (select max(a.last_date) from ores_dq_cached_answers_artefact_tbl a
     join t_cache c on c.id = a.dataset_id
     where c.code = 'marketdata.public_history_imf'),
    'the IMF cache states the horizon its own answers reach');

select ok(
    (select stated from t_cache where code = 'marketdata.public_history_boc') =
    (select max(a.last_date) from ores_dq_cached_answers_artefact_tbl a
     join t_cache c on c.id = a.dataset_id
     where c.code = 'marketdata.public_history_boc'),
    'the Boc cache states the horizon its own answers reach');

select ok(
    (select stated from t_cache where code = 'marketdata.public_history_tcmb') =
    (select max(a.last_date) from ores_dq_cached_answers_artefact_tbl a
     join t_cache c on c.id = a.dataset_id
     where c.code = 'marketdata.public_history_tcmb'),
    'the TCMB cache states the horizon its own answers reach');

select ok(
    (select stated from t_cache where code = 'marketdata.public_history_ustreasury') =
    (select max(a.last_date) from ores_dq_cached_answers_artefact_tbl a
     join t_cache c on c.id = a.dataset_id
     where c.code = 'marketdata.public_history_ustreasury'),
    'the US Treasury cache states the horizon its own answers reach');

select ok(
    (select count(*) from t_cache c where c.stated > current_date) = 0,
    'no cache states a horizon the publishers cannot fill yet');

select * from finish();

rollback;
