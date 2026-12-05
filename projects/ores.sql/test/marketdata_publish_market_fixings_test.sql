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
 * The public fixings cache publishes from DQ into a party's fixings.
 *
 * The dataset stages a series by its oresmd URI, because a dataset travels
 * between systems and a series uuid does not. The publish resolves the URI
 * against the catalogue of the party it writes, and refuses a row that names
 * no series there. It is a cache, so it adds a version only when a value
 * changes, and an insert-only publish skips what the party already holds.
 *
 * Run with: pg_prove -d <database> test/marketdata_publish_market_fixings_test.sql
 */

begin;

select plan(12);

select set_config('app.current_tenant_id', ores_utility_system_tenant_id_fn()::text, true);

create temporary table t_dataset on commit drop as
select id from ores_dq_datasets_tbl
where code = 'marketdata.public_history_ecb'
  and tenant_id = ores_utility_system_tenant_id_fn()
  and valid_to = ores_utility_infinity_timestamp_fn();

create temporary table t_party on commit drop as
select ores_iam_account_parties_system_party_id_fn(ores_utility_system_tenant_id_fn()) as id;

create temporary table t_series on commit drop as
select gen_random_uuid() as id;

create temporary table t_uri on commit drop as
select 'oresmd://fx/TST?type=fixing&index=fx&source=ECB&ccy=USD'::text as uri;

-- The suite publishes the whole dataset, so it stages only its own rows: a
-- database that already holds this dataset's rows would otherwise be published
-- here and fail on series the fixture never made.
delete from ores_dq_market_fixings_artefact_tbl
where dataset_id = (select id from t_dataset);

-- The series the cache names. A URI the party does not hold yet is created by
-- the publish, because a cache arrives on a machine whose catalogue may not
-- carry it, and asserting otherwise here would pin the refusal that kept the
-- cache off such a machine.
insert into ores_marketdata_market_series_tbl (
    id, tenant_id, version, party_id, oresmd_uri, series_subclass, probability_measure, provider_code,
    derivation_kind, derivation_config_id, derivation_config_version,
    modified_by, performed_by, change_reason_code, change_commentary)
select s.id, ores_utility_system_tenant_id_fn(), 0, p.id, u.uri, 'spot', 'physical', 'ecb',
    'OBSERVED', ores_utility_nil_uuid_fn(), 0,
    current_user, current_user, 'system.new_record', 'Publish fixings pgTAP fixture'
from t_series s, t_party p, t_uri u;

insert into ores_dq_market_fixings_artefact_tbl (
    dataset_id, tenant_id, oresmd_uri, fixing_date, value, source)
select d.id, ores_utility_system_tenant_id_fn(), u.uri, v.fixing_date, v.value, 'ECB'
from t_dataset d, t_uri u,
    (values (date '2026-01-02', 1.10::numeric), (date '2026-01-03', 1.20::numeric)) as v(fixing_date, value);

select lives_ok(
    format($$select * from ores_marketdata_publish_market_fixings_from_dq_fn(%L::uuid, ores_utility_system_tenant_id_fn(), 'upsert', '{}'::jsonb)$$,
        (select id from t_dataset)),
    'the cached history publishes into the system tenant');

select is(
    (select count(*) from ores_marketdata_market_fixings_tbl
     where series_id = (select id from t_series)
       and valid_to = ores_utility_infinity_timestamp_fn()),
    2::bigint,
    'both staged fixings are stored as current rows');

select results_eq(
    format($$select action, record_count from ores_marketdata_publish_market_fixings_from_dq_fn(%L::uuid, ores_utility_system_tenant_id_fn(), 'insert_only', '{}'::jsonb)$$,
        (select id from t_dataset)),
    $$values ('skipped'::text, 2::bigint)$$,
    'an insert-only publish skips the fixings the party already holds');

-- A correction of one date only: the publish stores the corrected value and
-- leaves the other date alone, so a repeat publish of an unchanged cache adds
-- no version.
update ores_dq_market_fixings_artefact_tbl
set value = 1.25
where dataset_id = (select id from t_dataset)
  and fixing_date = date '2026-01-03';

select results_eq(
    format($$select action, record_count from ores_marketdata_publish_market_fixings_from_dq_fn(%L::uuid, ores_utility_system_tenant_id_fn(), 'upsert', '{}'::jsonb)$$,
        (select id from t_dataset)),
    $$values ('updated'::text, 1::bigint), ('skipped'::text, 1::bigint)$$,
    'an upsert stores the corrected date and skips the date that did not change');

select is(
    (select count(*) from ores_marketdata_market_fixings_tbl
     where series_id = (select id from t_series)
       and valid_to = ores_utility_infinity_timestamp_fn()),
    2::bigint,
    'the party still holds one current row per date');

select is(
    (select value from ores_marketdata_market_fixings_tbl
     where series_id = (select id from t_series)
       and fixing_date = date '2026-01-03'
       and valid_to = ores_utility_infinity_timestamp_fn()),
    '1.25'::text,
    'the current row carries the corrected value');

select is(
    (select count(*) from ores_marketdata_market_fixings_tbl
     where series_id = (select id from t_series)
       and fixing_date = date '2026-01-03'),
    2::bigint,
    'the corrected date keeps the value it replaced, closed');

select results_eq(
    format($$select action, record_count from ores_marketdata_publish_market_fixings_from_dq_fn(%L::uuid, ores_utility_system_tenant_id_fn(), 'replace_all', '{}'::jsonb)$$,
        (select id from t_dataset)),
    $$values ('inserted'::text, 2::bigint), ('deleted'::text, 2::bigint)$$,
    'a replace-all publish closes the dataset''s fixings and writes them again');

select is(
    (select count(*) from ores_marketdata_market_fixings_tbl
     where series_id = (select id from t_series)
       and valid_to = ores_utility_infinity_timestamp_fn()),
    2::bigint,
    'the party still holds two current rows after a replace-all publish');

insert into ores_dq_market_fixings_artefact_tbl (
    dataset_id, tenant_id, oresmd_uri, fixing_date, value, source)
select d.id, ores_utility_system_tenant_id_fn(),
    'oresmd://fx/TST?type=fixing&index=fx&source=ECB&ccy=ZZZ', date '2026-01-02', 1.30, 'ECB'
from t_dataset d;

select lives_ok(
    format($$select * from ores_marketdata_publish_market_fixings_from_dq_fn(%L::uuid, ores_utility_system_tenant_id_fn(), 'upsert', '{}'::jsonb)$$,
        (select id from t_dataset)),
    'a row whose URI names no series of the party publishes, because the install brings the series it publishes into');

select is(
    (select count(*)
     from ores_marketdata_market_series_tbl
     where oresmd_uri = 'oresmd://fx/TST?type=fixing&index=fx&source=ECB&ccy=ZZZ'
       and party_id = (select id from t_party)
       and valid_to = ores_utility_infinity_timestamp_fn()),
    1::bigint,
    'the series the dataset names is created for the party');

select is(
    (select change_reason_code
     from ores_marketdata_market_series_tbl
     where oresmd_uri = 'oresmd://fx/TST?type=fixing&index=fx&source=ECB&ccy=ZZZ'
       and valid_to = ores_utility_infinity_timestamp_fn()),
    'system.external_data_import'::text,
    'the series says the copy installed it');

select * from finish();

rollback;
