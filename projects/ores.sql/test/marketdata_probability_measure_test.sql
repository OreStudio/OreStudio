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
 * pgTAP tests for the measure a market series states.
 *
 * A series says whether its values are a physical observation or a risk-neutral
 * price, and the column is required, so the guarantees are these:
 *
 * - every series the seed holds states a measure that is a member of the closed
 *   set, because a series that states none cannot be created;
 * - the set holds exactly the two members it names, because a third would be a
 *   typo the store could not tell from them;
 * - a write that states a code outside the set is refused, and so is one that
 *   states nothing;
 * - a derived volatility is physical, because no step carries it to the
 *   risk-neutral measure: no derived series the seed holds states otherwise, and
 *   the function that creates a surface blueprint's derived series states it.
 *
 * Run with: pg_prove -d <database> test/marketdata_probability_measure_test.sql
 */

begin;

select plan(7);

select set_config('app.current_tenant_id', ores_utility_system_tenant_id_fn()::text, true);

select is(
    (select count(*)
     from ores_marketdata_market_series_tbl s
     where s.valid_to = ores_utility_infinity_timestamp_fn()
       and not exists (
           select 1
           from ores_refdata_probability_measure_codes_tbl c
           where c.code = s.probability_measure
             and c.tenant_id = ores_utility_system_tenant_id_fn()
             and c.valid_to = ores_utility_infinity_timestamp_fn())),
    0::bigint,
    'every series states a measure the closed set holds');

select is(
    (select count(*)
     from ores_refdata_probability_measure_codes_tbl c
     where c.tenant_id = ores_utility_system_tenant_id_fn()
       and c.valid_to = ores_utility_infinity_timestamp_fn()
       and c.code not in ('physical', 'risk_neutral')),
    0::bigint,
    'the closed set holds the two members it names and no third');

select throws_like(
    $$ insert into ores_marketdata_market_series_tbl (
           id, tenant_id, version, party_id, oresmd_uri, series_subclass,
           probability_measure, provider_code, derivation_kind,
           derivation_config_id, derivation_config_version,
           modified_by, performed_by, change_reason_code, change_commentary)
       select gen_random_uuid(), s.tenant_id, 0, s.party_id, s.oresmd_uri || '-probe',
              s.series_subclass, 'not_a_measure', s.provider_code, 'OBSERVED',
              ores_utility_nil_uuid_fn(), 0, current_user, current_user,
              'system.test', 'a measure the set does not hold'
       from ores_marketdata_market_series_tbl s
       where s.valid_to = ores_utility_infinity_timestamp_fn()
       limit 1 $$,
    'Invalid probability_measure_code%',
    'a series that states a measure outside the set is refused');

select throws_like(
    $$ insert into ores_marketdata_market_series_tbl (
           id, tenant_id, version, party_id, oresmd_uri, series_subclass,
           probability_measure, provider_code, derivation_kind,
           derivation_config_id, derivation_config_version,
           modified_by, performed_by, change_reason_code, change_commentary)
       select gen_random_uuid(), s.tenant_id, 0, s.party_id, s.oresmd_uri || '-silent',
              s.series_subclass, '', s.provider_code, 'OBSERVED',
              ores_utility_nil_uuid_fn(), 0, current_user, current_user,
              'system.test', 'a series that states no measure'
       from ores_marketdata_market_series_tbl s
       where s.valid_to = ores_utility_infinity_timestamp_fn()
       limit 1 $$,
    'Invalid probability_measure_code%',
    'a series that states no measure is refused');

select is(
    (select count(*)
     from ores_marketdata_market_series_tbl s
     where s.valid_to = ores_utility_infinity_timestamp_fn()
       and s.derivation_kind = 'FX_VOL_DERIVATION'
       and s.probability_measure <> 'physical'),
    0::bigint,
    'no derived FX volatility series states a measure other than physical');

-- The interest rate derivation lifts its level by the volatility risk premium, so its values
-- are risk-neutral levels.
select is(
    (select count(*)
     from ores_marketdata_market_series_tbl s
     where s.valid_to = ores_utility_infinity_timestamp_fn()
       and s.derivation_kind = 'IR_VOL_DERIVATION'
       and s.probability_measure <> 'risk_neutral'),
    0::bigint,
    'no derived interest rate volatility series states a measure other than risk_neutral');

-- The series is created in one statement and read in the next, because a statement does not
-- see the rows a function it calls inserts.
create temporary table t_probe on commit drop as
select * from ores_marketdata_publish_surface_series_fn(
    ores_utility_system_tenant_id_fn(),
    ores_iam_account_parties_system_party_id_fn(ores_utility_system_tenant_id_fn()),
    'EUR', 'HUF', 'EURHUF_MEASURE_PROBE');

select is(
    (select s.probability_measure
     from t_probe f
     join ores_marketdata_market_series_tbl s on s.id = f.quotes_series_id
     where s.valid_to = ores_utility_infinity_timestamp_fn()),
    'physical',
    'a surface blueprint''s derived quote series is created physical');

select * from finish();

rollback;
