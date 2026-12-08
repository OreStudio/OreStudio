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
 * The refdata.fx_forward_blueprints dataset publishes one blueprint for every pair
 * it stages. Each pair has a convention and a curve configuration in each currency,
 * and every pair an FX volatility surface blueprint names has a forward blueprint,
 * because a surface reads the forward set of its pair. A second publish writes
 * nothing.
 *
 * Run with: pg_prove -d <database> test/refdata_fx_forward_blueprints_publish_test.sql
 */

begin;

select plan(7);

create temporary table t_party on commit drop as
select id from ores_refdata_read_system_party_fn(ores_utility_system_tenant_id_fn());

select set_config('app.current_tenant_id', ores_utility_system_tenant_id_fn()::text, true);
select set_config('app.visible_party_ids', '{' || (select id::text from t_party) || '}', true);

create temporary table t_dataset on commit drop as
select id from ores_dq_datasets_tbl
where code = 'refdata.fx_forward_blueprints'
  and valid_to = ores_utility_infinity_timestamp_fn();

select lives_ok(
    format($$select * from ores_refdata_publish_fx_forward_blueprints_from_dq_fn(%L::uuid, ores_utility_system_tenant_id_fn(), 'upsert', '{}'::jsonb)$$,
        (select id from t_dataset)),
    'the blueprints dataset publishes into the system tenant');

create temporary view t_blueprints as
select * from ores_refdata_fx_forward_blueprints_tbl
where tenant_id = ores_utility_system_tenant_id_fn()
  and valid_to = ores_utility_infinity_timestamp_fn();

select is(
    (select count(*)::int from t_blueprints),
    (select count(*)::int from ores_dq_fx_forward_blueprints_artefact_tbl
     where dataset_id = (select id from t_dataset)),
    'every staged blueprint is published');

select is(
    (select count(*)::int from t_blueprints where party_id <> (select id from t_party)),
    0,
    'every blueprint belongs to the system party');

select is(
    (select string_agg(b.base_currency_code || '/' || b.quote_currency_code, ', ')
     from t_blueprints b
     where not exists (
         select 1 from ores_refdata_currency_pair_conventions_tbl c
         where c.tenant_id = ores_utility_system_tenant_id_fn()
           and c.pair_code = b.base_currency_code || '/' || b.quote_currency_code
           and c.valid_to = ores_utility_infinity_timestamp_fn())),
    null,
    'every blueprint names a pair that has a convention');

select is(
    (select string_agg(distinct code, ', ')
     from (select base_currency_code as code from t_blueprints
           union select quote_currency_code from t_blueprints) currencies
     where not exists (
         select 1 from ores_refdata_ir_curve_bootstrap_configs_tbl c
         where c.tenant_id = ores_utility_system_tenant_id_fn()
           and c.currency_code = currencies.code
           and c.valid_to = ores_utility_infinity_timestamp_fn())),
    null,
    'every currency of a blueprint has a curve configuration');

select is(
    (select string_agg(s.base_currency_code || '/' || s.quote_currency_code, ', ')
     from ores_refdata_fx_vol_surface_blueprints_tbl s
     where s.tenant_id = ores_utility_system_tenant_id_fn()
       and s.valid_to = ores_utility_infinity_timestamp_fn()
       and not exists (
           select 1 from t_blueprints b
           where b.base_currency_code = s.base_currency_code
             and b.quote_currency_code = s.quote_currency_code)),
    null,
    'every pair a surface blueprint names has a forward blueprint');

select is(
    (select coalesce(sum(record_count), 0)::int
     from ores_refdata_publish_fx_forward_blueprints_from_dq_fn(
         (select id from t_dataset), ores_utility_system_tenant_id_fn(), 'upsert', '{}'::jsonb)
     where action = 'inserted'),
    0,
    'a second publish inserts nothing');

select * from finish();

rollback;
