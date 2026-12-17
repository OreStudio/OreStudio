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
 * Every currency the IBOR seed covers holds an UNSECURED family: one FUNDING
 * anchor that discounts itself, and every other IBOR index of the currency as a
 * PROJECTION that discounts off that anchor. Each member reads the same quotes
 * as the IBOR blueprint of its index in the OIS family, and writes its own
 * output series.
 *
 * Run as ORES_TEST_DB_USER: pg_prove -d <database> test/refdata_unsecured_curve_families_test.sql
 */

begin;

select plan(7);

select set_config('app.current_tenant_id', ores_utility_system_tenant_id_fn()::text, true);

create temporary table t_members on commit drop as
select c.id, c.name, c.currency_code, c.curve_family_role, c.discount_curve_config_id,
       c.output_series_id
from ores_refdata_ir_curve_bootstrap_configs_tbl c
where c.tenant_id = ores_utility_system_tenant_id_fn()
  and c.funding_basis_code = 'UNSECURED'
  and c.valid_to = ores_utility_infinity_timestamp_fn();

create temporary table t_sources on commit drop as
select c.id, c.name, c.currency_code
from ores_refdata_ir_curve_bootstrap_configs_tbl c
where c.tenant_id = ores_utility_system_tenant_id_fn()
  and c.funding_basis_code = 'OIS'
  and c.curve_family_role = 'PROJECTION'
  and c.valid_to = ores_utility_infinity_timestamp_fn();

select is(
    (select array_agg(currency_code order by currency_code) from t_members
     where curve_family_role = 'FUNDING'),
    (select array_agg(distinct currency_code order by currency_code) from t_sources),
    'every currency with an IBOR index has exactly one unsecured anchor'
);

select is(
    (select count(*)::int from t_sources s
     where not exists (select 1 from t_members m where m.name = s.name || '-UNSECURED')),
    0,
    'every IBOR index of the OIS family has a member in the unsecured family'
);

select is(
    (select count(*)::int from t_members
     where curve_family_role = 'FUNDING' and discount_curve_config_id is not null),
    0,
    'an unsecured anchor discounts itself'
);

select is(
    (select count(*)::int from t_members m
     where m.curve_family_role = 'PROJECTION'
       and not exists (select 1 from t_members a
                        where a.id = m.discount_curve_config_id
                          and a.curve_family_role = 'FUNDING'
                          and a.currency_code = m.currency_code)),
    0,
    'every unsecured projection discounts off its own currency''s anchor'
);

select is(
    (select count(*)::int from t_members m
     join t_sources s on m.name = s.name || '-UNSECURED'
     where (select array_agg(p.market_series_id::text || p.curve_role_code || p.end_tenor_code
                             order by p.sequence_index)
              from ores_refdata_ir_curve_bootstrap_pillars_tbl p
             where p.bootstrap_config_id = m.id
               and p.valid_to = ores_utility_infinity_timestamp_fn())
           is distinct from
           (select array_agg(p.market_series_id::text || p.curve_role_code || p.end_tenor_code
                             order by p.sequence_index)
              from ores_refdata_ir_curve_bootstrap_pillars_tbl p
             where p.bootstrap_config_id = s.id
               and p.valid_to = ores_utility_infinity_timestamp_fn())),
    0,
    'every member reads the pillars of the same index in the OIS family'
);

select is(
    (select count(*)::int from t_members m
     where not exists (
         select 1 from ores_marketdata_market_series_tbl s
         where s.id = m.output_series_id
           and s.oresmd_uri = ores_marketdata_curve_series_uri_fn(m.currency_code, 'discount', m.name)
           and s.valid_to = ores_utility_infinity_timestamp_fn())),
    0,
    'every member writes its own output series at the address its name gives'
);

select is(
    (select count(*)::int from t_members m
     join ores_refdata_ir_curve_bootstrap_configs_tbl c
       on c.output_series_id = m.output_series_id
      and c.id <> m.id
      and c.valid_to = ores_utility_infinity_timestamp_fn()),
    0,
    'no other blueprint writes to a member''s output series'
);

select * from finish();
rollback;
