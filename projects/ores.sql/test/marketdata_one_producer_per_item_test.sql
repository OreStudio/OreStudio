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
 * pgTAP tests for the one-producer rule of a fixing item.
 *
 * The architecture says a fixing item has one producer at a time: the source the
 * system party routes the item's publisher to. A second producer is not a
 * disagreement the store can show, because both publishes succeed and the series
 * table then holds two series for one item, so a reader cannot say which number
 * is official.
 *
 * The catalogue is where the rule is checked. A vendor instrument states the
 * provider that mints it and, for an =oresmd= id, the address its value takes, so
 * two providers mapping one address are two producers of one item. This suite
 * refuses that where a route for the publisher exists, which is the moment the
 * item is actually produced: a provider that maps an item it is not routed is
 * not producing it. The second rule states the same thing where a reader meets
 * it, on the series table: one item, one series.
 *
 * Run with: pg_prove -d <database> test/marketdata_one_producer_per_item_test.sql
 */

begin;

select plan(2);

select set_config('app.current_tenant_id', ores_utility_system_tenant_id_fn()::text, true);

select is(
    (select count(*)
       from (select v.external_id
               from ores_marketdata_market_data_vendor_instruments_tbl v
              where v.id_scheme = 'oresmd'
                and v.valid_to = ores_utility_infinity_timestamp_fn()
                and exists (select 1
                              from ores_marketdata_routes_tbl r
                             where r.publisher_code = v.provider_code
                               and r.valid_to = ores_utility_infinity_timestamp_fn())
              group by v.external_id
             having count(distinct v.provider_code) > 1) item_with_two_producers),
    0::bigint,
    'no routed fixing item is mapped by two providers');

select is(
    (select count(*)
       from ores_marketdata_market_series_tbl s
      where s.valid_to = ores_utility_infinity_timestamp_fn()
        and (s.oresmd_uri like 'oresmd://fx/%type=fixing%'
             or s.oresmd_uri like 'oresmd://ir/%type=fixing%')
        and (select count(distinct s2.provider_code)
               from ores_marketdata_market_series_tbl s2
              where s2.valid_to = ores_utility_infinity_timestamp_fn()
                and s2.oresmd_uri = s.oresmd_uri) > 1),
    0::bigint,
    'no fixing item is held by more than one series');

select * from finish();

rollback;
