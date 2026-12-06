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
 * A subscription interval and a demand interval are kept per feed.
 *
 * A party can reach one publisher through two feeds, such as the Bank of
 * Canada's FX rates and its CORRA fixing. The usage recorder opens every
 * interval of one sync at the same instant, so the two intervals of such a
 * party share the party, the publisher and the start, and differ only in the
 * feed. The natural key of each table includes the feed, so both are stored.
 *
 * Run with: pg_prove -d <database> test/marketdata_subscription_interval_feeds_test.sql
 */

begin;

select plan(4);

select set_config('app.current_tenant_id', ores_utility_system_tenant_id_fn()::text, true);

create temporary table t_fixture on commit drop as
select
    (select id from ores_refdata_parties_tbl
      where tenant_id = ores_utility_system_tenant_id_fn()
        and valid_to = ores_utility_infinity_timestamp_fn()
      order by id limit 1) as party_id,
    (select username from ores_iam_accounts_tbl
      where tenant_id = ores_utility_system_tenant_id_fn()
        and valid_to = ores_utility_infinity_timestamp_fn()
      order by username limit 1) as actor,
    timestamptz '2001-02-03 04:05:06+00' as opened_at;

create temporary table t_feeds on commit drop as
select id, name
from ores_marketdata_feeds_tbl
where tenant_id = ores_utility_system_tenant_id_fn()
  and valid_to = ores_utility_infinity_timestamp_fn()
  and publisher_code = 'boc'
order by name
limit 2;

select is(
    (select count(*)::int from t_feeds), 2,
    'the Bank of Canada is reached through two feeds');

select lives_ok(
    $$insert into ores_marketdata_subscription_intervals_tbl (
          id, tenant_id, version, party_id, provider_code, feed_id, interval_from,
          display, non_display, derived, interval_to,
          modified_by, performed_by, change_reason_code, change_commentary,
          valid_from, valid_to)
      select gen_random_uuid(), ores_utility_system_tenant_id_fn(), 0,
             x.party_id, 'boc', f.id, x.opened_at,
             false, true, false, null,
             x.actor, x.actor, 'system.test', 'Feed key pgTAP fixture',
             now(), ores_utility_infinity_timestamp_fn()
      from t_fixture x cross join t_feeds f$$,
    'two subscription intervals that open together through two feeds are both stored');

select lives_ok(
    $$insert into ores_marketdata_demand_intervals_tbl (
          id, tenant_id, version, party_id, provider_code, feed_id, oresmd_uri,
          interval_from, interval_to,
          modified_by, performed_by, change_reason_code, change_commentary,
          valid_from, valid_to)
      select gen_random_uuid(), ores_utility_system_tenant_id_fn(), 0,
             x.party_id, 'boc', f.id, 'oresmd://fx/EUR?type=quote&instrument=fx_spot&quote=rate&ccy=CAD', x.opened_at, null,
             x.actor, x.actor, 'system.test', 'Feed key pgTAP fixture',
             now(), ores_utility_infinity_timestamp_fn()
      from t_fixture x cross join t_feeds f$$,
    'two demand intervals of one item that open together through two feeds are both stored');

select throws_ok(
    $$insert into ores_marketdata_subscription_intervals_tbl (
          id, tenant_id, version, party_id, provider_code, feed_id, interval_from,
          display, non_display, derived, interval_to,
          modified_by, performed_by, change_reason_code, change_commentary,
          valid_from, valid_to)
      select gen_random_uuid(), ores_utility_system_tenant_id_fn(), 0,
             x.party_id, 'boc', f.id, x.opened_at,
             false, true, false, null,
             x.actor, x.actor, 'system.test', 'Feed key pgTAP fixture',
             now(), ores_utility_infinity_timestamp_fn()
      from t_fixture x cross join (select id from t_feeds order by name limit 1) f$$,
    '23505',
    null,
    'a second interval of the same party, publisher, feed and start is refused');

select * from finish();

rollback;
