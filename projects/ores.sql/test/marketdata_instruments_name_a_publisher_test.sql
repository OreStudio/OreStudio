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
 * Every vendor instrument names a publisher the catalogue holds.
 *
 * An instrument is an id a publisher states a quote in, so an instrument whose
 * provider has no active row names a publisher that does not exist: nothing ever
 * states that id, and a reader of the catalogue cannot tell what it is. A seed
 * that outlives the publisher it was written for leaves exactly those rows
 * behind, which is what a retired publisher's instruments are.
 *
 * Run as ORES_TEST_DB_USER: pg_prove -d <database> test/marketdata_instruments_name_a_publisher_test.sql
 */

begin;

select plan(2);

select ok(
    (select count(*) from ores_marketdata_market_data_vendor_instruments_tbl
     where valid_to = ores_utility_infinity_timestamp_fn()) > 0,
    'the scan reads the vendor instruments'
);

select is(
    (select count(*)::int
     from ores_marketdata_market_data_vendor_instruments_tbl v
     where v.valid_to = ores_utility_infinity_timestamp_fn()
       and not exists (
           select 1 from ores_marketdata_providers_tbl p
           where p.tenant_id = ores_utility_system_tenant_id_fn()
             and p.code = v.provider_code
             and p.valid_to = ores_utility_infinity_timestamp_fn())),
    0,
    'every vendor instrument names a publisher the catalogue holds'
);

select * from finish();
rollback;
