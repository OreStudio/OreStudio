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
 * The platform's own quotes are filed under a publisher and not under a method.
 *
 * The FX volatility quotes are the platform's computation over the fixings it
 * already holds. They are filed under orestudio, the publisher of the platform's
 * own arithmetic, because a party subscribes to them and calibrates its own
 * surface from them. A provider named for a derivation says how a value was made
 * and never who owns it, and the series already states how it was made in its
 * derivation kind.
 *
 * Run as ORES_TEST_DB_USER: pg_prove -d <database> test/marketdata_platform_publisher_test.sql
 */

begin;

select plan(4);

select is(
    ores_marketdata_validate_provider_fn(
        'a0000000-0000-0000-0000-00000000c0de'::uuid, 'orestudio'),
    'orestudio',
    'a party may name orestudio, so a party may subscribe to the platform''s own quotes'
);

select is(
    (select count(*)::int from ores_marketdata_providers_tbl
     where code = 'derived'
       and valid_to = ores_utility_infinity_timestamp_fn()),
    0,
    'no provider is named for a derivation'
);

select is(
    (select count(*)::int from ores_marketdata_market_series_tbl
     where derivation_kind = 'FX_VOL_DERIVATION'
       and provider_code <> 'orestudio'
       and valid_to = ores_utility_infinity_timestamp_fn()),
    0,
    'every FX volatility quote series names the publisher of the platform''s arithmetic'
);

select is(
    (select count(*)::int from ores_marketdata_market_data_vendor_instruments_tbl
     where id_scheme = 'derived_fx_vol'
       and provider_code <> 'orestudio'
       and valid_to = ores_utility_infinity_timestamp_fn()),
    0,
    'every instrument the derived source serves names it too'
);

select * from finish();
rollback;
