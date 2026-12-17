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
 * A curve series address has one statement in SQL. The builder writes the
 * address the oresmd codec writes for the same curve, which the C++ test
 * datum_curve_series_tests pins to the same strings; it refuses a curve the
 * schema has no row for; and every seeded curve series is one it would write.
 *
 * Run as ORES_TEST_DB_USER: pg_prove -d <database> test/marketdata_curve_series_uri_test.sql
 */

begin;

select plan(9);

select is(
    ores_marketdata_curve_series_uri_fn('EUR', 'discount', 'EUR-ESTR'),
    'oresmd://ir/EUR?type=series&instrument=discount&quote=rate&curve_id=EUR-ESTR',
    'a discount curve is named by its currency and curve id'
);

select is(
    ores_marketdata_curve_series_uri_fn('USD', 'zero', 'USD-SOFR', 'A365'),
    'oresmd://ir/USD?type=series&instrument=zero&quote=rate&curve_id=USD-SOFR&day_counter=A365',
    'a zero curve is named by its currency, curve id and day counter'
);

select throws_ok(
    $$ select ores_marketdata_curve_series_uri_fn('USD', 'zero', 'USD-SOFR') $$,
    '22023', null,
    'a zero curve without a day counter is refused'
);

select throws_ok(
    $$ select ores_marketdata_curve_series_uri_fn('USD', 'discount', 'USD-SOFR', 'A365') $$,
    '22023', null,
    'a discount curve with a day counter is refused'
);

select throws_ok(
    $$ select ores_marketdata_curve_series_uri_fn('USD', 'ir_swap', 'USD-SOFR') $$,
    '22023', null,
    'an instrument that is not a curve is refused'
);

select throws_ok(
    $$ select ores_marketdata_curve_series_uri_fn('USD', 'discount', 'USD&SOFR') $$,
    '22023', null,
    'a curve id holding a delimiter of the address is refused'
);

select ok(
    ores_marketdata_is_curve_series_uri_fn(
        ores_marketdata_curve_series_uri_fn('GBP', 'zero', 'GBP-SONIA', 'A365'))
    and ores_marketdata_is_curve_series_uri_fn(
        ores_marketdata_curve_series_uri_fn('GBP', 'discount', 'GBP-SONIA')),
    'the test accepts what the builder writes'
);

select ok(
    not ores_marketdata_is_curve_series_uri_fn(
        'oresmd://ir/EUR?type=series&instrument=ir_swap&quote=rate&fwd_start=0D&tenor=1D')
    and not ores_marketdata_is_curve_series_uri_fn(
        'oresmd://ir/EUR?type=series&instrument=discount&quote=rate&curve_id=EUR-ESTR&role=FUNDING')
    and not ores_marketdata_is_curve_series_uri_fn(
        'oresmd://ir/EUR?type=series&instrument=zero&quote=yield_spread&curve_id=BANK_EUR_LEND&day_counter=A365')
    and not ores_marketdata_is_curve_series_uri_fn(null),
    'the test refuses a swap series, an address with a field of use, a zero spread, and nothing'
);

select is(
    (select count(*)::int
     from ores_marketdata_market_series_tbl s
     where s.valid_to = ores_utility_infinity_timestamp_fn()
       and s.oresmd_uri ~ '^oresmd://ir/[^?]*[?]type=series&instrument=(discount|zero)&quote=rate&'
       and not ores_marketdata_is_curve_series_uri_fn(s.oresmd_uri)),
    0,
    'every stored curve series is an address the builder writes'
);

select * from finish();

rollback;
