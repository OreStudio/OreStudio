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
 * The Fixing Publishers' Instruments
 *
 * Every fixing item the simulator states is an instrument of the administrator
 * that owns it, written in that administrator's notation and mapped to the item
 * itself: =WMR1000NYC AUDJPY= for a WM/R cut, =USD LIBOR 3M= for a rate setting.
 * The item does not move; only the provider that states it does, which is what
 * makes the same fixing read as the administrator's rather than as the
 * simulator's.
 *
 * No id is written by hand. tools/vendor_catalogue writes the block between the
 * markers below from the staged configs: it names the administrator every fixing
 * belongs to, calls that administrator's notation to write the id, and reads
 * every id back, so an id that does not read back stops the generation. An index
 * whose administrator publishes it through a public adapter, such as SOFR at the
 * New York Fed, is not in the block: that adapter holds the item.
 *
 * This script is idempotent.
 */

\echo '--- Fixing Publishers: Instruments and Mappings ---'

-- The fixings the simulator states, each under the administrator that publishes
-- it, in that administrator's notation.
create temporary table t_fixing_publisher_inventory (
    provider_code text, id_scheme text, external_id text, field text, oresmd_uri text
);

-- BEGIN GENERATED fixing ids: tools/vendor_catalogue writes this block, see the header
    -- 100 fixing(s), each under the administrator that publishes it
    insert into t_fixing_publisher_inventory (provider_code, id_scheme, external_id,
        field, oresmd_uri) values
    ('wmr', 'wmr_cut', 'WMR1500TKY AUDJPY', 'value', 'oresmd://fx/AUD?type=fixing&index=fx&source=WMR1500TKY&ccy=JPY'),
    ('wmr', 'wmr_cut', 'WMR1000NYC AUDNZD', 'value', 'oresmd://fx/AUD?type=fixing&index=fx&source=WMR1000NYC&ccy=NZD'),
    ('wmr', 'wmr_cut', 'WMR1000NYC AUDUSD', 'value', 'oresmd://fx/AUD?type=fixing&index=fx&source=WMR1000NYC&ccy=USD'),
    ('wmr', 'wmr_cut', 'WMR1500TKY CADJPY', 'value', 'oresmd://fx/CAD?type=fixing&index=fx&source=WMR1500TKY&ccy=JPY'),
    ('wmr', 'wmr_cut', 'WMR1500TKY CHFJPY', 'value', 'oresmd://fx/CHF?type=fixing&index=fx&source=WMR1500TKY&ccy=JPY'),
    ('wmr', 'wmr_cut', 'WMR1200LON EURAUD', 'value', 'oresmd://fx/EUR?type=fixing&index=fx&source=WMR1200LON&ccy=AUD'),
    ('wmr', 'wmr_cut', 'WMR1200LON EURCAD', 'value', 'oresmd://fx/EUR?type=fixing&index=fx&source=WMR1200LON&ccy=CAD'),
    ('wmr', 'wmr_cut', 'WMR1200LON EURCHF', 'value', 'oresmd://fx/EUR?type=fixing&index=fx&source=WMR1200LON&ccy=CHF'),
    ('wmr', 'wmr_cut', 'WMR1600LON EURGBP', 'value', 'oresmd://fx/EUR?type=fixing&index=fx&source=WMR1600LON&ccy=GBP'),
    ('wmr', 'wmr_cut', 'WMR1500TKY EURJPY', 'value', 'oresmd://fx/EUR?type=fixing&index=fx&source=WMR1500TKY&ccy=JPY'),
    ('wmr', 'wmr_cut', 'WMR1200LON EURNOK', 'value', 'oresmd://fx/EUR?type=fixing&index=fx&source=WMR1200LON&ccy=NOK'),
    ('wmr', 'wmr_cut', 'WMR1200LON EURSEK', 'value', 'oresmd://fx/EUR?type=fixing&index=fx&source=WMR1200LON&ccy=SEK'),
    ('wmr', 'wmr_cut', 'WMR1200LON EURUSD', 'value', 'oresmd://fx/EUR?type=fixing&index=fx&source=WMR1200LON&ccy=USD'),
    ('wmr', 'wmr_cut', 'WMR1600LON GBPCHF', 'value', 'oresmd://fx/GBP?type=fixing&index=fx&source=WMR1600LON&ccy=CHF'),
    ('wmr', 'wmr_cut', 'WMR1500TKY GBPJPY', 'value', 'oresmd://fx/GBP?type=fixing&index=fx&source=WMR1500TKY&ccy=JPY'),
    ('wmr', 'wmr_cut', 'WMR1600LON GBPUSD', 'value', 'oresmd://fx/GBP?type=fixing&index=fx&source=WMR1600LON&ccy=USD'),
    ('wmr', 'wmr_cut', 'WMR1500TKY NZDJPY', 'value', 'oresmd://fx/NZD?type=fixing&index=fx&source=WMR1500TKY&ccy=JPY'),
    ('wmr', 'wmr_cut', 'WMR1000NYC NZDUSD', 'value', 'oresmd://fx/NZD?type=fixing&index=fx&source=WMR1000NYC&ccy=USD'),
    ('wmr', 'wmr_cut', 'WMR1000NYC USDBRL', 'value', 'oresmd://fx/USD?type=fixing&index=fx&source=WMR1000NYC&ccy=BRL'),
    ('wmr', 'wmr_cut', 'WMR1230NYC USDCAD', 'value', 'oresmd://fx/USD?type=fixing&index=fx&source=WMR1230NYC&ccy=CAD'),
    ('wmr', 'wmr_cut', 'WMR1000NYC USDCHF', 'value', 'oresmd://fx/USD?type=fixing&index=fx&source=WMR1000NYC&ccy=CHF'),
    ('wmr', 'wmr_cut', 'WMR1000NYC USDCLP', 'value', 'oresmd://fx/USD?type=fixing&index=fx&source=WMR1000NYC&ccy=CLP'),
    ('wmr', 'wmr_cut', 'WMR1000NYC USDCOP', 'value', 'oresmd://fx/USD?type=fixing&index=fx&source=WMR1000NYC&ccy=COP'),
    ('wmr', 'wmr_cut', 'WMR1000NYC USDCZK', 'value', 'oresmd://fx/USD?type=fixing&index=fx&source=WMR1000NYC&ccy=CZK'),
    ('wmr', 'wmr_cut', 'WMR1000NYC USDDKK', 'value', 'oresmd://fx/USD?type=fixing&index=fx&source=WMR1000NYC&ccy=DKK'),
    ('wmr', 'wmr_cut', 'WMR1000NYC USDHKD', 'value', 'oresmd://fx/USD?type=fixing&index=fx&source=WMR1000NYC&ccy=HKD'),
    ('wmr', 'wmr_cut', 'WMR1200BUD USDHUF', 'value', 'oresmd://fx/USD?type=fixing&index=fx&source=WMR1200BUD&ccy=HUF'),
    ('wmr', 'wmr_cut', 'WMR1000NYC USDILS', 'value', 'oresmd://fx/USD?type=fixing&index=fx&source=WMR1000NYC&ccy=ILS'),
    ('wmr', 'wmr_cut', 'WMR1000NYC USDINR', 'value', 'oresmd://fx/USD?type=fixing&index=fx&source=WMR1000NYC&ccy=INR'),
    ('wmr', 'wmr_cut', 'WMR1500TKY USDJPY', 'value', 'oresmd://fx/USD?type=fixing&index=fx&source=WMR1500TKY&ccy=JPY'),
    ('wmr', 'wmr_cut', 'WMR1000NYC USDKRW', 'value', 'oresmd://fx/USD?type=fixing&index=fx&source=WMR1000NYC&ccy=KRW'),
    ('wmr', 'wmr_cut', 'WMR1230NYC USDMXN', 'value', 'oresmd://fx/USD?type=fixing&index=fx&source=WMR1230NYC&ccy=MXN'),
    ('wmr', 'wmr_cut', 'WMR1000NYC USDNOK', 'value', 'oresmd://fx/USD?type=fixing&index=fx&source=WMR1000NYC&ccy=NOK'),
    ('wmr', 'wmr_cut', 'WMR1100WAR USDPLN', 'value', 'oresmd://fx/USD?type=fixing&index=fx&source=WMR1100WAR&ccy=PLN'),
    ('wmr', 'wmr_cut', 'WMR1000NYC USDSEK', 'value', 'oresmd://fx/USD?type=fixing&index=fx&source=WMR1000NYC&ccy=SEK'),
    ('wmr', 'wmr_cut', 'WMR1000NYC USDSGD', 'value', 'oresmd://fx/USD?type=fixing&index=fx&source=WMR1000NYC&ccy=SGD'),
    ('wmr', 'wmr_cut', 'WMR1000NYC USDTRY', 'value', 'oresmd://fx/USD?type=fixing&index=fx&source=WMR1000NYC&ccy=TRY'),
    ('wmr', 'wmr_cut', 'WMR1000NYC USDTWD', 'value', 'oresmd://fx/USD?type=fixing&index=fx&source=WMR1000NYC&ccy=TWD'),
    ('wmr', 'wmr_cut', 'WMR1000NYC USDZAR', 'value', 'oresmd://fx/USD?type=fixing&index=fx&source=WMR1000NYC&ccy=ZAR'),
    ('iba', 'setting', 'CHF LIBOR 3M', 'value', 'oresmd://ir/CHF?type=fixing&index=ibor&name=LIBOR&tenor=3M'),
    ('iba', 'setting', 'CHF LIBOR 6M', 'value', 'oresmd://ir/CHF?type=fixing&index=ibor&name=LIBOR&tenor=6M'),
    ('snb', 'setting', 'CHF SARON', 'value', 'oresmd://ir/CHF?type=fixing&index=ibor&name=SARON'),
    ('hkab', 'setting', 'CNH HIBOR', 'value', 'oresmd://ir/CNH?type=fixing&index=ibor&name=HIBOR'),
    ('nifc', 'setting', 'CNY SHIBOR', 'value', 'oresmd://ir/CNY?type=fixing&index=ibor&name=SHIBOR'),
    ('banrep', 'setting', 'COP IBR', 'value', 'oresmd://ir/COP?type=fixing&index=ibor&name=IBR'),
    ('banrep', 'setting', 'COP IBR 3M', 'value', 'oresmd://ir/COP?type=fixing&index=ibor&name=IBR&tenor=3M'),
    ('danmarks-nationalbank', 'setting', 'DKK DESTR', 'value', 'oresmd://ir/DKK?type=fixing&index=ibor&name=DESTR'),
    ('emmi', 'setting', 'EUR EURIBOR 12M', 'value', 'oresmd://ir/EUR?type=fixing&index=ibor&name=EURIBOR&tenor=12M'),
    ('emmi', 'setting', 'EUR EURIBOR 1M', 'value', 'oresmd://ir/EUR?type=fixing&index=ibor&name=EURIBOR&tenor=1M'),
    ('emmi', 'setting', 'EUR EURIBOR 1W', 'value', 'oresmd://ir/EUR?type=fixing&index=ibor&name=EURIBOR&tenor=1W'),
    ('emmi', 'setting', 'EUR EURIBOR 6M', 'value', 'oresmd://ir/EUR?type=fixing&index=ibor&name=EURIBOR&tenor=6M'),
    ('iba', 'setting', 'GBP LIBOR 12M', 'value', 'oresmd://ir/GBP?type=fixing&index=ibor&name=LIBOR&tenor=12M'),
    ('iba', 'setting', 'GBP LIBOR 1M', 'value', 'oresmd://ir/GBP?type=fixing&index=ibor&name=LIBOR&tenor=1M'),
    ('iba', 'setting', 'GBP LIBOR 1W', 'value', 'oresmd://ir/GBP?type=fixing&index=ibor&name=LIBOR&tenor=1W'),
    ('iba', 'setting', 'GBP LIBOR 3M', 'value', 'oresmd://ir/GBP?type=fixing&index=ibor&name=LIBOR&tenor=3M'),
    ('iba', 'setting', 'GBP LIBOR 6M', 'value', 'oresmd://ir/GBP?type=fixing&index=ibor&name=LIBOR&tenor=6M'),
    ('hkab', 'setting', 'HKD HIBOR 1M', 'value', 'oresmd://ir/HKD?type=fixing&index=ibor&name=HIBOR&tenor=1M'),
    ('hkab', 'setting', 'HKD HIBOR 2W', 'value', 'oresmd://ir/HKD?type=fixing&index=ibor&name=HIBOR&tenor=2W'),
    ('hkab', 'setting', 'HKD HIBOR 3M', 'value', 'oresmd://ir/HKD?type=fixing&index=ibor&name=HIBOR&tenor=3M'),
    ('hkab', 'setting', 'HKD HONIA', 'value', 'oresmd://ir/HKD?type=fixing&index=ibor&name=HONIA'),
    ('mnb', 'setting', 'HUF HUFONIA', 'value', 'oresmd://ir/HUF?type=fixing&index=ibor&name=HUFONIA'),
    ('boi', 'setting', 'ILS SHIR', 'value', 'oresmd://ir/ILS?type=fixing&index=ibor&name=SHIR'),
    ('fbil', 'setting', 'INR MIBOR', 'value', 'oresmd://ir/INR?type=fixing&index=ibor&name=MIBOR'),
    ('iba', 'setting', 'JPY LIBOR 1M', 'value', 'oresmd://ir/JPY?type=fixing&index=ibor&name=LIBOR&tenor=1M'),
    ('iba', 'setting', 'JPY LIBOR 3M', 'value', 'oresmd://ir/JPY?type=fixing&index=ibor&name=LIBOR&tenor=3M'),
    ('bok', 'setting', 'KRW KOFR', 'value', 'oresmd://ir/KRW?type=fixing&index=ibor&name=KOFR'),
    ('rbnz', 'setting', 'NZD NZONIA', 'value', 'oresmd://ir/NZD?type=fixing&index=ibor&name=NZONIA'),
    ('nbp', 'setting', 'PLN POLONIA', 'value', 'oresmd://ir/PLN?type=fixing&index=ibor&name=POLONIA'),
    ('bist', 'setting', 'TRY TLREF', 'value', 'oresmd://ir/TRY?type=fixing&index=ibor&name=TLREF'),
    ('tba', 'setting', 'TWD TAIBOR', 'value', 'oresmd://ir/TWD?type=fixing&index=ibor&name=TAIBOR'),
    ('iba', 'setting', 'USD LIBOR 1M', 'value', 'oresmd://ir/USD?type=fixing&index=ibor&name=LIBOR&tenor=1M'),
    ('iba', 'setting', 'USD LIBOR 6M', 'value', 'oresmd://ir/USD?type=fixing&index=ibor&name=LIBOR&tenor=6M'),
    ('sarb', 'setting', 'ZAR ZARONIA', 'value', 'oresmd://ir/ZAR?type=fixing&index=ibor&name=ZARONIA'),
    ('ice', 'ice_ticker', 'EUR.ISR.10Y', 'value', 'oresmd://ir/EUR?type=fixing&index=swap&tenor=10Y'),
    ('ice', 'ice_ticker', 'EUR.ISR.1Y', 'value', 'oresmd://ir/EUR?type=fixing&index=swap&tenor=1Y'),
    ('ice', 'ice_ticker', 'EUR.ISR.15Y', 'value', 'oresmd://ir/EUR?type=fixing&index=swap&tenor=15Y'),
    ('ice', 'ice_ticker', 'EUR.ISR.20Y', 'value', 'oresmd://ir/EUR?type=fixing&index=swap&tenor=20Y'),
    ('ice', 'ice_ticker', 'EUR.ISR.2Y', 'value', 'oresmd://ir/EUR?type=fixing&index=swap&tenor=2Y'),
    ('ice', 'ice_ticker', 'EUR.ISR.30Y', 'value', 'oresmd://ir/EUR?type=fixing&index=swap&tenor=30Y'),
    ('ice', 'ice_ticker', 'EUR.ISR.3Y', 'value', 'oresmd://ir/EUR?type=fixing&index=swap&tenor=3Y'),
    ('ice', 'ice_ticker', 'EUR.ISR.5Y', 'value', 'oresmd://ir/EUR?type=fixing&index=swap&tenor=5Y'),
    ('ice', 'ice_ticker', 'EUR.ISR.7Y', 'value', 'oresmd://ir/EUR?type=fixing&index=swap&tenor=7Y'),
    ('ice', 'ice_ticker', 'GBP.ISR.10Y', 'value', 'oresmd://ir/GBP?type=fixing&index=swap&tenor=10Y'),
    ('ice', 'ice_ticker', 'GBP.ISR.1Y', 'value', 'oresmd://ir/GBP?type=fixing&index=swap&tenor=1Y'),
    ('ice', 'ice_ticker', 'GBP.ISR.15Y', 'value', 'oresmd://ir/GBP?type=fixing&index=swap&tenor=15Y'),
    ('ice', 'ice_ticker', 'GBP.ISR.20Y', 'value', 'oresmd://ir/GBP?type=fixing&index=swap&tenor=20Y'),
    ('ice', 'ice_ticker', 'GBP.ISR.2Y', 'value', 'oresmd://ir/GBP?type=fixing&index=swap&tenor=2Y'),
    ('ice', 'ice_ticker', 'GBP.ISR.30Y', 'value', 'oresmd://ir/GBP?type=fixing&index=swap&tenor=30Y'),
    ('ice', 'ice_ticker', 'GBP.ISR.3Y', 'value', 'oresmd://ir/GBP?type=fixing&index=swap&tenor=3Y'),
    ('ice', 'ice_ticker', 'GBP.ISR.5Y', 'value', 'oresmd://ir/GBP?type=fixing&index=swap&tenor=5Y'),
    ('ice', 'ice_ticker', 'GBP.ISR.7Y', 'value', 'oresmd://ir/GBP?type=fixing&index=swap&tenor=7Y'),
    ('ice', 'ice_ticker', 'USD.ISR.10Y', 'value', 'oresmd://ir/USD?type=fixing&index=swap&tenor=10Y'),
    ('ice', 'ice_ticker', 'USD.ISR.1Y', 'value', 'oresmd://ir/USD?type=fixing&index=swap&tenor=1Y'),
    ('ice', 'ice_ticker', 'USD.ISR.15Y', 'value', 'oresmd://ir/USD?type=fixing&index=swap&tenor=15Y'),
    ('ice', 'ice_ticker', 'USD.ISR.20Y', 'value', 'oresmd://ir/USD?type=fixing&index=swap&tenor=20Y'),
    ('ice', 'ice_ticker', 'USD.ISR.2Y', 'value', 'oresmd://ir/USD?type=fixing&index=swap&tenor=2Y'),
    ('ice', 'ice_ticker', 'USD.ISR.30Y', 'value', 'oresmd://ir/USD?type=fixing&index=swap&tenor=30Y'),
    ('ice', 'ice_ticker', 'USD.ISR.3Y', 'value', 'oresmd://ir/USD?type=fixing&index=swap&tenor=3Y'),
    ('ice', 'ice_ticker', 'USD.ISR.5Y', 'value', 'oresmd://ir/USD?type=fixing&index=swap&tenor=5Y'),
    ('ice', 'ice_ticker', 'USD.ISR.7Y', 'value', 'oresmd://ir/USD?type=fixing&index=swap&tenor=7Y');
-- END GENERATED fixing ids

-- Every FX pair a spot config quotes fixes at the source of its default cut, and WM/R
-- publishes it. A pair the block above has no id for stops the seed, rather than leaving
-- an average or a fixing of that pair without the fixing it reads.
do $$
declare
    v_stale text;
begin
    select string_agg(distinct s.base_currency_code || '/' || s.quote_currency_code
                      || ' at ' || k.fixing_source_code, '; ')
    into v_stale
    from ores_dq_fx_spot_generation_configs_artefact_tbl s
    join ores_dq_currency_pairs_artefact_tbl p
      on p.base_currency = s.base_currency_code and p.quote_currency = s.quote_currency_code
    join ores_refdata_cut_codes_tbl k
      on k.code = p.default_cut_code and k.valid_to = ores_utility_infinity_timestamp_fn()
    where s.provider_code is not null
      and not exists (
          select 1 from t_fixing_publisher_inventory t
          where t.oresmd_uri = 'oresmd://fx/' || s.base_currency_code
                               || '?type=fixing&index=fx&source=' || k.fixing_source_code
                               || '&ccy=' || s.quote_currency_code);

    if v_stale is not null then
        raise exception 'The FX spot configs quote pairs the fixing publishers seed has no id for: %. Regenerate the seed: see the header of marketdata_vendor_instruments_populate.sql.', v_stale;
    end if;
end $$;

insert into ores_marketdata_market_data_vendor_instruments_tbl (
    id, tenant_id, version, provider_code, id_scheme, external_id, field, minted, deviation_note,
    modified_by, performed_by, change_reason_code, change_commentary
)
select md5(t.provider_code || '|' || t.id_scheme || '|' || t.external_id || '|' || t.field)::uuid,
       ores_utility_system_tenant_id_fn(), 0, t.provider_code, t.id_scheme, t.external_id, t.field,
       false, '', current_user, current_user, 'system.initial_load',
       'Initial population of the fixing publishers'' instruments'
from t_fixing_publisher_inventory t
where not exists (
    select 1 from ores_marketdata_market_data_vendor_instruments_tbl v
    where v.tenant_id = ores_utility_system_tenant_id_fn()
      and v.provider_code = t.provider_code
      and v.id_scheme = t.id_scheme
      and v.external_id = t.external_id
      and v.field = t.field
      and v.valid_to = ores_utility_infinity_timestamp_fn()
);

insert into ores_marketdata_market_data_mappings_tbl (
    id, tenant_id, version, vendor_instrument_id, oresmd_uri, effective_from,
    modified_by, performed_by, change_reason_code, change_commentary
)
select gen_random_uuid(), ores_utility_system_tenant_id_fn(), 0, v.id, t.oresmd_uri,
       timestamptz '2026-01-01 00:00:00+00', current_user, current_user, 'system.initial_load',
       'Initial population of the fixing publishers'' mappings'
from t_fixing_publisher_inventory t
join ores_marketdata_market_data_vendor_instruments_tbl v
  on v.tenant_id = ores_utility_system_tenant_id_fn()
 and v.provider_code = t.provider_code
 and v.id_scheme = t.id_scheme
 and v.external_id = t.external_id
 and v.field = t.field
 and v.valid_to = ores_utility_infinity_timestamp_fn()
where not exists (
    select 1 from ores_marketdata_market_data_mappings_tbl m
    where m.tenant_id = ores_utility_system_tenant_id_fn()
      and m.vendor_instrument_id = v.id
      and m.oresmd_uri = t.oresmd_uri
      and m.valid_to = ores_utility_infinity_timestamp_fn()
);

drop table if exists t_fixing_publisher_inventory;

-- Summary
select v.provider_code, v.id_scheme, count(*) as instruments
from ores_marketdata_market_data_vendor_instruments_tbl v
where v.tenant_id = ores_utility_system_tenant_id_fn()
  and v.valid_to = ores_utility_infinity_timestamp_fn()
  and v.provider_code in ('wmr', 'iba', 'emmi', 'hkab', 'gpw', 'banrep', 'snb',
                          'danmarks-nationalbank', 'mnb', 'bok', 'nbp', 'rbnz', 'sarb',
                          'boi', 'nifc', 'fbil', 'tba', 'bist')
group by 1, 2
order by 1;

\echo '--- Fixing Rate Cards ---'

-- Every source of a reference provider carries a card, so that a party's subscription to a fixing
-- publisher is priced like any other. A source that already has a card keeps it. This file runs
-- after every catalogue, so it prices the sources of all of them. The four administrators that
-- license the use of their benchmarks carry illustrative charges, so a party sees what the same
-- use would cost; every other publisher's card prices at zero. A zero charge means the use is free,
-- not that it is unpriced. A publisher licenses the use of its benchmarks rather than a volume of
-- values, so its card has no per_instrument or per_thousand_ticks component. Its card grants each
-- subscriber the fixings stored before the subscription started, under a history component.
insert into ores_marketdata_rate_card_components_tbl (
    id, tenant_id, version, feed_id, driver, licence_right, currency, charge_micros,
    effective_from, modified_by, performed_by, change_reason_code, change_commentary
)
select gen_random_uuid(), ores_utility_system_tenant_id_fn(), 0, s.id, c.driver,
       c.licence_right, 'USD',
       case when s.publisher_code in ('wmr', 'iba', 'emmi', 'cme') then c.charge_micros else 0 end,
       timestamptz '2026-01-01 00:00:00+00',
       current_user, current_user, 'system.initial_load', 'Initial population of the fixing rate cards'
from ores_marketdata_feeds_tbl s
cross join (values
    ('fixed_per_period',   '',            100000000::bigint),
    ('per_party',          '',             10000000::bigint),
    ('per_licence',        'non_display',   5000000::bigint),
    ('per_licence',        'derived',       8000000::bigint),
    ('history',            '',              2000000::bigint)
) as c(driver, licence_right, charge_micros)
where s.tenant_id = ores_utility_system_tenant_id_fn()
  and s.valid_to = ores_utility_infinity_timestamp_fn()
  and exists (
      select 1 from ores_marketdata_providers_tbl p
      where p.tenant_id = s.tenant_id
        and p.code = s.publisher_code
        and p.kind = 'reference'
        and p.valid_to = ores_utility_infinity_timestamp_fn()
  )
  and not exists (
      select 1 from ores_marketdata_rate_card_components_tbl x
      where x.tenant_id = ores_utility_system_tenant_id_fn()
        and x.feed_id = s.id
        and x.driver = c.driver
        and x.licence_right = c.licence_right
        and x.valid_to = ores_utility_infinity_timestamp_fn()
  );

-- Every other card grants the values stored before a subscription started, free: a card with no
-- history component refuses them, and no source of the installation's catalogue does.
insert into ores_marketdata_rate_card_components_tbl (
    id, tenant_id, version, feed_id, driver, licence_right, currency, charge_micros,
    effective_from, modified_by, performed_by, change_reason_code, change_commentary
)
select gen_random_uuid(), ores_utility_system_tenant_id_fn(), 0, card.feed_id, 'history', '',
       card.currency, 0, card.effective_from,
       current_user, current_user, 'system.initial_load', 'Initial population of the history of the rate cards'
from (
    select distinct on (c.feed_id) c.feed_id, c.currency, c.effective_from
    from ores_marketdata_rate_card_components_tbl c
    where c.tenant_id = ores_utility_system_tenant_id_fn()
      and c.valid_to = ores_utility_infinity_timestamp_fn()
    order by c.feed_id, c.effective_from
) card
where not exists (
    select 1 from ores_marketdata_rate_card_components_tbl x
    where x.tenant_id = ores_utility_system_tenant_id_fn()
      and x.feed_id = card.feed_id
      and x.driver = 'history'
      and x.valid_to = ores_utility_infinity_timestamp_fn()
);

-- A source of a reference provider with no card is one a later catalogue added: rating would bill
-- no party for it, so the count is reported here and should be zero.
select 'reference sources without a rate card' as entity, count(*) as count
from ores_marketdata_feeds_tbl s
join ores_marketdata_providers_tbl p
  on p.tenant_id = s.tenant_id
 and p.code = s.publisher_code
 and p.kind = 'reference'
 and p.valid_to = ores_utility_infinity_timestamp_fn()
where s.tenant_id = ores_utility_system_tenant_id_fn()
  and s.valid_to = ores_utility_infinity_timestamp_fn()
  and not exists (
      select 1 from ores_marketdata_rate_card_components_tbl x
      where x.tenant_id = s.tenant_id
        and x.feed_id = s.id
        and x.valid_to = ores_utility_infinity_timestamp_fn()
  );
