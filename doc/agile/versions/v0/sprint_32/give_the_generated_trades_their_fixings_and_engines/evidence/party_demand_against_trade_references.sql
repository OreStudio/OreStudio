-- The distinct addresses Acme's trades name, the distinct items Acme's routed
-- providers map, and the addresses in both; then the routed items by asset
-- class, type and instrument. Every row is the current version, as
-- ores_trading_market_references_fn reads it with no as-of. A tenant with no
-- trades reads 0 trade addresses, which the first column shows apart from an
-- overlap of 0.
with t as (
    select id from ores_iam_tenants_tbl
    where code = 'acme_corporation' and valid_to = ores_utility_infinity_timestamp_fn()
), trades as (
    select coalesce(array_agg(id), '{}') as ids from ores_trading_trades_tbl
    where tenant_id = (select id from t) and valid_to = ores_utility_infinity_timestamp_fn()
), refs as (
    select distinct r.oresmd_uri
    from ores_trading_market_references_fn((select id from t), (select ids from trades)) r
), routed as (
    select distinct r.publisher_code from ores_marketdata_routes_tbl r
    where r.tenant_id = (select id from t) and r.valid_to = ores_utility_infinity_timestamp_fn()
), mapped as (
    select distinct m.oresmd_uri
    from ores_marketdata_market_data_mappings_tbl m
    join ores_marketdata_market_data_vendor_instruments_tbl v on v.id = m.vendor_instrument_id
    where m.valid_to = ores_utility_infinity_timestamp_fn()
      and v.valid_to = ores_utility_infinity_timestamp_fn()
      and v.provider_code in (select publisher_code from routed)
)
select (select count(*) from refs) as trade_addresses,
       (select count(*) from mapped) as routed_items,
       (select count(*) from refs where oresmd_uri in (select oresmd_uri from mapped)) as both_sets;

with t as (
    select id from ores_iam_tenants_tbl
    where code = 'acme_corporation' and valid_to = ores_utility_infinity_timestamp_fn()
), routed as (
    select distinct r.publisher_code from ores_marketdata_routes_tbl r
    where r.tenant_id = (select id from t) and r.valid_to = ores_utility_infinity_timestamp_fn()
)
select split_part(m.oresmd_uri, '/', 3) as asset_class,
       substring(m.oresmd_uri from 'type=([a-z_]+)') as kind,
       substring(m.oresmd_uri from 'instrument=([a-z_]+)') as instrument,
       count(distinct m.oresmd_uri) as items
from ores_marketdata_market_data_mappings_tbl m
join ores_marketdata_market_data_vendor_instruments_tbl v on v.id = m.vendor_instrument_id
where m.valid_to = ores_utility_infinity_timestamp_fn()
  and v.valid_to = ores_utility_infinity_timestamp_fn()
  and v.provider_code in (select publisher_code from routed)
group by 1, 2, 3
order by 4 desc;
