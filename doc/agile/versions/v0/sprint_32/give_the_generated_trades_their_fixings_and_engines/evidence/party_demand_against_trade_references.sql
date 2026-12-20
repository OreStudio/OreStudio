-- The distinct addresses Acme's trades name, the distinct items Acme's routed
-- providers map, and the addresses in both.
with t as (
    select id from ores_iam_tenants_tbl where code ilike '%acme%' limit 1
), trades as (
    select array_agg(id) as ids from ores_trading_trades_tbl
    where tenant_id = (select id from t) and valid_to > now()
), refs as (
    select distinct r.oresmd_uri
    from ores_trading_market_references_fn((select id from t), (select ids from trades)) r
), routed as (
    select distinct r.publisher_code from ores_marketdata_routes_tbl r
    where r.tenant_id = (select id from t) and r.valid_to > now()
), mapped as (
    select distinct m.oresmd_uri
    from ores_marketdata_market_data_mappings_tbl m
    join ores_marketdata_market_data_vendor_instruments_tbl v on v.id = m.vendor_instrument_id
    where m.valid_to > now() and v.valid_to > now()
      and v.provider_code in (select publisher_code from routed)
)
select (select count(*) from refs) as trade_addresses,
       (select count(*) from mapped) as routed_items,
       (select count(*) from refs where oresmd_uri in (select oresmd_uri from mapped)) as both_sets;
