-- psql -v tenant=<acme tenant id> -f inv15.sql
select 'asian', fx_index, count(*) from ores_trading_fx_asian_forward_instruments_tbl
where tenant_id = :'tenant' and valid_to = ores_utility_infinity_timestamp_fn() group by 2 order by 3 desc limit 8;
select 'xccy fx_reset', fx_reset_fx_index, count(*) from ores_trading_swap_legs_tbl
where tenant_id = :'tenant' and valid_to = ores_utility_infinity_timestamp_fn() and coalesce(fx_reset_fx_index, '') <> '' group by 2 order by 3 desc limit 5;
