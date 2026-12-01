\pset pager off
select o.observation_datetime::date as_of, split_part(split_part(o.oresmd_uri, 'expiry=', 2), '&', 1) expiry,
       split_part(split_part(o.oresmd_uri, 'term=', 2), '&', 1) term, round((o.value::float8 * 1e4)::numeric, 1) atm_bp
from ores_marketdata_market_observations_tbl o
where o.valid_to = ores_utility_infinity_timestamp_fn()
  and o.oresmd_uri like 'oresmd://ir/USD?type=quote&instrument=swaption%dimension=ATM'
  and o.observation_datetime::date = (select max(observation_datetime::date) from ores_marketdata_market_observations_tbl where oresmd_uri like 'oresmd://ir/USD?type=quote&instrument=swaption%')
  and split_part(split_part(o.oresmd_uri, 'term=', 2), '&', 1) in ('1Y', '2Y', '5Y', '10Y', '30Y')
  and split_part(split_part(o.oresmd_uri, 'expiry=', 2), '&', 1) in ('1Y', '5Y', '10Y')
order by 2, 3;
select count(distinct o.observation_datetime::date) days, count(*) points, min(o.observation_datetime::date), max(o.observation_datetime::date)
from ores_marketdata_market_observations_tbl o where o.oresmd_uri like 'oresmd://ir/USD?type=quote&instrument=swaption%';
