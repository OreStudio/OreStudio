\pset pager off
with f as (
  select s.oresmd_uri uri, substr(s.oresmd_uri, 13, 3) ccy, split_part(s.oresmd_uri, 'tenor=', 2) term,
         s.provider_code, f.fixing_date, f.value::float8 v
  from ores_marketdata_market_fixings_tbl f
  join ores_marketdata_market_series_tbl s on s.id = f.series_id and s.valid_to = ores_utility_infinity_timestamp_fn()
  where f.valid_to = ores_utility_infinity_timestamp_fn() and s.oresmd_uri like '%index=swap%'),
d as (select ccy, term, provider_code, fixing_date, v, v - lag(v) over (partition by uri order by fixing_date) dv from f)
select ccy, term, max(provider_code) provider, count(*) n, min(fixing_date) first_day, max(fixing_date) last_day,
       round((stddev(dv) * sqrt(252) * 1e4)::numeric, 1) vol_bp,
       count(*) filter (where extract(isodow from fixing_date) > 5) weekend
from d group by 1, 2 order by 1, length(term), term;
with f as (
  select split_part(s.oresmd_uri, 'tenor=', 2) term, f.fixing_date, f.value::float8 v
  from ores_marketdata_market_fixings_tbl f
  join ores_marketdata_market_series_tbl s on s.id = f.series_id and s.valid_to = ores_utility_infinity_timestamp_fn()
  where f.valid_to = ores_utility_infinity_timestamp_fn() and s.oresmd_uri like 'oresmd://ir/USD?%index=swap%'),
d as (select term, fixing_date, v - lag(v) over (partition by term order by fixing_date) dv from f)
select round(corr(a.dv, b.dv)::numeric, 4) as corr_2y_10y, count(*) days
from d a join d b on a.fixing_date = b.fixing_date and a.term = '2Y' and b.term = '10Y';
