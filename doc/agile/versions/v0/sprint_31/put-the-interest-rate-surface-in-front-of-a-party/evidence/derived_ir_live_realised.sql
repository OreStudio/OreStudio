\pset pager off
with f as (
  select split_part(s.oresmd_uri, 'tenor=', 2) term, f.fixing_date, f.value::float8 v,
         row_number() over (partition by s.oresmd_uri order by f.fixing_date desc) back
  from ores_marketdata_market_fixings_tbl f
  join ores_marketdata_market_series_tbl s on s.id = f.series_id and s.valid_to = ores_utility_infinity_timestamp_fn()
  where f.valid_to = ores_utility_infinity_timestamp_fn() and s.oresmd_uri like '%index=cmb%'),
d as (select term, back, v - lead(v) over (partition by term order by back) dv from f)
select term,
       round((stddev(dv) filter (where back <= 252) * sqrt(252) * 1e4)::numeric, 1) one_year_bp,
       round((stddev(dv) filter (where back <= 1260) * sqrt(252) * 1e4)::numeric, 1) five_year_bp
from d where term in ('1Y', '2Y', '5Y', '10Y', '30Y') group by 1 order by length(term), term;
