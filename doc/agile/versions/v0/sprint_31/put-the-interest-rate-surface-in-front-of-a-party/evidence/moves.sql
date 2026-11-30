with b as (
  select f.source, s.id sid, s.oresmd_uri u, f.fixing_date d, f.value::float8 v,
         lag(f.value::float8) over (partition by s.id order by f.fixing_date) p
  from ores_marketdata_market_fixings_tbl f
  join ores_marketdata_market_series_tbl s on s.id=f.series_id and s.valid_to=ores_utility_infinity_timestamp_fn()
  where f.valid_to=ores_utility_infinity_timestamp_fn()
    and f.source in ('wmr-a','iba-a','emmi-a','hkab-a','nyfed-sofr','boe-sonia','ecb-frankfurter'))
select source, substr(u,1,75) u, count(*) n, round(min(v)::numeric,5) lo, round(max(v)::numeric,5) hi,
       round((stddev(v-p)*1e4)::numeric,3) sd_dv_x1e4,
       round((stddev(case when v>0 and p>0 then ln(v/p) end)*sqrt(252)*100)::numeric,3) vol_pct,
       round(avg(case when v=p then 1.0 else 0 end)::numeric,3) frac_zero_moves
from b group by 1,2 order by 1,2;
