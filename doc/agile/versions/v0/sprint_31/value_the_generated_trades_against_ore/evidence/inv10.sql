-- psql -v tenant=<acme tenant id> -f inv10.sql
select case when s.tenant_id = 'ffffffff-ffff-ffff-ffff-ffffffffffff' then 'sys' else 'acme' end, s.provider_code,
       left(s.oresmd_uri, 90), count(f.*), min(f.fixing_date), max(f.fixing_date)
from ores_marketdata_market_series_tbl s
left join ores_marketdata_market_fixings_tbl f on f.series_id = s.id and f.valid_to = ores_utility_infinity_timestamp_fn()
where s.valid_to = ores_utility_infinity_timestamp_fn()
  and s.tenant_id in ('ffffffff-ffff-ffff-ffff-ffffffffffff', :'tenant')
  and (s.oresmd_uri ilike '%sofr%' or s.oresmd_uri ilike '%sonia%' or s.oresmd_uri ilike '%tona%' or s.oresmd_uri ilike '%saron%' or s.oresmd_uri ilike '%wmr%' or s.oresmd_uri ilike '%wm%r%')
  and s.oresmd_uri like '%type=fixing%'
group by 1, 2, 3 order by 3, 1 limit 60;
