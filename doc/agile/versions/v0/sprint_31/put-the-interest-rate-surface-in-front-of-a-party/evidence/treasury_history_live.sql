\pset pager off
select split_part(s.oresmd_uri, 'tenor=', 2) term, count(*) n, min(f.fixing_date) first_day, max(f.fixing_date) last_day
from ores_marketdata_market_fixings_tbl f join ores_marketdata_market_series_tbl s on s.id = f.series_id and s.valid_to = ores_utility_infinity_timestamp_fn()
where f.valid_to = ores_utility_infinity_timestamp_fn() and s.oresmd_uri like '%index=cmb%'
group by 1 order by 1;
