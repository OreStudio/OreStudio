select p.short_code, string_agg(distinct split_part(split_part(s.oresmd_uri, '?', 1), '/', 4) || ':' || coalesce(substring(s.oresmd_uri from 'name=([A-Za-z-]+)'), '?'), ' ' )
from ores_marketdata_curve_publishes_tbl c
join ores_marketdata_market_series_tbl s on s.id = c.output_series_id and s.valid_to = ores_utility_infinity_timestamp_fn()
left join ores_refdata_parties_tbl p on p.id = c.party_id and p.valid_to = ores_utility_infinity_timestamp_fn()
where c.tenant_id = '609e027d-92e1-4f3f-9abe-e3eed82cca36' and c.valid_to = ores_utility_infinity_timestamp_fn() and c.withdrawn_at is null
group by 1 order by 1;
select left(s.oresmd_uri, 120) from ores_marketdata_curve_publishes_tbl c
join ores_marketdata_market_series_tbl s on s.id = c.output_series_id and s.valid_to = ores_utility_infinity_timestamp_fn()
where c.tenant_id = '609e027d-92e1-4f3f-9abe-e3eed82cca36' and c.valid_to = ores_utility_infinity_timestamp_fn() limit 3;
