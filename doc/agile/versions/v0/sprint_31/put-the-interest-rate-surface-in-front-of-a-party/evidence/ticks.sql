with c as (
  select stream_id, coord, oresmd_uri,
         split_part(split_part(oresmd_uri,'term=',2),'&',1) term
  from ores_marketdata_tick_coords_tbl
  where oresmd_uri like 'oresmd://ir/USD?%instrument=ir_swap%' and oresmd_uri like '%fwd_start=0D%'),
t as (
  select c.stream_id, c.term, t.ts, t.value,
         t.value - lag(t.value) over (partition by t.stream_id, t.coord order by t.ts) dv
  from ores_marketdata_ticks_tbl t join c on c.stream_id=t.stream_id and c.coord=t.coord)
select left(stream_id::text,8) stream, term, count(*) n, round((avg(value)*100)::numeric,3) lvl_pct,
       round((stddev(dv)*1e4)::numeric,4) sd_dv_bp, min(ts)::time t0, max(ts)::time t1
from t group by 1,2 having count(*)>50 order by 1, length(term), term;
