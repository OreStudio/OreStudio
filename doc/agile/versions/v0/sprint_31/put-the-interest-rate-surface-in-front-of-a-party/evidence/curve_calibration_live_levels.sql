\pset pager off
with c as (
  select stream_id, coord, oresmd_uri, split_part(oresmd_uri, '/', 3) as ccy_part,
         split_part(split_part(oresmd_uri,'term=',2),'&',1) term
  from ores_marketdata_tick_coords_tbl
  where oresmd_uri like 'oresmd://ir/%instrument=ir_swap%' and oresmd_uri like '%fwd_start=0D%'
    and split_part(split_part(oresmd_uri,'term=',2),'&',1) in ('1M', '1W'))
select substr(c.oresmd_uri, 13, 3) ccy, left(t.stream_id::text, 8) stream, c.term,
       round((min(t.value)*100)::numeric, 3) min_pct, round((max(t.value)*100)::numeric, 3) max_pct,
       round(((max(t.value)-min(t.value))*1e4)::numeric, 1) range_bp, count(*) n
from ores_marketdata_ticks_tbl t join c on c.stream_id = t.stream_id and c.coord = t.coord
group by 1, 2, 3 having substr(c.oresmd_uri, 13, 3) = 'USD' order by 2;
