-- What the generated ACCOUK population names, per asset class, and what the
-- tenant answers, on the tree of 2026-12-03 (build 0.0.31).
-- Run with: compass sql -f <this file>
with p as (select id, tenant_id from ores_refdata_parties_tbl
           where short_code = 'ACCOUK' and valid_to > now() limit 1),
t as (select tr.id from ores_trading_trades_tbl tr, p
      where tr.valid_to > now() and tr.tenant_id = p.tenant_id),
r as (select distinct m.oresmd_uri as u
      from p, ores_trading_market_references_fn((select tenant_id from p),
               array(select id from t), (select now())) m),
ans as (select r.u, split_part(r.u, '/', 3) as class,
               exists (select 1 from ores_marketdata_market_series_tbl s, p
                       where s.tenant_id = p.tenant_id and s.party_id = p.id
                         and s.oresmd_uri = r.u and s.valid_to > now()) as answered
        from r)
select class, count(*) as required,
       count(*) filter (where answered) as answered,
       count(*) filter (where not answered) as unanswered
from ans group by 1 order by 4 desc;
