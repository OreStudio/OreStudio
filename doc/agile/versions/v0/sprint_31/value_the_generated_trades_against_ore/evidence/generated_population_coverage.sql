-- What the generated ACCOUK population needs from the market, and what the
-- market answers, per trade and per asset class.
-- Run with: compass sql -f evidence/generated_population_coverage.sql
with p as (select id, tenant_id from ores_refdata_parties_tbl
           where short_code = 'ACCOUK' and valid_to > now() limit 1),
t as (select tr.id from ores_trading_trades_tbl tr, p where tr.valid_to > now()),
r as (select m.trade_id, m.oresmd_uri
      from p, ores_trading_market_references_fn((select tenant_id from p),
               array(select id from t), '2026-11-21T23:59:59Z') m),
a as (
  select distinct r.oresmd_uri,
    exists (select 1 from ores_marketdata_market_series_tbl s, p
            where s.tenant_id = p.tenant_id and s.party_id = p.id
              and s.oresmd_uri = r.oresmd_uri and s.valid_to > now())
    or (position('?type=fixing&' in r.oresmd_uri) > 0
        and exists (select 1 from ores_marketdata_market_series_tbl s
                    where s.tenant_id = ores_utility_system_tenant_id_fn()
                      and s.oresmd_uri = r.oresmd_uri and s.valid_to > now())) as answered
  from (select distinct oresmd_uri from r) r
),
per_trade as (
  select r.trade_id, bool_and(a.answered) as covered
  from r join a on a.oresmd_uri = r.oresmd_uri group by r.trade_id
)
select split_part(a.oresmd_uri, '/', 3) as asset_class,
       count(*) filter (where not a.answered) as missing,
       count(*) as required,
       (select count(*) from t) as trades,
       (select count(*) from per_trade) as trades_with_references,
       (select count(*) from per_trade where covered) as fully_covered
from a group by 1 order by 2 desc;
