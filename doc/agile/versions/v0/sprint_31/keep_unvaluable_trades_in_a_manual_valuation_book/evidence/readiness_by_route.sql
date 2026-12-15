\echo '== Readiness rows by book route, all runs'
select coalesce(b.valuation_route, '(book not found)') as route,
       count(*) as readiness_rows,
       count(*) filter (where not r.complete) as incomplete
from ores_reporting_report_trade_market_readinesses_tbl r
left join ores_refdata_books_tbl b on b.id::text = r.book_id
  and b.valid_to = ores_utility_infinity_timestamp_fn()
group by 1 order by 1;

\echo '== Gaps by the route of the book their trade sits in, all runs'
select coalesce(b.valuation_route, '(book not found)') as route, count(*) as gaps
from ores_reporting_report_trade_market_gaps_tbl g
join ores_reporting_report_trade_market_readinesses_tbl r
  on r.trade_id = g.trade_id and r.report_instance_id = g.report_instance_id
left join ores_refdata_books_tbl b on b.id::text = r.book_id
  and b.valid_to = ores_utility_infinity_timestamp_fn()
group by 1 order by 1;

\echo '== Incomplete trades in UK run 2e26053c, by book and type'
select b.name as book, t.trade_type, count(*) as trades
from ores_reporting_report_trade_market_readinesses_tbl r
join ores_refdata_books_tbl b on b.id::text = r.book_id
  and b.valid_to = ores_utility_infinity_timestamp_fn()
join ores_trading_trades_tbl t on t.id::text = r.trade_id
  and t.valid_to = ores_utility_infinity_timestamp_fn()
where r.report_instance_id::text like '2e26053c%' and not r.complete
group by 1, 2 order by 1, 2;
