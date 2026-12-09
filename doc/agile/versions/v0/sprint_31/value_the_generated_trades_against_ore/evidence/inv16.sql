-- psql -v tenant=<acme tenant id> -f inv16.sql
select left(coalesce(nullif(e.cause, ''), e.message), 220), count(distinct e.subject_id)
from ores_reporting_report_error_events_tbl e
join ores_trading_trades_tbl t on t.id::text = e.subject_id and t.valid_to = ores_utility_infinity_timestamp_fn()
where e.tenant_id = :'tenant' and e.subject = 'trade' and e.severity = 'error'
  and t.trade_type = 'CrossCurrencySwap' and coalesce(nullif(e.cause, ''), e.message) ~ 'discount curve|Yield/'
group by 1 order by 2 desc limit 12;
select 'xccy legs', l.currency, left(l.floating_index_code, 70), count(*) from ores_trading_swap_legs_tbl l
join ores_trading_trades_tbl t on t.id = l.trade_id and t.valid_to = ores_utility_infinity_timestamp_fn()
where l.tenant_id = :'tenant' and l.valid_to = ores_utility_infinity_timestamp_fn() and t.trade_type = 'CrossCurrencySwap'
group by 2, 3 order by 2, 4 desc;
