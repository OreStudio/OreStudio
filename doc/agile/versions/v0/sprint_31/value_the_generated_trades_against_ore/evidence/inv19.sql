with tr as (
  select id, trade_type from ores_trading_trades_tbl
  where tenant_id = '609e027d-92e1-4f3f-9abe-e3eed82cca36' and valid_to = ores_utility_infinity_timestamp_fn()
    and trade_type in ('Swap', 'CrossCurrencySwap', 'ForwardRateAgreement', 'CapFloor', 'Swaption', 'FxForward', 'FxSwap', 'FxAverageForward')
), bad as (
  select distinct e.subject_id from ores_reporting_report_error_events_tbl e
  where e.tenant_id = '609e027d-92e1-4f3f-9abe-e3eed82cca36' and e.subject = 'trade' and e.severity = 'error'
    and e.event_time > now() - interval '1 day'
)
select tr.trade_type, count(*), count(bad.subject_id) from tr left join bad on bad.subject_id = tr.id::text
group by 1 order by 1;
