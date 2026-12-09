-- psql -v tenant=<acme tenant id> -f inv14.sql
with e as (
  select t.trade_type, coalesce(nullif(e.cause, ''), e.message) as m, e.subject_id
  from ores_reporting_report_error_events_tbl e
  join ores_trading_trades_tbl t on t.id::text = e.subject_id and t.valid_to = ores_utility_infinity_timestamp_fn()
  where e.tenant_id = :'tenant' and e.subject = 'trade' and e.severity = 'error'
    and e.event_time > now() - interval '1 day'
)
select trade_type,
  case
    when m ~ 'missing (GBP-SONIA|USD-SOFR|JPY-TONA|CHF-SARON)' then 'rfr fixing: ' || substring(m from 'missing ([A-Z]+-[A-Z]+)')
    when m ~ 'missing .*fixing' then 'other fixing: ' || substring(m from 'missing ([A-Za-z0-9/-]+)')
    when m ~ 'capfloor curve|swaption curve' then 'vol key: ' || substring(m from 'for key ''([^'']+)''')
    when m ~ 'discount curve' then 'discount curve'
    when m ~ 'ibor fallback|index curve|IndexCurve' then 'index curve'
    when m ~ 'FX ?vol|FxVol|fxVol' then 'fx vol'
    else left(m, 90) end as cause,
  count(distinct subject_id)
from e group by 1, 2 order by 1, 3 desc;
