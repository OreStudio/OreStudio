-- psql -v tenant=<tenant id> -v since=<timestamp> -f headline_causes.sql
-- The causes the latest Headline Position runs give for each trade type that fails.
with runs as (
  select distinct on (i.party_id) i.id
    from ores_reporting_report_instances_tbl i
    join ores_reporting_report_definitions_tbl d
      on d.id = i.definition_id and d.tenant_id = i.tenant_id
     and d.valid_to = ores_utility_infinity_timestamp_fn() and d.name = 'Headline Position'
    left join ores_dq_fsm_states_tbl s on s.id = i.fsm_state_id
   where i.tenant_id = :'tenant' and i.valid_to = ores_utility_infinity_timestamp_fn()
     and i.started_at >= :'since'::timestamptz and s.name in ('completed', 'failed')
   order by i.party_id, i.started_at desc
)
select t.trade_type,
       regexp_replace(coalesce(e.cause, e.message), '[0-9a-f]{8}-[0-9a-f-]{27}', '<id>', 'g') as why,
       count(distinct e.subject_id)
  from ores_reporting_report_error_events_tbl e
  join ores_trading_trades_tbl t on t.id::text = e.subject_id and t.tenant_id = e.tenant_id
   and t.valid_to = ores_utility_infinity_timestamp_fn()
 where e.tenant_id = :'tenant' and e.subject = 'trade' and e.severity = 'error'
   and e.report_instance_id in (select id from runs)
 group by 1, 2 order by 1, 3 desc;
