-- psql -v tenant=<tenant id> -v since=<timestamp> -f headline.sql
-- The latest Headline Position run of each party started since :since, and
-- per trade type, the party's trades and those the run failed to value.
with runs as (
  select distinct on (i.party_id) i.id, i.party_id, s.name as state, i.started_at
    from ores_reporting_report_instances_tbl i
    join ores_reporting_report_definitions_tbl d
      on d.id = i.definition_id and d.tenant_id = i.tenant_id
     and d.valid_to = ores_utility_infinity_timestamp_fn() and d.name = 'Headline Position'
    left join ores_dq_fsm_states_tbl s on s.id = i.fsm_state_id
   where i.tenant_id = :'tenant' and i.valid_to = ores_utility_infinity_timestamp_fn()
     and i.started_at >= :'since'::timestamptz
     and s.name in ('completed', 'failed')
   order by i.party_id, i.started_at desc
), tr as (
  select t.id, t.trade_type from ores_trading_trades_tbl t
   where t.tenant_id = :'tenant' and t.valid_to = ores_utility_infinity_timestamp_fn()
     and t.party_id in (select party_id from runs)
), bad as (
  select distinct e.subject_id from ores_reporting_report_error_events_tbl e
   where e.tenant_id = :'tenant' and e.subject = 'trade' and e.severity = 'error'
     and e.report_instance_id in (select id from runs)
)
select 'run', state, to_char(started_at, 'HH24:MI'), 0 from runs
union all
select 'type', tr.trade_type, count(*)::text, count(bad.subject_id) from tr left join bad on bad.subject_id = tr.id::text
 group by tr.trade_type
 order by 1, 2;
