-- Run on a freshly recreated and provisioned database: the counts below read
-- every error event the database holds, with no tenant or time filter. Each
-- count is of error events; zero events means zero runs.
select i.name, s.name as state, i.started_at::time(0) as started, i.completed_at::time(0) as completed,
       (select count(*) from ores_reporting_report_error_events_tbl e
         where e.report_instance_id = i.id and e.severity = 'error') as errors
from ores_reporting_report_instances_tbl i
join ores_dq_fsm_states_tbl s on s.id = i.fsm_state_id
where (i.name like 'Spot Ladder%' or i.name like 'Trades Since Last In%')
  and i.valid_to = (select max(valid_to) from ores_reporting_report_instances_tbl x where x.id = i.id)
order by i.name;

select count(*) as runs_failing_market_build
from ores_reporting_report_error_events_tbl
where severity = 'error' and message like '%Failed to build market%';

select count(*) as runs_missing_an_ibor_object
from ores_reporting_report_error_events_tbl
where message like '%did not find object%'
  and (message like '%USD-LIBOR-6M%' or message like '%HKD-HIBOR-1M%' or message like '%GBP-LIBOR-3M%');
