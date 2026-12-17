\pset footer off
select now();

select regexp_replace(i.name, '\s*[-–@(].*$', '') as report, coalesce(s.name, '(none)') as state,
       count(*) as runs, min(i.started_at)::time(0) as first, max(i.started_at)::time(0) as last
from ores_reporting_report_instances_tbl i
left join ores_dq_fsm_states_tbl s on s.id = i.fsm_state_id
where i.valid_to = (select max(valid_to) from ores_reporting_report_instances_tbl x where x.id = i.id)
group by 1, 2 order by 1, 2;

select left(regexp_replace(e.message, '\s+', ' ', 'g'), 150) as message,
       count(distinct e.report_instance_id) as runs, count(*) as rows_
from ores_reporting_report_error_events_tbl e
where e.severity = 'error'
group by 1 order by 2 desc, 1;
