\pset pager off
\pset format unaligned
\pset tuples_only on
\pset fieldsep '|'
select distinct on (d.name) d.name, ri.id, s.name
from ores_reporting_report_instances_tbl ri
join ores_reporting_report_definitions_tbl d on d.id = ri.definition_id and d.valid_to = ores_utility_infinity_timestamp_fn()
left join ores_dq_fsm_states_tbl s on s.id = ri.fsm_state_id and s.valid_to = ores_utility_infinity_timestamp_fn()
where ri.valid_to = ores_utility_infinity_timestamp_fn() and s.name = 'completed'
order by d.name, ri.started_at desc;
