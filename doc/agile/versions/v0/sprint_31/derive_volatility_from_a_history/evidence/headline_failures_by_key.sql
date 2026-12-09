-- psql -v tenant=<tenant id> -v at=<HH24:MI> -f headline_failures_by_key.sql
-- The Headline Position runs started at :at, and per party the trades each
-- failed to value, by the volatility kind and the key ORE could not find.
select left(i.party_id::text,8),
       coalesce(substring(e.message from 'did not find ([a-z/]+) curve for key ''([^'']*)'''), left(e.message, 90)) what,
       substring(e.message from 'key ''([^'']*)''') k, count(distinct e.subject_id)
  from ores_reporting_report_instances_tbl i
  join ores_reporting_report_definitions_tbl d on d.id = i.definition_id and d.tenant_id = i.tenant_id
   and d.valid_to = ores_utility_infinity_timestamp_fn() and d.name = 'Headline Position'
  join ores_reporting_report_error_events_tbl e on e.tenant_id = i.tenant_id and e.report_instance_id = i.id
   and e.subject = 'trade' and e.severity = 'error'
 where i.tenant_id = :'tenant' and i.valid_to = ores_utility_infinity_timestamp_fn()
   and to_char(i.started_at, 'HH24:MI') = :'at'
 group by 1, 2, 3 order by 1, 2, 3;
select left(i.party_id::text,8), count(*) from ores_reporting_report_instances_tbl i
 where i.tenant_id = :'tenant' and i.valid_to = ores_utility_infinity_timestamp_fn()
   and to_char(i.started_at, 'HH24:MI') = :'at' group by 1;
