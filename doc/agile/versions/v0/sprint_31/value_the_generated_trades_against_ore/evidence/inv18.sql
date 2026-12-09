-- psql -v tenant=<acme tenant id> -f inv18.sql
select subject, severity, left(coalesce(nullif(cause, ''), message), 200), count(*)
from ores_reporting_report_error_events_tbl
where tenant_id = :'tenant' and event_time > now() - interval '1 day'
  and coalesce(nullif(cause, ''), message) ~* 'vol' and coalesce(nullif(cause, ''), message) ~ 'ZAR|NZD'
group by 1, 2, 3 order by 4 desc limit 6;
