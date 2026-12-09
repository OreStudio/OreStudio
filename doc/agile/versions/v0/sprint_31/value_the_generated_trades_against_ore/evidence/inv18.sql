select subject, severity, left(coalesce(nullif(cause, ''), message), 200), count(*)
from ores_reporting_report_error_events_tbl
where tenant_id = '609e027d-92e1-4f3f-9abe-e3eed82cca36' and event_time > now() - interval '1 day'
  and coalesce(nullif(cause, ''), message) ~* 'vol' and coalesce(nullif(cause, ''), message) ~ 'ZAR|NZD'
group by 1, 2, 3 order by 4 desc limit 6;
