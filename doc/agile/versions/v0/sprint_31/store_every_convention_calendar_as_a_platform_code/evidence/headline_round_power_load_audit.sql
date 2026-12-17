select count(*) as rules,
       count(*) filter (where split_part(r.rule, '|', 2) <> ''
                          and not exists (select 1 from ores_refdata_calendars_tbl c
                                          where c.valid_to > now() and c.code = split_part(r.rule, '|', 2))) as unknown,
       string_agg(distinct split_part(r.rule, '|', 2), ' ') as calendars
from ores_refdata_intraday_power_load_conventions_tbl t
cross join lateral unnest(string_to_array(t.business_day_load_rules, ';')) r(rule)
where t.valid_to > now();
