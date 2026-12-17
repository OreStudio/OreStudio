\pset pager off
with live as (select ores_utility_infinity_timestamp_fn() inf),
params as (
  select ca.analytic_type_code analytic, p.name parameter, ap.value, count(distinct c.id) configs
  from ores_reporting_configuration_analytics_tbl ca cross join live
  join ores_reporting_configurations_tbl c on c.id = ca.configuration_id and c.valid_to = live.inf
  join ores_reporting_configuration_analytic_parameters_tbl ap on ap.configuration_analytic_id = ca.id and ap.valid_to = live.inf
  join ores_ore_parameters_tbl p on p.id = ap.ore_parameter_id
  where ca.valid_to = live.inf
  group by 1, 2, 3)
select pr.*, ft.direction, ft.kind
from params pr
left join ores_reporting_file_types_tbl ft
  on ft.analytic_type_code = pr.analytic and ft.ore_parameter = pr.parameter
 and ft.valid_to = ores_utility_infinity_timestamp_fn()
where pr.value like '%.%' and pr.value !~ '\s'
order by ft.direction nulls first, 1, 2;
