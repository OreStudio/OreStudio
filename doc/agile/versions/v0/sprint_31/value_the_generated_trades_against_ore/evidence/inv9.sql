-- psql -v tenant=<acme tenant id> -f inv9.sql
select p.short_code, b.name, s.as_of, s.missing_cell_count, s.max_cell_error
from ores_marketdata_ir_vol_surface_publishes_tbl s
left join ores_refdata_parties_tbl p on p.id = s.party_id and p.valid_to = ores_utility_infinity_timestamp_fn()
left join ores_refdata_ir_vol_surface_blueprints_tbl b on b.id = s.blueprint_id and b.valid_to = ores_utility_infinity_timestamp_fn()
where s.tenant_id = :'tenant' and s.valid_to = ores_utility_infinity_timestamp_fn() order by 1, 2;
select relname from pg_class where relkind = 'r' and (relname like '%cap%floor%' or relname like '%capfloor%') order by 1;
