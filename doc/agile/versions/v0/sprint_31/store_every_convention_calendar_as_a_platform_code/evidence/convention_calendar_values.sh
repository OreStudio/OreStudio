#!/usr/bin/env bash
# Classifies every distinct calendar value in the non-FX convention tables
# against the platform calendars and the ORE calendar names. Run from the
# repository root against a fresh Acme provision.
set -euo pipefail
set -a; . ./.env; set +a
export PGPASSWORD=$ORES_DB_DDL_PASSWORD
q() { psql -h "${ORES_DB_HOST:-localhost}" -U "$ORES_DB_DDL_USER" -d "${ORES_DB_DATABASE:-ores_dev_clever_dijkstra}" -Atc "$1"; }
columns="table_schema = 'public' and table_name like 'ores_refdata_%conventions_tbl' and column_name ilike '%calendar%'"
echo "free-text columns|tables: $(q "select count(*)||'|'||count(distinct table_name) from information_schema.columns where $columns")"
union=$(q "select string_agg(format('select %I::text as v from %I where valid_to > now()', column_name, table_name), ' union ') from information_schema.columns where $columns")
values="select distinct v from ($union) u where v is not null and v <> ''"
code="exists (select 1 from ores_refdata_calendars_tbl c where c.code = x.v and c.valid_to > now())"
name="exists (select 1 from ores_refdata_calendar_names_tbl n where n.code = x.v and n.valid_to > now() and n.calendar_expression is not null)"
echo "values|codes|resolved names|unresolved: $(q "select count(*)||'|'||count(*) filter (where $code)||'|'||count(*) filter (where not $code and $name)||'|'||count(*) filter (where not $code and not $name) from ($values) x")"
echo "unresolved: $(q "select string_agg(v, ' | ' order by v) from ($values) x where not $code and not $name")"
echo "platform calendars with several ORE names: $(q "select count(*) from (select calendar_expression from ores_refdata_calendar_names_tbl where valid_to > now() and calendar_expression is not null group by 1 having count(*) > 1) x")"
