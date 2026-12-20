-- For every candidate text column of the trading tables, the current rows
-- holding an oresmd address and the rows holding any other value.
select format(
    'select %L as col, count(*) filter (where %I like ''oresmd:%%'') as addresses, '
    'count(*) filter (where %I <> '''' and %I not like ''oresmd:%%'') as other '
    'from %I where valid_to > now() having count(*) filter (where %I <> '''') > 0',
    table_name || '.' || column_name, column_name, column_name, column_name,
    table_name, column_name)
from information_schema.columns
where table_name like 'ores_trading_%_tbl'
  and data_type = 'text'
  and column_name ~ '(curve|index|underlying|volatility|fixing|source|_id$)'
  and column_name not in ('tenant_id', 'modified_by', 'performed_by')
order by table_name, column_name
\gexec
