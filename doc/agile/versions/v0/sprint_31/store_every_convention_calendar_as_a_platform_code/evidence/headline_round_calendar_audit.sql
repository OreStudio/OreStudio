with cols(tbl, col) as (values
 ('ores_refdata_average_ois_conventions_tbl','fixed_calendar'),
 ('ores_refdata_bma_basis_swap_conventions_tbl','bma_payment_calendar'),
 ('ores_refdata_bma_basis_swap_conventions_tbl','index_payment_calendar'),
 ('ores_refdata_cds_conventions_tbl','calendar'),
 ('ores_refdata_cms_spread_option_conventions_tbl','calendar'),
 ('ores_refdata_commodity_forward_conventions_tbl','advance_calendar'),
 ('ores_refdata_currency_pair_convention_calendars_tbl','calendar_code'),
 ('ores_refdata_deposit_conventions_tbl','calendar'),
 ('ores_refdata_future_conventions_tbl','calendar'),
 ('ores_refdata_ibor_index_convention_fixing_calendars_tbl','calendar_code'),
 ('ores_refdata_inflation_swap_conventions_tbl','fix_calendar'),
 ('ores_refdata_inflation_swap_conventions_tbl','inflation_calendar'),
 ('ores_refdata_ois_conventions_tbl','fixed_calendar'),
 ('ores_refdata_ois_conventions_tbl','payment_calendar'),
 ('ores_refdata_overnight_index_conventions_tbl','fixing_calendar'),
 ('ores_refdata_swap_convention_fixed_calendars_tbl','calendar_code'),
 ('ores_refdata_swap_index_conventions_tbl','fixing_calendar'),
 ('ores_refdata_tenor_basis_two_swap_conventions_tbl','calendar'),
 ('ores_refdata_zero_conventions_tbl','spot_calendar'),
 ('ores_refdata_zero_conventions_tbl','tenor_calendar'),
 ('ores_refdata_commodity_future_averaging_terms_tbl','averaging_pricing_calendar'),
 ('ores_refdata_commodity_future_contract_terms_tbl','balance_of_the_month_pricing_calendar'),
 ('ores_refdata_commodity_future_contract_terms_tbl','calendar'),
 ('ores_refdata_commodity_future_contract_terms_tbl','expiry_calendar'),
 ('ores_refdata_commodity_future_off_peak_indexes_tbl','peak_calendar'),
 ('ores_refdata_cross_currency_basis_calendars_tbl','calendar_code'),
 ('ores_refdata_cross_currency_fix_float_calendars_tbl','calendar_code'))
select tbl, col,
  (xpath('/row/n/text()', query_to_xml(format(
    'select count(*) as n from %I where valid_to > now() and coalesce(%I, '''') <> ''''', tbl, col), false, true, '')))[1]::text as filled,
  (xpath('/row/n/text()', query_to_xml(format(
    'select count(*) as n from %I t cross join lateral unnest(string_to_array(t.%I, '','')) v(code)
      where t.valid_to > now() and trim(v.code) not in ('''', ''NullCalendar'')
        and not exists (select 1 from ores_refdata_calendars_tbl c
                        where c.valid_to > now() and c.code = trim(v.code))', tbl, col), false, true, '')))[1]::text as unknown,
  (xpath('/row/s/text()', query_to_xml(format(
    'select string_agg(distinct trim(v.code), '' '') as s from %I t cross join lateral unnest(string_to_array(t.%I, '','')) v(code)
      where t.valid_to > now() and trim(v.code) not in ('''', ''NullCalendar'')
        and not exists (select 1 from ores_refdata_calendars_tbl c
                        where c.valid_to > now() and c.code = trim(v.code))', tbl, col), false, true, '')))[1]::text as unknown_values
from cols order by 4 desc, tbl, col;
