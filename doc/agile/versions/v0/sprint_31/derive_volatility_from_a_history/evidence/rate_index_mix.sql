-- psql -f rate_index_mix.sql
-- Per rate trade type, how many of the current trades float on an overnight
-- index (an index address with no tenor) and how many on a term (Ibor) index.
select t.trade_type,
       count(*) filter (where l.floating_index_code !~ '&tenor=') as overnight,
       count(*) filter (where l.floating_index_code ~ '&tenor=') as term
  from ores_trading_trades_tbl t
  join ores_trading_swap_legs_tbl l
    on l.tenant_id = t.tenant_id and l.trade_id = t.id
   and l.valid_to = ores_utility_infinity_timestamp_fn()
   and l.floating_index_code like 'oresmd://ir/%'
 where t.valid_to = ores_utility_infinity_timestamp_fn()
   and t.trade_type in ('Swap', 'CapFloor', 'Swaption', 'SwaptionStraddle',
                        'CrossCurrencySwap', 'ForwardRateAgreement')
 group by t.trade_type
 order by t.trade_type;
