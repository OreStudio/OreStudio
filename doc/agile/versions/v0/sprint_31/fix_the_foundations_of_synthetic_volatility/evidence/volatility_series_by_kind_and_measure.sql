-- Live volatility series by derivation kind, measure and provider, across every tenant.
-- Run as postgres, which bypasses row-level security, so the counts are not one tenant's.
select s.derivation_kind, s.probability_measure, s.provider_code, count(*)
  from ores_marketdata_market_series_tbl s
 where s.valid_to = ores_utility_infinity_timestamp_fn() and s.series_subclass = 'volatility'
 group by 1, 2, 3 order by 1, 2, 3;
