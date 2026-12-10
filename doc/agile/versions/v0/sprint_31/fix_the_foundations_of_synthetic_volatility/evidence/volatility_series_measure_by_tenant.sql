-- The volatility series by tenant, derivation kind and measure. Run as postgres, which
-- bypasses row-level security, so the join to the tenants table names each row's tenant.
-- Export test tenants are left out.
select t.name, s.derivation_kind, s.probability_measure, count(*)
  from ores_marketdata_market_series_tbl s
  join ores_iam_tenants_tbl t on t.id = s.tenant_id and t.valid_to = ores_utility_infinity_timestamp_fn()
 where s.valid_to = ores_utility_infinity_timestamp_fn()
   and (s.derivation_kind like '%VOL%' or s.oresmd_uri like '%fx_vol_surface%')
   and t.name not like 'marketdata_export%'
 group by 1, 2, 3 order by 1, 2, 3;
