-- The latest derived ATM volatility of every pair and expiry in the system tenant, the quotes
-- the start of each latent FX surface is compared against. Run as postgres, filtered by tenant.
select distinct on (o.oresmd_uri) o.oresmd_uri, o.value
  from ores_marketdata_market_observations_tbl o
  join ores_marketdata_market_series_tbl s
    on s.id = o.series_id
   and s.tenant_id = o.tenant_id
   and s.valid_to = ores_utility_infinity_timestamp_fn()
 where o.tenant_id = 'ffffffff-ffff-ffff-ffff-ffffffffffff'
   and s.derivation_kind = 'FX_VOL_DERIVATION'
   and o.oresmd_uri like '%strike_label=ATM%'
 order by o.oresmd_uri, o.observation_datetime desc;
