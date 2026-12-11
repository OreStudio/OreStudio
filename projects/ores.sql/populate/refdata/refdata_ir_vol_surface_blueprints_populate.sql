/* -*- sql-product: postgres; tab-width: 4; indent-tabs-mode: nil -*-
 *
 * Copyright (C) 2026 Marco Craveiro <marco.craveiro@gmail.com>
 *
 * This program is free software; you can redistribute it and/or modify it under
 * the terms of the GNU General Public License as published by the Free Software
 * Foundation; either version 3 of the License, or (at your option) any later
 * version.
 *
 * This program is distributed in the hope that it will be useful, but WITHOUT
 * ANY WARRANTY; without even the implied warranty of MERCHANTABILITY or FITNESS
 * FOR A PARTICULAR PURPOSE. See the GNU General Public License for more details.
 *
 * You should have received a copy of the GNU General Public License along with
 * this program; if not, write to the Free Software Foundation, Inc., 51
 * Franklin Street, Fifth Floor, Boston, MA 02110-1301, USA.
 *
 */
/**
 * Interest Rate Volatility Surface Blueprint Population Script
 *
 * Seeds one blueprint, for the US dollar, so a fresh database has a surface to
 * calibrate. It reads the currency's swaption quotes, which the derived source states,
 * and writes the fitted grid to the surface series beside them; both series are seeded
 * by marketdata_ir_vol_surface_series_populate.sql, which must run first.
 *
 * The grid is what the seeded history can support and not what the market quotes: nine
 * expiries from a month to ten years and the four swap tenors the history carries,
 * because a pillar needs 252 returns a year of history and the seeded history holds
 * ten. The strike levels are the derived source's whole ladder, which is what the
 * derivation states and the fit reads.
 *
 * The volatility type is normal, which is what the derived quotes are, and the shift is
 * zero because a normal quote is not displaced.
 *
 * This script is idempotent: each row is written only where the store does not already hold it.
 */

\echo '--- Interest Rate Volatility Surface Blueprints ---'

insert into ores_refdata_ir_vol_surface_blueprints_tbl (
    id, tenant_id, version, output_series_id, party_id, name, currency_code,
    volatility_type, "shift", smile_model, expiry_interpolation,
    source_series_id, output_expiries, output_terms, output_strike_levels,
    modified_by, performed_by, change_reason_code, change_commentary
)
select 'b2540879-be66-4c54-abb4-431132ced848',
       ores_utility_system_tenant_id_fn(), 0,
       out.id,
       ores_iam_account_parties_system_party_id_fn(ores_utility_system_tenant_id_fn()),
       'USD-SWAPTION', 'USD',
       'nvol', 0.0, 'normal_essvi', 'linear_total_variance',
       src.id,
       '1M,3M,6M,1Y,2Y,3Y,5Y,7Y,10Y',
       '2Y,5Y,10Y,30Y',
       '-2,-1,ATM,+1,+2',
       current_user, current_user, 'system.initial_load',
       'Initial population of interest rate volatility surface blueprints'
from ores_marketdata_market_series_tbl src
cross join ores_marketdata_market_series_tbl out
where src.tenant_id = ores_utility_system_tenant_id_fn()
  and src.valid_to = ores_utility_infinity_timestamp_fn()
  and src.oresmd_uri = 'oresmd://ir/USD?type=series&instrument=swaption&quote=rate_nvol'
  and out.tenant_id = ores_utility_system_tenant_id_fn()
  and out.valid_to = ores_utility_infinity_timestamp_fn()
  and out.oresmd_uri =
      'oresmd://ir/USD?type=series&instrument=swaption&quote=rate_nvol&quote_tag=SURFACE-USD'
  and not exists (
      select 1 from ores_refdata_ir_vol_surface_blueprints_tbl b
      where b.tenant_id = ores_utility_system_tenant_id_fn()
        and b.valid_to = ores_utility_infinity_timestamp_fn()
        and (b.id = 'b2540879-be66-4c54-abb4-431132ced848'::uuid or b.output_series_id = out.id));

-- Summary.
select 'refdata_ir_vol_surface_blueprints' as entity, count(*) as count
from ores_refdata_ir_vol_surface_blueprints_tbl
where tenant_id = ores_utility_system_tenant_id_fn()
  and valid_to = ores_utility_infinity_timestamp_fn();
