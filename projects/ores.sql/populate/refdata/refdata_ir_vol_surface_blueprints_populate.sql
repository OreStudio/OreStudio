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
 * Seeds the swaption blueprints of USD, GBP, HKD and EUR and the cap blueprints of the indices
 * the Headline Position's caps reference. The USD swaption blueprint reads the currency's
 * swaption quotes, which the derived source states,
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

-- A GBP, an HKD and a EUR swaption blueprint, on the USD grid. No history derives any
-- of them, so each reads the Bloomberg quotes series of its currency
-- (marketdata_ir_vol_surface_series_populate.sql), and a party's copy reads its own
-- first vendor's quotes of the same URI.
insert into ores_refdata_ir_vol_surface_blueprints_tbl (
    id, tenant_id, version, output_series_id, party_id, name, currency_code,
    volatility_type, "shift", smile_model, expiry_interpolation,
    source_series_id, output_expiries, output_terms, output_strike_levels,
    modified_by, performed_by, change_reason_code, change_commentary
)
select x.id,
       ores_utility_system_tenant_id_fn(), 0,
       out.id,
       ores_iam_account_parties_system_party_id_fn(ores_utility_system_tenant_id_fn()),
       x.ccy || '-SWAPTION', x.ccy,
       'nvol', 0.0, 'normal_essvi', 'linear_total_variance',
       src.id,
       '1M,3M,6M,1Y,2Y,3Y,5Y,7Y,10Y',
       '2Y,5Y,10Y,30Y',
       '-2,-1,ATM,+1,+2',
       current_user, current_user, 'system.initial_load',
       'Initial population of interest rate volatility surface blueprints'
from (values
    ('aaf75d92-a349-4a52-825a-9b091194bdd3'::uuid, 'GBP'),
    ('ba8edec6-4af5-4b23-8d73-38f4cf20abab'::uuid, 'HKD'),
    ('315e1716-7027-4e33-8f70-7a611dabbbc0'::uuid, 'EUR')
) as x(id, ccy)
join ores_marketdata_market_series_tbl src
  on src.tenant_id = ores_utility_system_tenant_id_fn()
 and src.valid_to = ores_utility_infinity_timestamp_fn()
 and src.party_id = ores_iam_account_parties_system_party_id_fn(ores_utility_system_tenant_id_fn())
 and src.oresmd_uri = 'oresmd://ir/' || x.ccy || '?type=series&instrument=swaption&quote=rate_nvol'
 and src.provider_code = 'bloomberg'
join ores_marketdata_market_series_tbl out
  on out.tenant_id = ores_utility_system_tenant_id_fn()
 and out.valid_to = ores_utility_infinity_timestamp_fn()
 and out.party_id = ores_iam_account_parties_system_party_id_fn(ores_utility_system_tenant_id_fn())
 and out.oresmd_uri = 'oresmd://ir/' || x.ccy
         || '?type=series&instrument=swaption&quote=rate_nvol&quote_tag=SURFACE-' || x.ccy
 and out.provider_code = 'orestudio'
where not exists (
    select 1 from ores_refdata_ir_vol_surface_blueprints_tbl b
    where b.tenant_id = ores_utility_system_tenant_id_fn()
      and b.valid_to = ores_utility_infinity_timestamp_fn()
      and (b.id = x.id or b.output_series_id = out.id));

-- A cap and floor surface for each index the Headline Position's caps reference: the
-- USD LIBOR indices, the overnight indices of USD, GBP and HKD, and GBP LIBOR 3M. Its
-- quotes are flat volatilities at absolute strikes, so the blueprint passes them through:
-- the grid is the cap maturities, the index tenor as the single term, and the strikes the
-- latent surface quotes, at-the-money left out. An overnight index's tenor is 1D, as ORE
-- keys its cap quotes. The quotes
-- series and the surface series share a URI and differ by provider, as
-- marketdata_cap_floor_surface_series_populate.sql states.
insert into ores_refdata_ir_vol_surface_blueprints_tbl (
    id, tenant_id, version, output_series_id, party_id, name, currency_code,
    volatility_type, "shift", smile_model, expiry_interpolation,
    source_series_id, output_expiries, output_terms, output_strike_levels,
    modified_by, performed_by, change_reason_code, change_commentary
)
select x.id,
       ores_utility_system_tenant_id_fn(), 0,
       out.id,
       ores_iam_account_parties_system_party_id_fn(ores_utility_system_tenant_id_fn()),
       x.name, x.ccy,
       'nvol', 0.0, 'pass_through', 'linear_total_variance',
       src.id,
       '1Y,2Y,3Y,4Y,5Y,7Y,10Y,12Y,15Y,20Y',
       x.tenor,
       '0.01,0.02,0.03,0.04,0.05,0.06,0.07',
       current_user, current_user, 'system.initial_load',
       'Initial population of interest rate volatility surface blueprints'
from (values
    ('a3f1c2d4-5b6e-4f78-9a0b-1c2d3e4f5a61'::uuid, 'USD-LIBOR-1M-CAP', 'USD', '1M',
     'oresmd://ir/USD?type=series&instrument=capfloor&quote=rate_nvol&index_name=USD-LIBOR-1M&index_tenor=1M&atm=0&relative=0'),
    ('b4e2d3c5-6c7f-4a89-8b1c-2d3e4f5a6b72'::uuid, 'USD-LIBOR-6M-CAP', 'USD', '6M',
     'oresmd://ir/USD?type=series&instrument=capfloor&quote=rate_nvol&index_name=USD-LIBOR-6M&index_tenor=6M&atm=0&relative=0'),
    ('fa320403-ad37-45f6-b3e4-79d6f3e9c426'::uuid, 'USD-SOFR-CAP', 'USD', '1D',
     'oresmd://ir/USD?type=series&instrument=capfloor&quote=rate_nvol&index_name=USD-SOFR&index_tenor=1D&atm=0&relative=0'),
    ('849fb468-b5ab-4850-ba31-ec2b6fa74531'::uuid, 'GBP-SONIA-CAP', 'GBP', '1D',
     'oresmd://ir/GBP?type=series&instrument=capfloor&quote=rate_nvol&index_name=GBP-SONIA&index_tenor=1D&atm=0&relative=0'),
    ('81506706-c61b-4e5c-96cc-cd2ee1f4a7e4'::uuid, 'HKD-HONIA-CAP', 'HKD', '1D',
     'oresmd://ir/HKD?type=series&instrument=capfloor&quote=rate_nvol&index_name=HKD-HONIA&index_tenor=1D&atm=0&relative=0'),
    ('50e41c39-51d1-4d41-aad8-e1b3e9578486'::uuid, 'GBP-LIBOR-3M-CAP', 'GBP', '3M',
     'oresmd://ir/GBP?type=series&instrument=capfloor&quote=rate_nvol&index_name=GBP-LIBOR-3M&index_tenor=3M&atm=0&relative=0')
) as x(id, name, ccy, tenor, uri)
join ores_marketdata_market_series_tbl src
  on src.tenant_id = ores_utility_system_tenant_id_fn()
 and src.valid_to = ores_utility_infinity_timestamp_fn()
 and src.party_id = ores_iam_account_parties_system_party_id_fn(ores_utility_system_tenant_id_fn())
 and src.oresmd_uri = x.uri
 and src.provider_code = 'bloomberg'
join ores_marketdata_market_series_tbl out
  on out.tenant_id = ores_utility_system_tenant_id_fn()
 and out.valid_to = ores_utility_infinity_timestamp_fn()
 and out.party_id = ores_iam_account_parties_system_party_id_fn(ores_utility_system_tenant_id_fn())
 and out.oresmd_uri = x.uri
 and out.provider_code = 'orestudio'
where not exists (
    select 1 from ores_refdata_ir_vol_surface_blueprints_tbl b
    where b.tenant_id = ores_utility_system_tenant_id_fn()
      and b.valid_to = ores_utility_infinity_timestamp_fn()
      and (b.id = x.id or b.output_series_id = out.id));

-- Summary.
select 'refdata_ir_vol_surface_blueprints' as entity, count(*) as count
from ores_refdata_ir_vol_surface_blueprints_tbl
where tenant_id = ores_utility_system_tenant_id_fn()
  and valid_to = ores_utility_infinity_timestamp_fn();
