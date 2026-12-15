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
 * FOR A PARTICULAR PURPOSE. See the GNU General Public License for more
 * details.
 *
 * You should have received a copy of the GNU General Public License along with
 * this program; if not, write to the Free Software Foundation, Inc., 51
 * Franklin Street, Fifth Floor, Boston, MA 02110-1301, USA.
 *
 */

/**
 * The system's cap and floor series: for each index the Headline Position's caps
 * reference, the series of cap quotes at absolute strikes and the surface its
 * blueprint publishes from them. An overnight index's tenor is 1D, as ORE keys its cap
 * quotes; the period its caplets compound over is the feed's rate computation period.
 *
 * The quotes series names Bloomberg, the first vendor of the house's order, so a
 * party that subscribes to no cap vendor has a provider to wait on. The surface
 * series has the same URI under the platform's own provider: a series is one
 * provider's, so the two never collide, and a party's copy of the surface sits
 * beside its vendors' quotes of the same caps. The blueprints that join each pair
 * are seeded in refdata_ir_vol_surface_blueprints_populate.sql.
 *
 * Only the absolute strikes are published. ORE reads a cap's volatility from the
 * strike grid, so the at-the-money series, a second series of each vendor, is not.
 */

\echo '--- The Cap and Floor Series ---'

-- The insert trigger raises rather than a constraint failing, so the guard is a select
-- and not an ON CONFLICT clause.
-- compass:except(single_writer/second_writer) expires=2027-05-18 approver=marco reason=the populate script writes the system tenant's series and the DQ publish writes a tenant's own: the two write different tenants' rows
insert into ores_marketdata_market_series_tbl (
    id, tenant_id, version, party_id, series_subclass, probability_measure, oresmd_uri,
    provider_code, derivation_kind, derivation_config_id, derivation_config_version,
    modified_by, performed_by, change_reason_code, change_commentary
)
select x.id, ores_utility_system_tenant_id_fn(), 0,
       ores_iam_account_parties_system_party_id_fn(ores_utility_system_tenant_id_fn()),
       'volatility', 'risk_neutral', x.uri, x.provider, x.kind, x.blueprint, x.blueprint_version,
       current_user, current_user, 'system.initial_load', x.commentary
from (values
    ('0c6e6a0e-6a39-4f2b-9d5e-3b7f0c1a2d41'::uuid, 'bloomberg', 'OBSERVED',
     ores_utility_nil_uuid_fn(), 0,
     'oresmd://ir/USD?type=series&instrument=capfloor&quote=rate_nvol&index_name=USD-LIBOR-1M&index_tenor=1M&atm=0&relative=0',
     'The USD-LIBOR-1M cap quotes at absolute strikes'),
    ('5d2b8f61-1c7e-4a90-8f3d-6e4a9b2c7d15'::uuid, 'orestudio', 'IR_VOL_SURFACE_CALIBRATION',
     'a3f1c2d4-5b6e-4f78-9a0b-1c2d3e4f5a61'::uuid, 1,
     'oresmd://ir/USD?type=series&instrument=capfloor&quote=rate_nvol&index_name=USD-LIBOR-1M&index_tenor=1M&atm=0&relative=0',
     'The USD-LIBOR-1M cap surface its blueprint publishes, on the grid it states'),
    ('9e4c7a23-8b1d-4c56-a2e9-7f3b5d1c8a92'::uuid, 'bloomberg', 'OBSERVED',
     ores_utility_nil_uuid_fn(), 0,
     'oresmd://ir/USD?type=series&instrument=capfloor&quote=rate_nvol&index_name=USD-LIBOR-6M&index_tenor=6M&atm=0&relative=0',
     'The USD-LIBOR-6M cap quotes at absolute strikes'),
    ('2b7d9e15-4f3a-4b8c-9d61-5a2e8c7f3b04'::uuid, 'orestudio', 'IR_VOL_SURFACE_CALIBRATION',
     'b4e2d3c5-6c7f-4a89-8b1c-2d3e4f5a6b72'::uuid, 1,
     'oresmd://ir/USD?type=series&instrument=capfloor&quote=rate_nvol&index_name=USD-LIBOR-6M&index_tenor=6M&atm=0&relative=0',
     'The USD-LIBOR-6M cap surface its blueprint publishes, on the grid it states'),
    ('d599880d-016b-49ad-8c11-be61857d8b3d'::uuid, 'bloomberg', 'OBSERVED',
     ores_utility_nil_uuid_fn(), 0,
     'oresmd://ir/USD?type=series&instrument=capfloor&quote=rate_nvol&index_name=USD-SOFR&index_tenor=1D&atm=0&relative=0',
     'The USD-SOFR cap quotes at absolute strikes'),
    ('1f7f2eb0-cd01-4c3c-a3d7-01905f08fc54'::uuid, 'orestudio', 'IR_VOL_SURFACE_CALIBRATION',
     'fa320403-ad37-45f6-b3e4-79d6f3e9c426'::uuid, 1,
     'oresmd://ir/USD?type=series&instrument=capfloor&quote=rate_nvol&index_name=USD-SOFR&index_tenor=1D&atm=0&relative=0',
     'The USD-SOFR cap surface its blueprint publishes, on the grid it states'),
    ('039b3326-c2bf-4118-a50c-484767cfe489'::uuid, 'bloomberg', 'OBSERVED',
     ores_utility_nil_uuid_fn(), 0,
     'oresmd://ir/GBP?type=series&instrument=capfloor&quote=rate_nvol&index_name=GBP-SONIA&index_tenor=1D&atm=0&relative=0',
     'The GBP-SONIA cap quotes at absolute strikes'),
    ('9830f0f6-cdc4-42a4-bd99-3fe28d2d6f3c'::uuid, 'orestudio', 'IR_VOL_SURFACE_CALIBRATION',
     '849fb468-b5ab-4850-ba31-ec2b6fa74531'::uuid, 1,
     'oresmd://ir/GBP?type=series&instrument=capfloor&quote=rate_nvol&index_name=GBP-SONIA&index_tenor=1D&atm=0&relative=0',
     'The GBP-SONIA cap surface its blueprint publishes, on the grid it states'),
    ('69b6ae24-bc6d-4d37-abdf-68b450a333b0'::uuid, 'bloomberg', 'OBSERVED',
     ores_utility_nil_uuid_fn(), 0,
     'oresmd://ir/HKD?type=series&instrument=capfloor&quote=rate_nvol&index_name=HKD-HONIA&index_tenor=1D&atm=0&relative=0',
     'The HKD-HONIA cap quotes at absolute strikes'),
    ('9e09fc37-1985-46a7-b374-01cb0c6fb4cf'::uuid, 'orestudio', 'IR_VOL_SURFACE_CALIBRATION',
     '81506706-c61b-4e5c-96cc-cd2ee1f4a7e4'::uuid, 1,
     'oresmd://ir/HKD?type=series&instrument=capfloor&quote=rate_nvol&index_name=HKD-HONIA&index_tenor=1D&atm=0&relative=0',
     'The HKD-HONIA cap surface its blueprint publishes, on the grid it states'),
    ('b556fbaf-84fd-43e1-87f5-93f9081e2b2e'::uuid, 'bloomberg', 'OBSERVED',
     ores_utility_nil_uuid_fn(), 0,
     'oresmd://ir/GBP?type=series&instrument=capfloor&quote=rate_nvol&index_name=GBP-LIBOR-3M&index_tenor=3M&atm=0&relative=0',
     'The GBP-LIBOR-3M cap quotes at absolute strikes'),
    ('d75a14f7-91ac-459e-a644-84658f30f0e1'::uuid, 'orestudio', 'IR_VOL_SURFACE_CALIBRATION',
     '50e41c39-51d1-4d41-aad8-e1b3e9578486'::uuid, 1,
     'oresmd://ir/GBP?type=series&instrument=capfloor&quote=rate_nvol&index_name=GBP-LIBOR-3M&index_tenor=3M&atm=0&relative=0',
     'The GBP-LIBOR-3M cap surface its blueprint publishes, on the grid it states')
) as x(id, provider, kind, blueprint, blueprint_version, uri, commentary)
where not exists (
    select 1 from ores_marketdata_market_series_tbl s
    where s.tenant_id = ores_utility_system_tenant_id_fn()
      and s.valid_to = ores_utility_infinity_timestamp_fn()
      and s.party_id = ores_iam_account_parties_system_party_id_fn(
              ores_utility_system_tenant_id_fn())
      and s.oresmd_uri = x.uri
      and s.provider_code = x.provider);

-- compass:except(single_writer/second_writer) expires=2027-05-18 approver=marco reason=the populate script writes the system tenant's series and the DQ publish writes a tenant's own: the two write different tenants' rows
insert into ores_marketdata_market_series_asset_classes_tbl (
    market_series_id, tenant_id, asset_class_code, version,
    modified_by, performed_by, change_reason_code, change_commentary
)
select s.id, s.tenant_id, 'interest_rates', 0,
       current_user, current_user, 'system.initial_load',
       'A cap and floor series is an interest rates series'
from ores_marketdata_market_series_tbl s
where s.tenant_id = ores_utility_system_tenant_id_fn()
  and s.valid_to = ores_utility_infinity_timestamp_fn()
  and s.party_id = ores_iam_account_parties_system_party_id_fn(ores_utility_system_tenant_id_fn())
  and s.provider_code in ('bloomberg', 'orestudio')
  and s.oresmd_uri in (
      'oresmd://ir/USD?type=series&instrument=capfloor&quote=rate_nvol&index_name=USD-LIBOR-1M&index_tenor=1M&atm=0&relative=0',
      'oresmd://ir/USD?type=series&instrument=capfloor&quote=rate_nvol&index_name=USD-LIBOR-6M&index_tenor=6M&atm=0&relative=0',
      'oresmd://ir/USD?type=series&instrument=capfloor&quote=rate_nvol&index_name=USD-SOFR&index_tenor=1D&atm=0&relative=0',
      'oresmd://ir/GBP?type=series&instrument=capfloor&quote=rate_nvol&index_name=GBP-SONIA&index_tenor=1D&atm=0&relative=0',
      'oresmd://ir/HKD?type=series&instrument=capfloor&quote=rate_nvol&index_name=HKD-HONIA&index_tenor=1D&atm=0&relative=0',
      'oresmd://ir/GBP?type=series&instrument=capfloor&quote=rate_nvol&index_name=GBP-LIBOR-3M&index_tenor=3M&atm=0&relative=0')
  and not exists (
      select 1 from ores_marketdata_market_series_asset_classes_tbl j
      where j.tenant_id = s.tenant_id
        and j.market_series_id = s.id
        and j.asset_class_code = 'interest_rates'
        and j.valid_to = ores_utility_infinity_timestamp_fn());

-- Summary.
select 'marketdata_market_series (cap and floor)' as entity, count(*) as count
from ores_marketdata_market_series_tbl
where tenant_id = ores_utility_system_tenant_id_fn()
  and oresmd_uri like 'oresmd://ir/%?type=series&instrument=capfloor&%'
  and valid_to = ores_utility_infinity_timestamp_fn();
