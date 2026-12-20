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
 * The USD Swaption Series, Quoted and Fitted
 *
 * Two series the interest rate surface path needs before a calibration can run, and
 * both seeded rather than left to the code that writes them, so a blueprint has a
 * series to name on a fresh database.
 *
 * - The quotes: oresmd://ir/USD?type=series&instrument=swaption&quote=rate_nvol, the
 *   currency's swaption quotes under the producer of the platform's own arithmetic.
 *   The derived source mints this series itself when it first states a quote, by the
 *   same (URI, provider, party) key this row uses, so the seed is a name the source
 *   then writes into and not a second series beside it. It states IR_VOL_DERIVATION
 *   with the engine's method id, which is what the source stamps, and the physical
 *   measure, because no step carries a derived volatility to the risk-neutral one.
 * - The surface: the same instrument and quote with the surface's own tag, the series
 *   a calibration writes the fitted grid into. Its kind is the calibration's, its config
 *   is the blueprint that fitted it, and its version is the first version the calibration
 *   stamps: a derived series cannot state version zero, which is the sentinel a directly
 *   observed one carries.
 *
 * The parties are the system tenant's system party, as every seeded market series is:
 * the quotes are the platform's own arithmetic and the surface is fitted from them.
 *
 * This script is idempotent: each row is written only where the store does not already hold it.
 */

\echo '--- The Swaption Series ---'

-- A series the derived source wrote before this seed ran is the same series, so a row
-- that exists under its own id is left alone: the seed's own id is the one the emitter
-- mints only when it writes first. The insert trigger raises rather than a constraint
-- failing, so the guard is a select and not an ON CONFLICT clause.
-- compass:except(single_writer/second_writer) expires=2027-05-18 approver=marco reason=the populate script writes the system tenant's series and the DQ publish writes a tenant's own: the two write different tenants' rows
insert into ores_marketdata_market_series_tbl (
    id, tenant_id, version, party_id, series_subclass, probability_measure, oresmd_uri,
    provider_code, derivation_kind, derivation_config_id, derivation_config_version,
    modified_by, performed_by, change_reason_code, change_commentary
)
select '6862f2bb-fa64-473a-a895-cb17b4104c86'::uuid,
       ores_utility_system_tenant_id_fn(), 0,
       ores_iam_account_parties_system_party_id_fn(ores_utility_system_tenant_id_fn()),
       'volatility', 'risk_neutral', 'oresmd://ir/USD?type=series&instrument=swaption&quote=rate_nvol',
       'orestudio', 'IR_VOL_DERIVATION', '2869a43f-2202-5b12-9e30-cfd8d5df3500'::uuid, 5,
       current_user, current_user, 'system.initial_load',
       'The USD swaption quotes the derived source states'
where not exists (
    select 1 from ores_marketdata_market_series_tbl s
    where s.tenant_id = ores_utility_system_tenant_id_fn()
      and s.valid_to = ores_utility_infinity_timestamp_fn()
      and s.party_id = ores_iam_account_parties_system_party_id_fn(
              ores_utility_system_tenant_id_fn())
      and s.oresmd_uri = 'oresmd://ir/USD?type=series&instrument=swaption&quote=rate_nvol'
      and s.provider_code = 'orestudio');

insert into ores_marketdata_market_series_tbl (
    id, tenant_id, version, party_id, series_subclass, probability_measure, oresmd_uri,
    provider_code, derivation_kind, derivation_config_id, derivation_config_version,
    modified_by, performed_by, change_reason_code, change_commentary
)
select 'b0c42819-d8da-4486-be9a-6051771394ce'::uuid,
       ores_utility_system_tenant_id_fn(), 0,
       ores_iam_account_parties_system_party_id_fn(ores_utility_system_tenant_id_fn()),
       'volatility', 'risk_neutral',
       'oresmd://ir/USD?type=series&instrument=swaption&quote=rate_nvol&quote_tag=SURFACE-USD',
       'orestudio', 'IR_VOL_SURFACE_CALIBRATION',
       'b2540879-be66-4c54-abb4-431132ced848'::uuid, 1,
       current_user, current_user, 'system.initial_load',
       'The USD swaption surface the calibration fits, on the grid its blueprint states'
where not exists (
    select 1 from ores_marketdata_market_series_tbl s
    where s.tenant_id = ores_utility_system_tenant_id_fn()
      and s.valid_to = ores_utility_infinity_timestamp_fn()
      and s.party_id = ores_iam_account_parties_system_party_id_fn(
              ores_utility_system_tenant_id_fn())
      and s.oresmd_uri =
          'oresmd://ir/USD?type=series&instrument=swaption&quote=rate_nvol&quote_tag=SURFACE-USD'
      and s.provider_code = 'orestudio');

-- The quotes and the surface are interest rates series, which the junction carries
-- rather than the series row. The rows are found by their URI and not by the ids above,
-- because a database the derived source has already written into holds the quotes series
-- under its own id: the seed states the same series and must find it.
-- compass:except(single_writer/second_writer) expires=2027-05-18 approver=marco reason=the populate script writes the system tenant's series and the DQ publish writes a tenant's own: the two write different tenants' rows
insert into ores_marketdata_market_series_asset_classes_tbl (
    market_series_id, tenant_id, asset_class_code, version,
    modified_by, performed_by, change_reason_code, change_commentary
)
select s.id, s.tenant_id, 'interest_rates', 0,
       current_user, current_user, 'system.initial_load',
       'The USD swaption series is an interest rates series'
from ores_marketdata_market_series_tbl s
where s.tenant_id = ores_utility_system_tenant_id_fn()
  and s.valid_to = ores_utility_infinity_timestamp_fn()
  and s.oresmd_uri in (
      'oresmd://ir/USD?type=series&instrument=swaption&quote=rate_nvol',
      'oresmd://ir/USD?type=series&instrument=swaption&quote=rate_nvol&quote_tag=SURFACE-USD')
  and not exists (
      select 1 from ores_marketdata_market_series_asset_classes_tbl j
      where j.tenant_id = s.tenant_id
        and j.market_series_id = s.id
        and j.asset_class_code = 'interest_rates'
        and j.valid_to = ores_utility_infinity_timestamp_fn());

-- The GBP, HKD and EUR swaption series. No history derives any of them, so the quotes
-- series names Bloomberg, the first vendor of the house's order, as a cap blueprint's
-- does: a party reads its own vendor's quotes of the same URI, and a party with no
-- swaption vendor has a provider to wait on. The surface series is the platform's own,
-- under the surface's tag, and its config is the blueprint that fits it
-- (refdata_ir_vol_surface_blueprints_populate.sql).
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
    ('821c7022-5e7b-4528-9227-7edc9adae968'::uuid, 'bloomberg', 'OBSERVED',
     ores_utility_nil_uuid_fn(), 0,
     'oresmd://ir/GBP?type=series&instrument=swaption&quote=rate_nvol',
     'The GBP swaption quotes'),
    ('a42a0e19-cfe2-43b6-970e-014f1c7318f1'::uuid, 'orestudio', 'IR_VOL_SURFACE_CALIBRATION',
     'aaf75d92-a349-4a52-825a-9b091194bdd3'::uuid, 1,
     'oresmd://ir/GBP?type=series&instrument=swaption&quote=rate_nvol&quote_tag=SURFACE-GBP',
     'The GBP swaption surface the calibration fits, on the grid its blueprint states'),
    ('2a9b987d-f651-48dc-92d2-bfecfe4fb181'::uuid, 'bloomberg', 'OBSERVED',
     ores_utility_nil_uuid_fn(), 0,
     'oresmd://ir/HKD?type=series&instrument=swaption&quote=rate_nvol',
     'The HKD swaption quotes'),
    ('f7364f58-23d6-410c-8b2f-f6e0798943dd'::uuid, 'orestudio', 'IR_VOL_SURFACE_CALIBRATION',
     'ba8edec6-4af5-4b23-8d73-38f4cf20abab'::uuid, 1,
     'oresmd://ir/HKD?type=series&instrument=swaption&quote=rate_nvol&quote_tag=SURFACE-HKD',
     'The HKD swaption surface the calibration fits, on the grid its blueprint states'),
    ('9d47c88e-c33a-40b5-ba89-1e2ea98b07f0'::uuid, 'bloomberg', 'OBSERVED',
     ores_utility_nil_uuid_fn(), 0,
     'oresmd://ir/EUR?type=series&instrument=swaption&quote=rate_nvol',
     'The EUR swaption quotes'),
    ('46c54304-9520-4a9f-a214-bde821d88421'::uuid, 'orestudio', 'IR_VOL_SURFACE_CALIBRATION',
     '315e1716-7027-4e33-8f70-7a611dabbbc0'::uuid, 1,
     'oresmd://ir/EUR?type=series&instrument=swaption&quote=rate_nvol&quote_tag=SURFACE-EUR',
     'The EUR swaption surface the calibration fits, on the grid its blueprint states')
) as x(id, provider, kind, blueprint, blueprint_version, uri, commentary)
where not exists (
    select 1 from ores_marketdata_market_series_tbl s
    where s.tenant_id = ores_utility_system_tenant_id_fn()
      and s.valid_to = ores_utility_infinity_timestamp_fn()
      and s.party_id = ores_iam_account_parties_system_party_id_fn(
              ores_utility_system_tenant_id_fn())
      and s.oresmd_uri = x.uri
      and s.provider_code = x.provider);

insert into ores_marketdata_market_series_asset_classes_tbl (
    market_series_id, tenant_id, asset_class_code, version,
    modified_by, performed_by, change_reason_code, change_commentary
)
select s.id, s.tenant_id, 'interest_rates', 0,
       current_user, current_user, 'system.initial_load',
       'A GBP, HKD or EUR swaption series is an interest rates series'
from ores_marketdata_market_series_tbl s
where s.tenant_id = ores_utility_system_tenant_id_fn()
  and s.valid_to = ores_utility_infinity_timestamp_fn()
  and s.party_id = ores_iam_account_parties_system_party_id_fn(ores_utility_system_tenant_id_fn())
  and s.provider_code in ('bloomberg', 'orestudio')
  and s.oresmd_uri in (
      'oresmd://ir/GBP?type=series&instrument=swaption&quote=rate_nvol',
      'oresmd://ir/GBP?type=series&instrument=swaption&quote=rate_nvol&quote_tag=SURFACE-GBP',
      'oresmd://ir/HKD?type=series&instrument=swaption&quote=rate_nvol',
      'oresmd://ir/HKD?type=series&instrument=swaption&quote=rate_nvol&quote_tag=SURFACE-HKD',
      'oresmd://ir/EUR?type=series&instrument=swaption&quote=rate_nvol',
      'oresmd://ir/EUR?type=series&instrument=swaption&quote=rate_nvol&quote_tag=SURFACE-EUR')
  and not exists (
      select 1 from ores_marketdata_market_series_asset_classes_tbl j
      where j.tenant_id = s.tenant_id
        and j.market_series_id = s.id
        and j.asset_class_code = 'interest_rates'
        and j.valid_to = ores_utility_infinity_timestamp_fn());

-- Summary.
select 'marketdata_market_series (swaption)' as entity, count(*) as count
from ores_marketdata_market_series_tbl
where tenant_id = ores_utility_system_tenant_id_fn()
  and oresmd_uri like 'oresmd://ir/%?type=series&instrument=swaption&quote=rate_nvol%'
  and valid_to = ores_utility_infinity_timestamp_fn();
