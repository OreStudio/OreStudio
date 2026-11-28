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
 *   with the engine's method id, which is what the source stamps.
 * - The surface: the same instrument and quote with the surface's own tag, the series
 *   a calibration writes the fitted grid into. Its kind is the calibration's and its
 *   config is the blueprint that fitted it; the version is the blueprint's, which the
 *   calibration stamps as it writes.
 *
 * The parties are the system tenant's system party, as every seeded market series is:
 * the quotes are the platform's own arithmetic and the surface is fitted from them.
 *
 * This script is idempotent - uses INSERT ON CONFLICT DO NOTHING.
 */

\echo '--- The USD Swaption Series ---'

insert into ores_marketdata_market_series_tbl (
    id, tenant_id, version, party_id, series_subclass, oresmd_uri,
    provider_code, derivation_kind, derivation_config_id, derivation_config_version,
    modified_by, performed_by, change_reason_code, change_commentary
)
values
    (
        '6862f2bb-fa64-473a-a895-cb17b4104c86',
        ores_utility_system_tenant_id_fn(),
        0,
        ores_iam_account_parties_system_party_id_fn(ores_utility_system_tenant_id_fn()),
        'volatility', 'oresmd://ir/USD?type=series&instrument=swaption&quote=rate_nvol',
        'orestudio', 'IR_VOL_DERIVATION', '2869a43f-2202-5b12-9e30-cfd8d5df3500'::uuid, 1,
        current_user, current_user, 'system.initial_load',
        'The USD swaption quotes the derived source states'
    ),
    (
        'b0c42819-d8da-4486-be9a-6051771394ce',
        ores_utility_system_tenant_id_fn(),
        0,
        ores_iam_account_parties_system_party_id_fn(ores_utility_system_tenant_id_fn()),
        'volatility',
        'oresmd://ir/USD?type=series&instrument=swaption&quote=rate_nvol&quote_tag=SURFACE-USD',
        'orestudio', 'IR_VOL_SURFACE_CALIBRATION', 'b2540879-be66-4c54-abb4-431132ced848'::uuid, 0,
        current_user, current_user, 'system.initial_load',
        'The USD swaption surface the calibration fits, on the grid its blueprint states'
    )
on conflict (tenant_id, id)
where valid_to = ores_utility_infinity_timestamp_fn()
do nothing;

-- The quotes and the surface are interest rates series, which the junction carries
-- rather than the series row.
insert into ores_marketdata_market_series_asset_classes_tbl (
    market_series_id, tenant_id, asset_class_code, version,
    modified_by, performed_by, change_reason_code, change_commentary
)
values
    ('6862f2bb-fa64-473a-a895-cb17b4104c86', ores_utility_system_tenant_id_fn(),
     'interest_rates', 0, current_user, current_user, 'system.initial_load',
     'The USD swaption quotes are interest rates series'),
    ('b0c42819-d8da-4486-be9a-6051771394ce', ores_utility_system_tenant_id_fn(),
     'interest_rates', 0, current_user, current_user, 'system.initial_load',
     'The USD swaption surface is an interest rates series')
on conflict (tenant_id, market_series_id, asset_class_code)
where valid_to = ores_utility_infinity_timestamp_fn()
do nothing;

-- Summary.
select 'marketdata_market_series (USD swaption)' as entity, count(*) as count
from ores_marketdata_market_series_tbl
where tenant_id = ores_utility_system_tenant_id_fn()
  and oresmd_uri like 'oresmd://ir/USD?type=series&instrument=swaption&quote=rate_nvol%'
  and valid_to = ores_utility_infinity_timestamp_fn();
