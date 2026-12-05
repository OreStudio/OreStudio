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
 * Probability Measure Codes Population Script
 *
 * Populates the closed set of probability measures a market series can be
 * stated in. This table is the source of truth for the set; no C++ enum
 * mirrors it.
 *
 * The set is closed on purpose: a measure is not a free-text label, and a typo
 * would be a third measure the store cannot tell from the two it knows. The
 * two members answer different questions, and a series states exactly one of
 * them.
 *
 * This script is idempotent - uses INSERT ON CONFLICT.
 */

\echo '--- Probability Measure Codes ---'

insert into ores_refdata_probability_measure_codes_tbl (
    tenant_id, code, version, name, description, display_order,
    modified_by, performed_by, change_reason_code, change_commentary
)
values
    (ores_utility_system_tenant_id_fn(), 'physical', 0, 'Physical (P)',
     'The real-world measure: a value observed, or estimated from a history as it actually occurred. A realised volatility and a published fixing are physical. It is the measure every forecast starts in, and the one a change of measure leaves; a value carried out of it into the risk-neutral measure is no longer an observation of anything that happened.',
     1, current_user, current_user, 'system.initial_load', 'Initial population of probability measure codes'),
    (ores_utility_system_tenant_id_fn(), 'risk_neutral', 0, 'Risk-Neutral (Q)',
     'The pricing measure: a value a market quotes, or a price consistent with no arbitrage. An implied volatility and a traded swap rate are risk-neutral. It is where prices live and where a physical estimate is carried before it can be priced; reading a physical value as if it were one of these is the error this column exists to prevent, and the crossing between the two costs the volatility risk premium.',
     2, current_user, current_user, 'system.initial_load', 'Initial population of probability measure codes')
on conflict (tenant_id, code)
where valid_to = ores_utility_infinity_timestamp_fn()
do nothing;

-- Summary
select 'refdata_probability_measure_codes' as entity, count(*) as count
from ores_refdata_probability_measure_codes_tbl;
