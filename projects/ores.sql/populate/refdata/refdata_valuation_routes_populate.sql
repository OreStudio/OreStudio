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
 * Ledger Feed Types Population Script
 *
 * Populates how a book's ledger balance is fed -- not fed,
 * automatically, or manually -- mutually exclusive with every other
 * feed type.
 *
 * This script is idempotent - uses INSERT ON CONFLICT.
 */

\echo '--- Valuation Routes ---'

insert into ores_refdata_valuation_routes_tbl (
    tenant_id, code, version, name, description, display_order,
    modified_by, performed_by, change_reason_code, change_commentary
)
values
    (ores_utility_system_tenant_id_fn(), 'Grid', 0, 'Grid',
     'A report run sends the book''s trades to the engine, which values them from the market data. The default route of a book.',
     1, current_user, current_user, 'system.initial_load', 'Initial population of valuation routes'),
    (ores_utility_system_tenant_id_fn(), 'Manual', 0, 'Manual',
     'The book carries real risk, but its value is an external mark rather than an engine value. A report run does not send its trades to the engine and does not count a missing market address as a gap.',
     2, current_user, current_user, 'system.initial_load', 'Initial population of valuation routes'),
    (ores_utility_system_tenant_id_fn(), 'None', 0, 'None',
     'The book is not valued. A report run leaves its trades out.',
     3, current_user, current_user, 'system.initial_load', 'Initial population of valuation routes')
on conflict (tenant_id, code)
where valid_to = ores_utility_infinity_timestamp_fn()
do nothing;

-- Summary
select 'refdata_valuation_routes' as entity, count(*) as count
from ores_refdata_valuation_routes_tbl;
