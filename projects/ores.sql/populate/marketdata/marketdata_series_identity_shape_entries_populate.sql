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
 * Series Identity Shape Entries
 *
 * The identity fields each shape requires and forbids, so the writer that projects
 * an identity row from an oresmd URI can refuse a row that misses one or carries
 * one the family does not use. An entry names its shape by code; the shapes are in
 * marketdata_series_identity_shapes_populate.sql, which runs first.
 *
 * required means a row of the family that leaves the field empty is not an
 * identity; forbidden means the field states something untrue about the family.
 * A field a shape does not mention is one the family does not use, and the writer
 * leaves it as the URI parse left it.
 *
 * unit_ccy is forbidden on every rate family and required on every FX one. A rate
 * is a proportion, not a level of one currency in another, and the column says
 * nothing about a fixing, a swap rate or a curve.
 *
 * The rows here cover the families the curve, fixing and surface work creates: the
 * IBOR and swap fixings, the IR rate and volatility series, and the FX spot, forward
 * and volatility families that share the mechanism. A family with no row is not stated yet, and
 * the writer warns for it rather than refusing: the warning is the backlog, and a
 * family an owner states is then refused when it is written wrong.
 *
 * This script is idempotent - uses INSERT ON CONFLICT.
 */

\echo '--- Series Identity Shape Entries ---'

insert into ores_marketdata_series_identity_shape_entries_tbl (
    tenant_id, id, shape_code, field, requirement, description,
    version, modified_by, performed_by, change_reason_code, change_commentary
)
values
    -- ir.index_fixing.ibor
    (ores_utility_system_tenant_id_fn(), gen_random_uuid(), 'ir.index_fixing.ibor', 'ccy', 'required',
     'A fixing is a rate of one currency, and the currency is part of what names it.',
     0, current_user, current_user, 'system.initial_load', 'Initial population of series identity shape entries'),
    (ores_utility_system_tenant_id_fn(), gen_random_uuid(), 'ir.index_fixing.ibor', 'index', 'required',
     'The index family -- ibor, euribor -- is what the fixing is a fixing of.',
     0, current_user, current_user, 'system.initial_load', 'Initial population of series identity shape entries'),
    (ores_utility_system_tenant_id_fn(), gen_random_uuid(), 'ir.index_fixing.ibor', 'index_name', 'required',
     'An IBOR fixing is named by its index, and an overnight convention by its own name, so the name is part of its identity.',
     0, current_user, current_user, 'system.initial_load', 'Initial population of series identity shape entries'),
    (ores_utility_system_tenant_id_fn(), gen_random_uuid(), 'ir.index_fixing.ibor', 'unit_ccy', 'forbidden',
     'A rate is a proportion, not a level of one currency in another.',
     0, current_user, current_user, 'system.initial_load', 'Initial population of series identity shape entries'),
    -- ir.index_fixing.swap
    (ores_utility_system_tenant_id_fn(), gen_random_uuid(), 'ir.index_fixing.swap', 'ccy', 'required',
     'A swap fixing is a rate of one currency.',
     0, current_user, current_user, 'system.initial_load', 'Initial population of series identity shape entries'),
    (ores_utility_system_tenant_id_fn(), gen_random_uuid(), 'ir.index_fixing.swap', 'index', 'required',
     'The index family says the fixing is of a swap rather than of an IBOR.',
     0, current_user, current_user, 'system.initial_load', 'Initial population of series identity shape entries'),
    (ores_utility_system_tenant_id_fn(), gen_random_uuid(), 'ir.index_fixing.swap', 'tenor', 'required',
     'A swap fixing is named by its tenor: there is one fixing per tenor and no index name.',
     0, current_user, current_user, 'system.initial_load', 'Initial population of series identity shape entries'),
    (ores_utility_system_tenant_id_fn(), gen_random_uuid(), 'ir.index_fixing.swap', 'index_name', 'forbidden',
     'A swap fixing has no index name; its tenor is what names it.',
     0, current_user, current_user, 'system.initial_load', 'Initial population of series identity shape entries'),
    (ores_utility_system_tenant_id_fn(), gen_random_uuid(), 'ir.index_fixing.swap', 'unit_ccy', 'forbidden',
     'A rate is a proportion, not a level of one currency in another.',
     0, current_user, current_user, 'system.initial_load', 'Initial population of series identity shape entries'),
    -- ir.yield
    (ores_utility_system_tenant_id_fn(), gen_random_uuid(), 'ir.yield', 'ccy', 'required',
     'The curve a rate belongs to is a currency, and the rate is of that currency.',
     0, current_user, current_user, 'system.initial_load', 'Initial population of series identity shape entries'),
    (ores_utility_system_tenant_id_fn(), gen_random_uuid(), 'ir.yield', 'instrument_type', 'required',
     'A deposit, a swap and a basis swap at the same tenor are different rates.',
     0, current_user, current_user, 'system.initial_load', 'Initial population of series identity shape entries'),
    (ores_utility_system_tenant_id_fn(), gen_random_uuid(), 'ir.yield', 'quote_type', 'required',
     'The rate quoted and the spread quoted are two series of one instrument.',
     0, current_user, current_user, 'system.initial_load', 'Initial population of series identity shape entries'),
    (ores_utility_system_tenant_id_fn(), gen_random_uuid(), 'ir.yield', 'unit_ccy', 'forbidden',
     'A rate is a proportion, not a level of one currency in another; a cross-currency basis states its currencies in the fixed and float fields.',
     0, current_user, current_user, 'system.initial_load', 'Initial population of series identity shape entries'),
    -- ir.xccy
    (ores_utility_system_tenant_id_fn(), gen_random_uuid(), 'ir.xccy', 'ccy', 'required',
     'The curve a cross-currency quote builds is a currency, and the quote is of that currency.',
     0, current_user, current_user, 'system.initial_load', 'Initial population of series identity shape entries'),
    (ores_utility_system_tenant_id_fn(), gen_random_uuid(), 'ir.xccy', 'instrument_type', 'required',
     'A basis swap and a fixed-float swap across two currencies at the same tenor are different quotes.',
     0, current_user, current_user, 'system.initial_load', 'Initial population of series identity shape entries'),
    (ores_utility_system_tenant_id_fn(), gen_random_uuid(), 'ir.xccy', 'quote_type', 'required',
     'The basis spread quoted and the rate quoted are two series of one instrument.',
     0, current_user, current_user, 'system.initial_load', 'Initial population of series identity shape entries'),
    (ores_utility_system_tenant_id_fn(), gen_random_uuid(), 'ir.xccy', 'unit_ccy', 'forbidden',
     'A basis is a proportion, not a level of one currency in another; a cross-currency quote states its second currency in the flat, fixed or float fields.',
     0, current_user, current_user, 'system.initial_load', 'Initial population of series identity shape entries'),
    -- fx.index_fixing.fx
    (ores_utility_system_tenant_id_fn(), gen_random_uuid(), 'fx.index_fixing.fx', 'ccy', 'required',
     'An FX fixing is the price of one currency in another, so both are part of its identity.',
     0, current_user, current_user, 'system.initial_load', 'Initial population of series identity shape entries'),
    (ores_utility_system_tenant_id_fn(), gen_random_uuid(), 'fx.index_fixing.fx', 'unit_ccy', 'required',
     'An FX fixing is the price of one currency in another, so both are part of its identity.',
     0, current_user, current_user, 'system.initial_load', 'Initial population of series identity shape entries'),
    (ores_utility_system_tenant_id_fn(), gen_random_uuid(), 'fx.index_fixing.fx', 'index', 'required',
     'The index family says the fixing is an FX one and not an interest rate one.',
     0, current_user, current_user, 'system.initial_load', 'Initial population of series identity shape entries'),
    (ores_utility_system_tenant_id_fn(), gen_random_uuid(), 'fx.index_fixing.fx', 'source', 'required',
     'An FX fixing is the fixing of one authority; two authorities are two series.',
     0, current_user, current_user, 'system.initial_load', 'Initial population of series identity shape entries'),
    -- fx.spot
    (ores_utility_system_tenant_id_fn(), gen_random_uuid(), 'fx.spot', 'ccy', 'required',
     'A pair is named by its base currency and its unit currency.',
     0, current_user, current_user, 'system.initial_load', 'Initial population of series identity shape entries'),
    (ores_utility_system_tenant_id_fn(), gen_random_uuid(), 'fx.spot', 'unit_ccy', 'required',
     'A pair is named by its base currency and its unit currency.',
     0, current_user, current_user, 'system.initial_load', 'Initial population of series identity shape entries'),
    (ores_utility_system_tenant_id_fn(), gen_random_uuid(), 'fx.spot', 'instrument_type', 'required',
     'A spot, a forward and an option of one pair are three instruments.',
     0, current_user, current_user, 'system.initial_load', 'Initial population of series identity shape entries'),
    (ores_utility_system_tenant_id_fn(), gen_random_uuid(), 'fx.spot', 'quote_type', 'required',
     'The same pair quoted as a price and as points are two series.',
     0, current_user, current_user, 'system.initial_load', 'Initial population of series identity shape entries'),
    -- fx.forward
    (ores_utility_system_tenant_id_fn(), gen_random_uuid(), 'fx.forward', 'ccy', 'required',
     'A forward is named by the pair it is for.',
     0, current_user, current_user, 'system.initial_load', 'Initial population of series identity shape entries'),
    (ores_utility_system_tenant_id_fn(), gen_random_uuid(), 'fx.forward', 'unit_ccy', 'required',
     'A forward is named by the pair it is for.',
     0, current_user, current_user, 'system.initial_load', 'Initial population of series identity shape entries'),
    (ores_utility_system_tenant_id_fn(), gen_random_uuid(), 'fx.forward', 'instrument_type', 'required',
     'A forward and an option of one pair are two instruments.',
     0, current_user, current_user, 'system.initial_load', 'Initial population of series identity shape entries'),
    (ores_utility_system_tenant_id_fn(), gen_random_uuid(), 'fx.forward', 'quote_type', 'required',
     'The same forward quoted as a price and as points are two series.',
     0, current_user, current_user, 'system.initial_load', 'Initial population of series identity shape entries'),
    -- ir.volatility
    (ores_utility_system_tenant_id_fn(), gen_random_uuid(), 'ir.volatility', 'ccy', 'required',
     'A volatility is a proportion of one currency, and the currency is part of what names it.',
     0, current_user, current_user, 'system.initial_load', 'Initial population of series identity shape entries'),
    (ores_utility_system_tenant_id_fn(), gen_random_uuid(), 'ir.volatility', 'instrument_type', 'required',
     'The swaption quotes and the surface fitted from them are instruments, and a second instrument is a second series.',
     0, current_user, current_user, 'system.initial_load', 'Initial population of series identity shape entries'),
    (ores_utility_system_tenant_id_fn(), gen_random_uuid(), 'ir.volatility', 'quote_type', 'required',
     'The quotes a surface is fitted from and the surface itself are two series of one instrument.',
     0, current_user, current_user, 'system.initial_load', 'Initial population of series identity shape entries'),
    (ores_utility_system_tenant_id_fn(), gen_random_uuid(), 'ir.volatility', 'unit_ccy', 'forbidden',
     'A volatility is a proportion, not a level of one currency in another.',
     0, current_user, current_user, 'system.initial_load', 'Initial population of series identity shape entries'),
    -- fx.volatility
    (ores_utility_system_tenant_id_fn(), gen_random_uuid(), 'fx.volatility', 'ccy', 'required',
     'A surface is named by the pair it is for and by its surface id.',
     0, current_user, current_user, 'system.initial_load', 'Initial population of series identity shape entries'),
    (ores_utility_system_tenant_id_fn(), gen_random_uuid(), 'fx.volatility', 'unit_ccy', 'required',
     'A surface is named by the pair it is for.',
     0, current_user, current_user, 'system.initial_load', 'Initial population of series identity shape entries'),
    (ores_utility_system_tenant_id_fn(), gen_random_uuid(), 'fx.volatility', 'instrument_type', 'required',
     'A surface and a forward of one pair are two instruments.',
     0, current_user, current_user, 'system.initial_load', 'Initial population of series identity shape entries'),
    (ores_utility_system_tenant_id_fn(), gen_random_uuid(), 'fx.volatility', 'quote_type', 'required',
     'The same surface quoted as a volatility and as a price are two series.',
     0, current_user, current_user, 'system.initial_load', 'Initial population of series identity shape entries'),
    (ores_utility_system_tenant_id_fn(), gen_random_uuid(), 'security.index_fixing.cmb', 'tenor', 'required',
     'A constant maturity fixing is named by its tenor: there is one fixing a tenor of the curve.',
     0, current_user, current_user, 'system.initial_load', 'Initial population of series identity shape entries'),
    (ores_utility_system_tenant_id_fn(), gen_random_uuid(), 'security.index_fixing.cmb', 'family', 'required',
     'The curve the fixing belongs to, such as US-TREASURY, is what separates one issuer''s curve from another''s.',
     0, current_user, current_user, 'system.initial_load', 'Initial population of series identity shape entries'),
    (ores_utility_system_tenant_id_fn(), gen_random_uuid(), 'security.index_fixing.cmb', 'index', 'required',
     'The index family says the fixing is of a constant maturity bond rather than of an IBOR or a swap.',
     0, current_user, current_user, 'system.initial_load', 'Initial population of series identity shape entries'),
    (ores_utility_system_tenant_id_fn(), gen_random_uuid(), 'security.index_fixing.cmb', 'index_name', 'forbidden',
     'A constant maturity fixing has no index name; its curve and its tenor name it.',
     0, current_user, current_user, 'system.initial_load', 'Initial population of series identity shape entries'),
    (ores_utility_system_tenant_id_fn(), gen_random_uuid(), 'security.index_fixing.cmb', 'ccy', 'forbidden',
     'The address carries no currency: the curve the family names is the one the fixing belongs to.',
     0, current_user, current_user, 'system.initial_load', 'Initial population of series identity shape entries'),
    (ores_utility_system_tenant_id_fn(), gen_random_uuid(), 'security.index_fixing.cmb', 'unit_ccy', 'forbidden',
     'A rate is a proportion, not a level of one currency in another.',
     0, current_user, current_user, 'system.initial_load', 'Initial population of series identity shape entries')
on conflict (tenant_id, shape_code, field)
where valid_to = ores_utility_infinity_timestamp_fn()
do nothing;

-- Summary
select 'marketdata_series_identity_shape_entries' as entity, count(*) as count
from ores_marketdata_series_identity_shape_entries_tbl
where valid_to = ores_utility_infinity_timestamp_fn();
