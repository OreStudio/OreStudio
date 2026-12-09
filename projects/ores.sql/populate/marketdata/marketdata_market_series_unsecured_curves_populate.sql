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
 * Unsecured Curve Output Series Population Script
 *
 * Seeds the output series of every member of the UNSECURED curve families that
 * refdata_ir_curve_unsecured_families_populate.sql derives from the IBOR seed.
 * The blueprints name their output series by id, so this script runs after the
 * reference data and writes one series for each, at the address the blueprint's
 * name gives. The members read the IBOR quote series, which exist already.
 *
 * A rerun writes no series that exists, so it never resets a row the republish
 * service has already stamped.
 */

-- compass:except(single_writer/second_writer) expires=2027-05-18 approver=marco reason=the populate script writes the system tenant's row and the publish writes a tenant's own: the seeds write the system tenant's bootstrapped series, and the market data publish writes a series for the tenant that asked for it
insert into ores_marketdata_market_series_tbl (
    id, tenant_id, version, party_id, series_subclass, probability_measure, oresmd_uri,
    provider_code, derivation_kind, derivation_config_id, derivation_config_version,
    modified_by, performed_by, change_reason_code, change_commentary
)
select c.output_series_id, ores_utility_system_tenant_id_fn(), 0,
       ores_iam_account_parties_system_party_id_fn(ores_utility_system_tenant_id_fn()),
       'yield', 'physical', ores_marketdata_curve_series_uri_fn(c.currency_code, 'discount', c.name),
       'ore', 'OBSERVED', ores_utility_nil_uuid_fn(), 0,
       current_user, current_user, 'system.initial_load',
       'Bootstrapped ' || c.name || ' ' || lower(c.curve_family_role) ||
       ' curve of the unsecured family: republish output, stamped IR_CURVE_BOOTSTRAP on first republish'
from ores_refdata_ir_curve_bootstrap_configs_tbl c
where c.tenant_id = ores_utility_system_tenant_id_fn()
  and c.valid_to = ores_utility_infinity_timestamp_fn()
  and c.funding_basis_code = 'UNSECURED'
  and not exists (select 1 from ores_marketdata_market_series_tbl s
                   where s.tenant_id = ores_utility_system_tenant_id_fn() and s.id = c.output_series_id
                     and s.valid_to = ores_utility_infinity_timestamp_fn())
on conflict (tenant_id, id)
where valid_to = ores_utility_infinity_timestamp_fn()
do nothing;

-- Summary
select 'market_series (unsecured curve outputs)' as entity, count(*) as count
from ores_marketdata_market_series_tbl s
join ores_refdata_ir_curve_bootstrap_configs_tbl c on c.output_series_id = s.id
where s.valid_to = ores_utility_infinity_timestamp_fn()
  and c.valid_to = ores_utility_infinity_timestamp_fn()
  and c.funding_basis_code = 'UNSECURED';
