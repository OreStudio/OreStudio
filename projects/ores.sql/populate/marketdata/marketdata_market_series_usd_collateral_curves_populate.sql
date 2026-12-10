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
 * USD-Collateral Curve Market Series Population Script
 *
 * Seeds, for each USD-collateral family that
 * refdata_ir_curve_usd_collateral_families_populate.sql writes, the two market
 * series its anchor needs:
 *
 *  - the bootstrapped curve the republish service writes into, named by the
 *    anchor, seeded OBSERVED with the sentinel and stamped IR_CURVE_BOOTSTRAP on
 *    its first republish;
 *
 *  - the ladder its quotes come from: the cross-currency basis the synthetic
 *    Bloomberg feed quotes for the currency against USD overnight flat, one
 *    datum per maturity. The ingest loop finds this row by its identity,
 *    provider and party and writes the feed's ticks into it.
 *
 * The system party holds no subscription and no route to bloomberg-a, so these
 * ladders hold no tick in the system tenant: they are rows of the catalogue.
 *
 * A rerun writes no series that exists, so it never resets a row the republish
 * service has already stamped.
 */

\echo '--- USD-Collateral Curve Market Series ---'

-- compass:except(single_writer/second_writer) expires=2027-05-18 approver=marco reason=the populate script writes the system tenant's row and the publish writes a tenant's own: the seeds write the system tenant's bootstrapped series, and the market data publish writes a series for the tenant that asked for it
insert into ores_marketdata_market_series_tbl (
    id, tenant_id, version, party_id, series_subclass, probability_measure, oresmd_uri,
    provider_code, derivation_kind, derivation_config_id, derivation_config_version,
    modified_by, performed_by, change_reason_code, change_commentary
)
select s.id, ores_utility_system_tenant_id_fn(), 0,
       ores_iam_account_parties_system_party_id_fn(ores_utility_system_tenant_id_fn()),
       s.subclass, 'physical', s.uri, s.provider, 'OBSERVED', ores_utility_nil_uuid_fn(), 0,
       current_user, current_user, 'system.initial_load', s.commentary
from (
    select c.output_series_id as id, 'yield' as subclass,
           ores_marketdata_curve_series_uri_fn(c.currency_code, 'discount', c.name) as uri,
           'ore' as provider,
           'Bootstrapped ' || c.name || ' curve of the USD-collateral family: republish output, '
           || 'stamped IR_CURVE_BOOTSTRAP on first republish' as commentary
    from ores_refdata_ir_curve_bootstrap_configs_tbl c
    where c.tenant_id = ores_utility_system_tenant_id_fn()
      and c.valid_to = ores_utility_infinity_timestamp_fn()
      and c.funding_basis_code = 'USD'
    union all
    select distinct p.market_series_id, 'xccy',
           'oresmd://ir/' || c.currency_code || '?type=series&instrument=cc_basis_swap'
           || '&quote=basis_spread&flat_ccy=USD&flat_term=1D&term=' || c.index_tenor,
           'bloomberg',
           'Cross-currency basis of ' || c.currency_code || ' against USD overnight flat: the '
           || 'ladder the ' || c.name || ' pillars name'
    from ores_refdata_ir_curve_bootstrap_configs_tbl c
    join ores_refdata_ir_curve_bootstrap_pillars_tbl p
      on p.tenant_id = c.tenant_id and p.bootstrap_config_id = c.id
     and p.valid_to = ores_utility_infinity_timestamp_fn()
    where c.tenant_id = ores_utility_system_tenant_id_fn()
      and c.valid_to = ores_utility_infinity_timestamp_fn()
      and c.funding_basis_code = 'USD'
) s
where not exists (select 1 from ores_marketdata_market_series_tbl x
                   where x.tenant_id = ores_utility_system_tenant_id_fn() and x.id = s.id
                     and x.valid_to = ores_utility_infinity_timestamp_fn())
on conflict (tenant_id, id)
where valid_to = ores_utility_infinity_timestamp_fn()
do nothing;

-- Summary
select 'market_series (USD-collateral curves)' as entity, s.series_subclass, count(*) as count
from ores_marketdata_market_series_tbl s
join ores_refdata_ir_curve_bootstrap_configs_tbl c
  on c.tenant_id = s.tenant_id and c.output_series_id = s.id
 and c.valid_to = ores_utility_infinity_timestamp_fn()
where s.valid_to = ores_utility_infinity_timestamp_fn()
  and c.funding_basis_code = 'USD'
group by s.series_subclass;
