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
 * USD-Collateral Curve Family Population Script
 *
 * Seeds the USD family of every currency the synthetic Bloomberg feed quotes a
 * cross-currency basis for and that has an overnight-index anchor: EUR, GBP,
 * JPY, CHF, AUD, CAD, NZD and SEK. NOK has a basis quote and no anchor, because
 * the bootstrap engine does not implement its day count, so it has no family.
 * The family discounts cash collateralised in USD, as
 * [[id:f9945224-7199-47ca-9897-a67c0c4105c4][The funding basis of a curve family]]
 * states.
 *
 * Each family is one FUNDING anchor of the USD basis, named after the
 * currency's overnight-index anchor with the suffix -USD. Its foreign anchor is
 * the USD overnight-index anchor, USD-SOFR-FOMC, and its index curve is the
 * currency's own overnight-index anchor, which projects the basis swap's
 * currency leg. The anchor takes the conventions of its index curve.
 *
 * The anchor's six pillars are the basis swaps the feed quotes, from spot to
 * 12M, 2Y, 3Y, 5Y, 7Y and 10Y. Every pillar names the currency's basis ladder,
 * seeded by marketdata_market_series_usd_collateral_curves_populate.sql, and
 * finds its rung by its maturity. The feed quotes no FX forward points, so the
 * curve starts at its 12M pillar.
 *
 * Every id is derived from the index curve's id, so a rerun names the same rows
 * and writes none of them again.
 */

\echo '--- USD-Collateral Curve Families ---'

create temporary table usd_family_members as
select src.id as index_curve_id,
       md5('USD-FAMILY-CONFIG:' || src.id::text)::uuid as id,
       md5('USD-FAMILY-OUTPUT:' || src.id::text)::uuid as output_series_id,
       md5('USD-FAMILY-LADDER:' || src.currency_code)::uuid as ladder_series_id,
       src.name || '-USD' as name,
       src.currency_code,
       src.index_tenor,
       src.interpolation_method,
       src.day_count_convention,
       src.tenor_convention_code,
       src.split_tenor_code
from ores_refdata_ir_curve_bootstrap_configs_tbl src
where src.tenant_id = ores_utility_system_tenant_id_fn()
  and src.valid_to = ores_utility_infinity_timestamp_fn()
  and src.curve_family_role = 'FUNDING'
  and src.funding_basis_code = 'OIS'
  and src.currency_code in ('EUR', 'GBP', 'JPY', 'CHF', 'AUD', 'CAD', 'NZD', 'SEK');

create temporary table usd_family_foreign as
select c.id
from ores_refdata_ir_curve_bootstrap_configs_tbl c
where c.tenant_id = ores_utility_system_tenant_id_fn()
  and c.valid_to = ores_utility_infinity_timestamp_fn()
  and c.name = 'USD-SOFR-FOMC';

do $$
declare
    v_members integer;
    v_foreign integer;
begin
    select count(*) into v_members from usd_family_members;
    select count(*) into v_foreign from usd_family_foreign;
    if v_members <> 8 or v_foreign <> 1 then
        raise exception 'The USD families need eight overnight-index anchors and USD-SOFR-FOMC; found % and %',
            v_members, v_foreign;
    end if;
end;
$$;

insert into ores_refdata_ir_curve_bootstrap_configs_tbl (
    id, tenant_id, version, output_series_id, party_id, name, currency_code, index_tenor,
    curve_family_role, funding_basis_code, discount_curve_config_id,
    foreign_anchor_config_id, index_curve_config_id, interpolation_method,
    day_count_convention, tenor_convention_code, split_tenor_code,
    modified_by, performed_by, change_reason_code, change_commentary
)
select m.id, ores_utility_system_tenant_id_fn(), 0, m.output_series_id,
       ores_iam_account_parties_system_party_id_fn(ores_utility_system_tenant_id_fn()),
       m.name, m.currency_code, m.index_tenor,
       'FUNDING', 'USD', null,
       f.id, m.index_curve_id, m.interpolation_method,
       m.day_count_convention, m.tenor_convention_code, m.split_tenor_code,
       current_user, current_user, 'system.initial_load',
       'Initial population of the USD-collateral curve families'
from usd_family_members m
cross join usd_family_foreign f
where not exists (select 1 from ores_refdata_ir_curve_bootstrap_configs_tbl c
                   where c.tenant_id = ores_utility_system_tenant_id_fn() and c.id = m.id
                     and c.valid_to = ores_utility_infinity_timestamp_fn())
order by m.name
on conflict (tenant_id, id)
where valid_to = ores_utility_infinity_timestamp_fn()
do nothing;

insert into ores_refdata_ir_curve_bootstrap_pillars_tbl (
    id, tenant_id, version, party_id, bootstrap_config_id, sequence_index,
    start_tenor_code, end_tenor_code, curve_role_code, market_series_id,
    modified_by, performed_by, change_reason_code, change_commentary
)
select md5('USD-FAMILY-PILLAR:' || m.id::text || ':' || p.end_tenor_code)::uuid,
       ores_utility_system_tenant_id_fn(), 0,
       ores_iam_account_parties_system_party_id_fn(ores_utility_system_tenant_id_fn()),
       m.id, p.sequence_index, 'SPOT', p.end_tenor_code, 'XCCY_BASIS', m.ladder_series_id,
       current_user, current_user, 'system.initial_load',
       'Initial population of the USD-collateral curve family pillars'
from usd_family_members m
cross join (values (0, '12M'), (1, '2Y'), (2, '3Y'), (3, '5Y'), (4, '7Y'), (5, '10Y'))
    as p(sequence_index, end_tenor_code)
where not exists (select 1 from ores_refdata_ir_curve_bootstrap_pillars_tbl q
                   where q.tenant_id = ores_utility_system_tenant_id_fn()
                     and q.id = md5('USD-FAMILY-PILLAR:' || m.id::text || ':' || p.end_tenor_code)::uuid
                     and q.valid_to = ores_utility_infinity_timestamp_fn())
on conflict (tenant_id, id)
where valid_to = ores_utility_infinity_timestamp_fn()
do nothing;

drop table usd_family_members;
drop table usd_family_foreign;

-- Summary
select 'ir_curve_bootstrap_config (USD)' as entity, curve_family_role, count(*) as count
from ores_refdata_ir_curve_bootstrap_configs_tbl
where valid_to = ores_utility_infinity_timestamp_fn()
  and funding_basis_code = 'USD'
group by curve_family_role
order by curve_family_role;
