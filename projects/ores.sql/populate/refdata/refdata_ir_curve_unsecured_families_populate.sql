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
 * Unsecured Curve Family Population Script
 *
 * Seeds the UNSECURED family of every currency the IBOR seed covers: USD, GBP,
 * EUR, CHF, JPY and HKD. The family is the pre-2008 arrangement, in which an
 * index discounted itself, as
 * [[id:f9945224-7199-47ca-9897-a67c0c4105c4][The funding basis of a curve family]]
 * states. Each member is derived from the IBOR blueprint of the same index in
 * the OIS family, so the two families read the same quotes and differ only in
 * what discounts them.
 *
 * The anchor is the currency's benchmark tenor where the IBOR seed quotes it: 6M
 * for GBP, EUR and CHF, and 3M for HKD. USD swaps referenced 3M and JPY swaps 6M,
 * neither of which the seed quotes, so their anchors are the seeded tenor nearest
 * in length to the benchmark that is no shorter than 3M: 6M for USD and 3M for
 * JPY. The anchor is a FUNDING curve built from its own deposits, FRAs and swaps,
 * which discount themselves; every other tenor of the currency is a PROJECTION
 * that discounts off it.
 *
 * A member is named after its source with the suffix -UNSECURED, and its id,
 * its output series id and its pillar ids are derived from the source's, so a
 * rerun names the same rows and writes none of them again. The output series
 * are written by marketdata_market_series_unsecured_curves_populate.sql.
 */

\echo '--- Unsecured Curve Families ---'

create temporary table unsecured_family_anchors (
    currency_code text primary key,
    anchor_name text not null
);

insert into unsecured_family_anchors (currency_code, anchor_name) values
    ('USD', 'USD-LIBOR-6M'),
    ('GBP', 'GBP-LIBOR-6M'),
    ('EUR', 'EUR-EURIBOR-6M'),
    ('CHF', 'CHF-LIBOR-6M'),
    ('JPY', 'JPY-LIBOR-3M'),
    ('HKD', 'HKD-HIBOR-3M');

create temporary table unsecured_family_members as
select src.id as source_id,
       md5('UNSECURED-CONFIG:' || src.id::text)::uuid as id,
       md5('UNSECURED-OUTPUT:' || src.id::text)::uuid as output_series_id,
       src.name || '-UNSECURED' as name,
       src.currency_code,
       src.index_tenor,
       case when src.name = a.anchor_name then 'FUNDING' else 'PROJECTION' end as role,
       src.interpolation_method,
       src.day_count_convention,
       src.tenor_convention_code,
       src.split_tenor_code
from ores_refdata_ir_curve_bootstrap_configs_tbl src
join unsecured_family_anchors a on a.currency_code = src.currency_code
where src.tenant_id = ores_utility_system_tenant_id_fn()
  and src.valid_to = ores_utility_infinity_timestamp_fn()
  and src.curve_family_role = 'PROJECTION'
  and src.funding_basis_code = 'OIS';

do $$
declare
    v_missing text;
begin
    select string_agg(a.currency_code, ', ')
      into v_missing
      from unsecured_family_anchors a
     where not exists (select 1 from unsecured_family_members m
                        where m.currency_code = a.currency_code and m.role = 'FUNDING');
    if v_missing is not null then
        raise exception 'The IBOR seed holds no anchor blueprint for: %', v_missing;
    end if;
end;
$$;

-- The anchors first, because a projection may name only a FUNDING row that exists.
insert into ores_refdata_ir_curve_bootstrap_configs_tbl (
    id, tenant_id, version, output_series_id, party_id, name, currency_code, index_tenor,
    curve_family_role, funding_basis_code, discount_curve_config_id, interpolation_method,
    day_count_convention, tenor_convention_code, split_tenor_code,
    modified_by, performed_by, change_reason_code, change_commentary
)
select m.id, ores_utility_system_tenant_id_fn(), 0, m.output_series_id,
       ores_iam_account_parties_system_party_id_fn(ores_utility_system_tenant_id_fn()),
       m.name, m.currency_code, m.index_tenor,
       m.role, 'UNSECURED',
       case when m.role = 'PROJECTION' then anchor.id end,
       m.interpolation_method, m.day_count_convention, m.tenor_convention_code,
       m.split_tenor_code,
       current_user, current_user, 'system.initial_load',
       'Initial population of the unsecured curve families'
from unsecured_family_members m
left join unsecured_family_members anchor
  on anchor.currency_code = m.currency_code and anchor.role = 'FUNDING'
where not exists (select 1 from ores_refdata_ir_curve_bootstrap_configs_tbl c
                   where c.tenant_id = ores_utility_system_tenant_id_fn() and c.id = m.id
                     and c.valid_to = ores_utility_infinity_timestamp_fn())
order by case when m.role = 'FUNDING' then 0 else 1 end, m.name
on conflict (tenant_id, id)
where valid_to = ores_utility_infinity_timestamp_fn()
do nothing;

insert into ores_refdata_ir_curve_bootstrap_pillars_tbl (
    id, tenant_id, version, party_id, bootstrap_config_id, sequence_index,
    start_tenor_code, end_tenor_code, curve_role_code, market_series_id,
    modified_by, performed_by, change_reason_code, change_commentary
)
select md5('UNSECURED-PILLAR:' || p.id::text)::uuid, ores_utility_system_tenant_id_fn(), 0,
       ores_iam_account_parties_system_party_id_fn(ores_utility_system_tenant_id_fn()),
       m.id, p.sequence_index, p.start_tenor_code, p.end_tenor_code, p.curve_role_code,
       p.market_series_id,
       current_user, current_user, 'system.initial_load',
       'Initial population of the unsecured curve family pillars'
from unsecured_family_members m
join ores_refdata_ir_curve_bootstrap_pillars_tbl p
  on p.bootstrap_config_id = m.source_id
 and p.tenant_id = ores_utility_system_tenant_id_fn()
 and p.valid_to = ores_utility_infinity_timestamp_fn()
where not exists (select 1 from ores_refdata_ir_curve_bootstrap_pillars_tbl q
                   where q.tenant_id = ores_utility_system_tenant_id_fn()
                     and q.id = md5('UNSECURED-PILLAR:' || p.id::text)::uuid
                     and q.valid_to = ores_utility_infinity_timestamp_fn())
on conflict (tenant_id, id)
where valid_to = ores_utility_infinity_timestamp_fn()
do nothing;

drop table unsecured_family_members;
drop table unsecured_family_anchors;

-- Summary
select 'ir_curve_bootstrap_config (UNSECURED)' as entity, curve_family_role, count(*) as count
from ores_refdata_ir_curve_bootstrap_configs_tbl
where valid_to = ores_utility_infinity_timestamp_fn()
  and funding_basis_code = 'UNSECURED'
group by curve_family_role
order by curve_family_role;
