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
 * Report Types Population Script
 *
 * Seeds the report_types lookup for the system tenant. This script is
 * idempotent.
 *
 * A report type names the registered workflow a report of that type runs; a
 * type no workflow can run is not seeded. risk runs report_execution_workflow.
 * diff is a group type: it runs composite_report_workflow over two members, a
 * baseline and a candidate, and its output is a comparison, so no composite
 * takes it as a member. A version of risk that predates the workflow column has
 * it filled in place.
 */

\echo '--- Report Types ---'

do $$
declare
    v_sys_tenant uuid := ores_utility_system_tenant_id_fn();
begin
    update ores_reporting_report_types_tbl
    set workflow_type = 'report_execution_workflow'
    where tenant_id = v_sys_tenant and code = 'risk' and workflow_type is null;

    if not exists (
        select 1 from ores_reporting_report_types_tbl
        where tenant_id = v_sys_tenant and code = 'risk'
          and valid_to = ores_utility_infinity_timestamp_fn()
    ) then
        insert into ores_reporting_report_types_tbl (
            code, tenant_id, version,
            name, description, display_order, workflow_type,
            modified_by, change_reason_code, change_commentary
        ) values (
            'risk', v_sys_tenant, 0,
            'Risk Report',
            'Full ORE risk analytics run: NPV, cashflows, sensitivities, XVA, VaR, and SIMM.',
            1, 'report_execution_workflow',
            current_user, 'system.initial_load', 'Seed report type: risk'
        );
        raise debug 'Created report type: risk';
    else
        raise debug 'Report type already exists: risk';
    end if;

    if not exists (
        select 1 from ores_reporting_report_types_tbl
        where tenant_id = v_sys_tenant and code = 'diff'
          and valid_to = ores_utility_infinity_timestamp_fn()
    ) then
        insert into ores_reporting_report_types_tbl (
            code, tenant_id, version,
            name, description, display_order, workflow_type,
            output_kind, member_roles,
            modified_by, change_reason_code, change_commentary
        ) values (
            'diff', v_sys_tenant, 0,
            'Comparison',
            'Two runs of one report compared at every level: a baseline and a candidate, which differ in one thing such as the engine.',
            2, 'composite_report_workflow',
            'comparison', 'baseline,candidate',
            current_user, 'system.initial_load', 'Seed report type: diff'
        );
        raise debug 'Created report type: diff';
    else
        raise debug 'Report type already exists: diff';
    end if;
end;
$$;

select 'Report Types' as entity, count(*) as count
from ores_reporting_report_types_tbl
where tenant_id = ores_utility_system_tenant_id_fn()
  and valid_to = ores_utility_infinity_timestamp_fn();
