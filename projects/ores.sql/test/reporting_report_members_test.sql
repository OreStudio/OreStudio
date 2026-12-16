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
 * pgTAP tests for the members of a composite report: the rules the member guard
 * enforces on insert, the refusal to retire a definition a composite names, and
 * the parent and role columns of a report instance.
 */

begin;

select plan(17);

select set_config('app.current_tenant_id', ores_utility_system_tenant_id_fn()::text, true);
select set_config('app.visible_party_ids',
    (select '{' || string_agg(id::text, ',') || '}' from ores_refdata_parties_tbl), true);

insert into ores_reporting_report_types_tbl (
    code, tenant_id, version, name, description, display_order, workflow_type,
    output_kind, member_roles, modified_by, change_reason_code, change_commentary
) values
    ('pgtap_diff', ores_utility_system_tenant_id_fn(), 0, 'pgTAP diff', 'pgTAP fixture',
     90, 'composite_report_workflow', 'comparison', 'baseline,candidate',
     current_user, 'system.test', 'Report members pgTAP fixture'),
    ('pgtap_partition', ores_utility_system_tenant_id_fn(), 0, 'pgTAP partition', 'pgTAP fixture',
     91, 'composite_report_workflow', 'metrics', 'part',
     current_user, 'system.test', 'Report members pgTAP fixture');

insert into ores_reporting_report_definitions_tbl (
    id, tenant_id, version, name, party_id, description, report_type,
    schedule_expression, concurrency_policy, pre_processing, post_processing,
    is_official, modified_by, performed_by, change_reason_code, change_commentary
)
select v.id, ores_utility_system_tenant_id_fn(), 0, v.name, p.id, 'Report members pgTAP fixture',
    v.report_type, '0 0 31 2 *', 'skip', '', '', false,
    current_user, current_user, 'system.test', 'Report members pgTAP fixture'
from (values
    ('00000000-0000-0000-0000-0000000cb001'::uuid, 'RM-BASELINE', 'risk'),
    ('00000000-0000-0000-0000-0000000cb002'::uuid, 'RM-CANDIDATE', 'risk'),
    ('00000000-0000-0000-0000-0000000cb003'::uuid, 'RM-LONE', 'risk'),
    ('00000000-0000-0000-0000-0000000cb004'::uuid, 'RM-DIFF', 'pgtap_diff'),
    ('00000000-0000-0000-0000-0000000cb005'::uuid, 'RM-PART-A', 'pgtap_partition'),
    ('00000000-0000-0000-0000-0000000cb006'::uuid, 'RM-PART-B', 'pgtap_partition')
) as v(id, name, report_type)
cross join ores_refdata_parties_tbl p
where p.tenant_id = ores_utility_system_tenant_id_fn() and p.short_code = 'system_party'
  and p.valid_to = ores_utility_infinity_timestamp_fn();

create or replace function pg_temp.add_member(
    p_composite text, p_member text, p_role text, p_mode text, p_age integer)
returns void as $$
    insert into ores_reporting_report_members_tbl (
        composite_definition_id, tenant_id, member_definition_id, version,
        member_role, mode, maximum_age_seconds,
        modified_by, performed_by, change_reason_code, change_commentary)
    values (('00000000-0000-0000-0000-0000000cb00' || p_composite)::uuid,
        ores_utility_system_tenant_id_fn(),
        ('00000000-0000-0000-0000-0000000cb00' || p_member)::uuid, 0,
        p_role, p_mode, p_age,
        current_user, current_user, 'system.test', 'Report members pgTAP fixture');
$$ language sql;

select lives_ok($$ select pg_temp.add_member('4', '1', 'baseline', 'launch', 0) $$,
    'a diff takes a launched baseline');
select lives_ok($$ select pg_temp.add_member('4', '2', 'candidate', 'latest', 3600) $$,
    'a diff takes a candidate read as the latest run within an hour');

select throws_like($$ select pg_temp.add_member('5', '5', 'part', 'launch', 0) $$,
    '%cannot be a member of itself%',
    'a definition is not its own member');
select throws_like($$ select pg_temp.add_member('1', '2', 'part', 'launch', 0) $$,
    '%RM-BASELINE is of type risk, which combines no members%',
    'a report whose type combines no members takes none');
select throws_like($$ select pg_temp.add_member('4', '3', 'part', 'launch', 0) $$,
    '%whose roles are baseline,candidate; it has no role part%',
    'a role the composite''s type does not state is refused');
select throws_like($$ select pg_temp.add_member('5', '3', 'part', 'sometimes', 0) $$,
    '%mode is launch or latest%',
    'a mode other than launch or latest is refused');
select throws_like($$ select pg_temp.add_member('5', '3', 'part', 'latest', 0) $$,
    '%latest member states a positive maximum age%',
    'a latest member states a maximum age');
select throws_like($$ select pg_temp.add_member('5', '3', 'part', 'launch', 60) $$,
    '%launch member states no maximum age%',
    'a launch member states none');
select throws_like($$ select pg_temp.add_member('5', '4', 'part', 'launch', 0) $$,
    '%RM-DIFF is of type pgtap_diff, whose output is a comparison%',
    'a composite whose output is a comparison is not a member');

select lives_ok($$ select pg_temp.add_member('5', '6', 'part', 'launch', 0) $$,
    'one partition is a part of another');
select throws_like($$ select pg_temp.add_member('6', '5', 'part', 'launch', 0) $$,
    '%a run would start itself (RM-PART-B -> RM-PART-A -> RM-PART-B)%',
    'a member that closes a cycle is refused, and the cycle is named');

set constraints ores_reporting_report_definitions_member_retire_trg immediate;

select throws_like($$
    delete from ores_reporting_report_definitions_tbl
    where tenant_id = ores_utility_system_tenant_id_fn()
      and id = '00000000-0000-0000-0000-0000000cb001'::uuid $$,
    '%RM-BASELINE cannot be retired: it is a member of RM-DIFF%',
    'a definition a composite names cannot be retired');
select lives_ok($$
    delete from ores_reporting_report_definitions_tbl
    where tenant_id = ores_utility_system_tenant_id_fn()
      and id = '00000000-0000-0000-0000-0000000cb003'::uuid $$,
    'a definition no composite names is retired');

select lives_ok($$
    delete from ores_reporting_report_definitions_tbl
    where tenant_id = ores_utility_system_tenant_id_fn()
      and id = '00000000-0000-0000-0000-0000000cb005'::uuid $$,
    'a composite is retired while it names members');
select lives_ok($$
    delete from ores_reporting_report_definitions_tbl
    where tenant_id = ores_utility_system_tenant_id_fn()
      and id = '00000000-0000-0000-0000-0000000cb006'::uuid $$,
    'a retired composite does not hold its members');

select has_column('ores_reporting_report_instances_tbl', 'parent_instance_id',
    'a report instance names its parent composite run');
select has_column('ores_reporting_report_instances_tbl', 'member_role',
    'a report instance names the role it fills in its parent');

select * from finish();

rollback;
