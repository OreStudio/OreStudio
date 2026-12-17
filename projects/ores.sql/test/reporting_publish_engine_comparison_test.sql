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
 * pgTAP tests for an engine comparison published from a dataset.
 *
 * A catalogue pins a report by its engine version and names a composite's members
 * by report. The definitions publish resolves both for the target party:
 * - A pinned report names the platform's app version of that engine
 * - A report with no pin names none
 * - A composite holds the members the catalogue names, with their roles and modes
 * - A repeat publish adds nothing
 * - A pin made by hand survives a catalogue that states none
 * - A pin to an engine the platform does not hold is refused
 * - A member that does not resolve for the party is refused
 *
 * Run with: pg_prove -d <database> test/reporting_publish_engine_comparison_test.sql
 */

begin;

select plan(10);

select set_config('app.current_tenant_id', ores_utility_system_tenant_id_fn()::text, true);
select set_config('app.visible_party_ids',
    (select '{' || string_agg(id::text, ',') || '}' from ores_refdata_parties_tbl), true);

create temp table t_ctx on commit drop as
select (select id from ores_refdata_parties_tbl
        where tenant_id = ores_utility_system_tenant_id_fn() and short_code = 'system_party'
          and valid_to = ores_utility_infinity_timestamp_fn()) as party_id;

do $$
begin
    perform ores_dq_datasets_upsert_fn(ores_utility_system_tenant_id_fn(),
        'test.engine_comparison', 'ACME Corporation', 'Reporting', 'Reference Data', 'NONE',
        'Primary', 'Synthetic', 'Raw', 'OreStudio Code Generation Methodology',
        'Test Engine Comparison', 'An engine comparison staged for a test.',
        'ACMEBANK', 'pgTAP fixture', current_date, 'Internal Use Only', 'report_definitions');
end $$;

create temp table t_dataset on commit drop as
select id from ores_dq_datasets_tbl
where code = 'test.engine_comparison' and valid_to = ores_utility_infinity_timestamp_fn();

insert into ores_dq_report_definitions_artefact_tbl (
    dataset_id, tenant_id, id, version, name, description, report_type, schedule_expression,
    concurrency_policy, display_order, tier, applicable_jurisdiction, engine_version, members)
select d.id, ores_utility_system_tenant_id_fn(), gen_random_uuid(), 1, n.name, 'A report',
    n.report_type, '0 0 31 2 *', 'skip', n.ord, 'trading', null, n.engine_version, n.members
from t_dataset d, (values
    ('EC-CANDIDATE', 'risk', 1, null, null),
    ('EC-BASELINE', 'risk', 2, '1.8.17.0', null),
    ('EC-COMPARISON', 'diff', 3, null,
     '[{"name": "EC-BASELINE", "role": "baseline", "mode": "launch"},
       {"name": "EC-CANDIDATE", "role": "candidate", "mode": "latest",
        "maximum_age_seconds": 3600}]')
) n(name, report_type, ord, engine_version, members);

create or replace function pg_temp.publish()
returns table (action text, record_count bigint) as $$
    select * from ores_reporting_publish_report_definitions_from_dq_fn(
        (select id from t_dataset), ores_utility_system_tenant_id_fn(), 'upsert',
        jsonb_build_object('party_id', (select party_id::text from t_ctx)));
$$ language sql;

create temp view t_published as
select d.name, av.engine_version
from ores_reporting_report_definitions_tbl d
left join ores_compute_app_versions_tbl av on av.id = d.app_version_id
 and av.valid_to = ores_utility_infinity_timestamp_fn()
where d.tenant_id = ores_utility_system_tenant_id_fn() and d.name like 'EC-%'
  and d.valid_to = ores_utility_infinity_timestamp_fn();

select results_eq(
    $$select action, record_count from pg_temp.publish() order by action$$,
    $$values ('inserted'::text, 3::bigint), ('members'::text, 2::bigint)$$,
    'three definitions and two members are published');

select is((select engine_version from t_published where name = 'EC-BASELINE'), '1.8.17.0',
    'the pinned report names the platform''s app version of its engine');

select is((select engine_version from t_published where name = 'EC-CANDIDATE'), null,
    'a report with no pin names no app version');

select results_eq(
    $$select m.name, r.member_role, r.mode, r.maximum_age_seconds
      from ores_reporting_report_members_tbl r
      join ores_reporting_report_definitions_tbl c on c.id = r.composite_definition_id
       and c.valid_to = ores_utility_infinity_timestamp_fn()
      join ores_reporting_report_definitions_tbl m on m.id = r.member_definition_id
       and m.valid_to = ores_utility_infinity_timestamp_fn()
      where c.name = 'EC-COMPARISON' and r.valid_to = ores_utility_infinity_timestamp_fn()
      order by r.member_role$$,
    $$values ('EC-BASELINE'::text, 'baseline'::text, 'launch'::text, 0),
             ('EC-CANDIDATE'::text, 'candidate'::text, 'latest'::text, 3600)$$,
    'the composite holds the members the catalogue names, with their roles and modes');

select is_empty($$select * from pg_temp.publish()$$, 'a repeat publish adds nothing');

update ores_reporting_report_definitions_tbl
set app_version_id = ores_reporting_pinned_app_version_fn('1.8.18.0')
where tenant_id = ores_utility_system_tenant_id_fn() and name = 'EC-CANDIDATE'
  and valid_to = ores_utility_infinity_timestamp_fn();

update ores_dq_report_definitions_artefact_tbl set description = 'A report, restated'
where dataset_id = (select id from t_dataset) and name = 'EC-CANDIDATE';

select results_eq(
    $$select action, record_count from pg_temp.publish()$$,
    $$values ('updated'::text, 1::bigint)$$,
    'a restated report is republished');

select is((select engine_version from t_published where name = 'EC-CANDIDATE'), '1.8.18.0',
    'a pin made by hand survives a catalogue that states none');

select is(ores_reporting_pinned_app_version_fn(''), null, 'an empty pin is no pin');

select throws_like($$select ores_reporting_pinned_app_version_fn('0.0.0.0')$$,
    '%No app version of the engine 0.0.0.0%',
    'a pin to an engine the platform does not hold is refused');

update ores_dq_report_definitions_artefact_tbl
set members = '[{"name": "EC-NO-SUCH-REPORT", "role": "baseline", "mode": "launch"}]'
where dataset_id = (select id from t_dataset) and name = 'EC-COMPARISON';

select throws_like($$select * from pg_temp.publish()$$,
    '%EC-COMPARISON names EC-NO-SUCH-REPORT%',
    'a member that does not resolve for the party is refused');

select * from finish();
rollback;
