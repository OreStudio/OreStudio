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
 * Reporting Publish-from-DQ Functions
 *
 * SECURITY DEFINER functions called by the reporting service NATS handler for the
 * reporting.v1.<entity>.publish-from-dq subjects. Each function reads DQ artefact
 * tables (system tenant) and writes only to ores_reporting_* tables.
 *
 * All functions use SECURITY DEFINER set search_path = public, pg_temp so they
 * execute with the definer's privileges without needing cross-service DML grants.
 */

-- =============================================================================
-- Report Definitions: reporting.v1.ops.publish_report_definitions_from_dq
-- =============================================================================

/**
 * The platform's app version of an engine version, or null for no version.
 *
 * A catalogue pins a report by the engine's version, because an app version's id
 * belongs to one database. The platform's app versions are the system tenant's;
 * of two builds of one engine version, the newest wrapper is the one pinned. A
 * version the platform does not hold is refused, so a catalogue never publishes
 * a pin no run can resolve. The platform's app versions are seeded when the
 * database is created, before any tenant is provisioned, so a catalogue that pins
 * a version the platform ships always resolves.
 */
create or replace function ores_reporting_pinned_app_version_fn(p_engine_version text)
returns uuid as $$
declare
    v_id uuid;
begin
    if p_engine_version is null or p_engine_version = '' then
        return null;
    end if;
    select av.id into v_id
    from ores_compute_app_versions_tbl av
    where av.tenant_id = ores_utility_system_tenant_id_fn()
      and av.engine_version = p_engine_version
      and av.valid_to = ores_utility_infinity_timestamp_fn()
    order by av.wrapper_version desc
    limit 1;
    if v_id is null then
        raise exception 'No app version of the engine % is held by the platform.', p_engine_version
            using errcode = '23503';
    end if;
    return v_id;
end;
$$ language plpgsql stable security definer set search_path = public, pg_temp;

-- compass:except(entity_writes/sql_writer) expires=2027-05-18 approver=marco reason=predates the check
create or replace function ores_reporting_publish_report_definitions_from_dq_fn(
    p_dataset_id uuid,
    p_target_tenant_id uuid,
    p_mode text default 'upsert',
    p_params jsonb default '{}'::jsonb
)
returns table (
    action text,
    record_count bigint
) as $$
declare
    v_root_party_id uuid;
    v_inserted bigint := 0;
    v_updated bigint := 0;
    v_bound bigint := 0;
    v_rebound bigint := 0;
    v_staged_bindings bigint := 0;
    v_members bigint := 0;
    v_unresolved text;
begin
    perform ores_utility_allow_version_replace_fn();
    -- Resolve root party: explicit param or query tenant's operational root.
    v_root_party_id := coalesce(
        (p_params ->> 'party_id')::uuid,
        (select id from ores_refdata_parties_tbl
         where tenant_id = p_target_tenant_id
           and parent_party_id is null
           and party_category <> 'System'
           and valid_to = ores_utility_infinity_timestamp_fn()
         limit 1)
    );

    if v_root_party_id is null then
        return query select 'skipped_no_party'::text, 0::bigint;
        return;
    end if;

    -- Idempotency: skip if this party already has report definitions, so a
    -- provision that runs again through a migrated dataset adds nothing. The
    -- upsert mode is the exception, because it exists to carry a catalogue's
    -- later statement of a definition onto the rows an earlier publish made.
    if p_mode <> 'upsert' and exists (
        select 1 from ores_reporting_report_definitions_tbl
        where tenant_id = p_target_tenant_id
          and party_id = v_root_party_id
          and valid_to = ores_utility_infinity_timestamp_fn()
    ) then
        return query select 'skipped'::text, 0::bigint;
        return;
    end if;

    -- Bulk insert report definitions filtered by tier and jurisdiction.
    -- p_params may contain:
    --   tiers:       comma-separated tier list (default: all four)
    --   jurisdiction: ISO 3166 alpha-2 for jurisdiction-specific reports
    --   party_id:    optional explicit root party override
    -- A definition published from a DQ dataset executes every phase: the
    -- dataset describes what to report, not how much of the pipeline to run.
    -- The definition carries the cut selection the catalogue states, and states
    -- none where the catalogue states none.
    insert into ores_reporting_report_definitions_tbl (
        tenant_id, id, version, party_id, name,
        description, report_type, schedule_expression, concurrency_policy,
        fsm_state_id, scheduler_job_id,
        pre_processing, prepared_input_key, post_processing, regulatory_book_type,
        cut_kind_code, app_version_id, sensitivity_targets,
        modified_by, performed_by, change_reason_code, change_commentary
    )
    select
        p_target_tenant_id,
        gen_random_uuid(), 0, v_root_party_id, a.name,
        coalesce(a.description, ''), a.report_type, a.schedule_expression, a.concurrency_policy,
        null, null,
        'execute', null, 'execute', a.regulatory_book_type,
        a.cut_kind_code, ores_reporting_pinned_app_version_fn(a.engine_version),
        coalesce(a.sensitivity_targets, ''),
        coalesce(ores_iam_current_service_fn(), current_user), current_user,
        'system.external_data_import', 'Published from DQ dataset'
    from ores_dq_report_definitions_artefact_tbl a
    where a.dataset_id = p_dataset_id
      and a.tier = any(string_to_array(
          coalesce(nullif(p_params->>'tiers', ''), 'common,regulatory,strategic,trading'), ','))
      and (p_params->>'jurisdiction' is null
           or a.applicable_jurisdiction is null
           or a.applicable_jurisdiction = p_params->>'jurisdiction')
      and not exists (
          select 1 from ores_reporting_report_definitions_tbl d
          where d.tenant_id = p_target_tenant_id
            and d.party_id = v_root_party_id
            and d.name = a.name
            and d.valid_to = ores_utility_infinity_timestamp_fn())
    order by a.display_order, a.name;

    get diagnostics v_inserted = row_count;

    -- The catalogue is a statement of what each report is, and a later
    -- catalogue moves that statement: a report that now selects a kind of cut,
    -- a schedule that moved, a text that was rewritten. The upsert writes the
    -- statement onto the definition the party already holds, as a new version
    -- of it, and leaves the identity, the party and the pipeline phases the
    -- party chose alone. A pin is written only where the catalogue states one, so
    -- a report the party pinned by hand keeps its pin through a catalogue that
    -- states none. A report the party does not hold is the insert above,
    -- so the two paths never both make a definition of one name.
    if p_mode = 'upsert' then
        insert into ores_reporting_report_definitions_tbl (
            tenant_id, id, version, party_id, name,
            description, report_type, schedule_expression, concurrency_policy,
            fsm_state_id, scheduler_job_id,
            pre_processing, prepared_input_key, post_processing, is_official,
            regulatory_book_type, cut_kind_code, cut_id, app_version_id, app_id,
            sensitivity_targets,
            modified_by, performed_by, change_reason_code, change_commentary
        )
        select
            p_target_tenant_id,
            d.id, d.version, v_root_party_id, d.name,
            coalesce(a.description, d.description), a.report_type, a.schedule_expression,
            a.concurrency_policy,
            d.fsm_state_id, d.scheduler_job_id,
            d.pre_processing, d.prepared_input_key, d.post_processing, d.is_official,
            a.regulatory_book_type, a.cut_kind_code, d.cut_id,
            coalesce(ores_reporting_pinned_app_version_fn(a.engine_version), d.app_version_id),
            d.app_id,
            coalesce(a.sensitivity_targets, ''),
            coalesce(ores_iam_current_service_fn(), current_user), current_user,
            'system.external_data_import', 'Republished from DQ dataset'
        from ores_dq_report_definitions_artefact_tbl a
        join ores_reporting_report_definitions_tbl d
          on d.tenant_id = p_target_tenant_id
         and d.party_id = v_root_party_id
         and d.name = a.name
         and d.valid_to = ores_utility_infinity_timestamp_fn()
        where a.dataset_id = p_dataset_id
          and a.tier = any(string_to_array(
              coalesce(nullif(p_params->>'tiers', ''), 'common,regulatory,strategic,trading'), ','))
          and (p_params->>'jurisdiction' is null
               or a.applicable_jurisdiction is null
               or a.applicable_jurisdiction = p_params->>'jurisdiction')
          and (d.cut_kind_code is distinct from a.cut_kind_code
               or d.schedule_expression is distinct from a.schedule_expression
               or d.concurrency_policy is distinct from a.concurrency_policy
               or d.regulatory_book_type is distinct from a.regulatory_book_type
               or d.report_type is distinct from a.report_type
               or d.sensitivity_targets is distinct from coalesce(a.sensitivity_targets, '')
               or (a.engine_version is not null
                   and d.app_version_id is distinct from
                       ores_reporting_pinned_app_version_fn(a.engine_version))
               or d.description is distinct from coalesce(a.description, d.description))
        order by a.display_order, a.name;

        get diagnostics v_updated = row_count;
    end if;

    -- The configuration documents each definition binds. A dataset that stages
    -- bindings names the definition and the configuration, and both resolve for
    -- this party, so the documents are published before the definitions.
    -- Conventions have no document of their own: a binding to them means the
    -- conventions the party sees. Their configuration is a header that says so, and
    -- the first binding to one creates it.
    insert into ores_reporting_configurations_tbl (
        tenant_id, id, version, party_id, name, configuration_type_code, owning_component,
        modified_by, performed_by, change_reason_code, change_commentary
    )
    select distinct
        p_target_tenant_id, ores_dq_party_uuid_fn(v_root_party_id,
            md5('conventions:' || b.configuration_name)::uuid),
        0, v_root_party_id, b.configuration_name, b.configuration_type_code, 'ores.refdata',
        coalesce(ores_iam_current_service_fn(), current_user), current_user,
        'system.external_data_import', 'Published from DQ dataset'
    from ores_dq_report_configurations_artefact_tbl b
    where b.dataset_id = p_dataset_id
      and b.configuration_type_code = 'conventions'
      and not exists (
        select 1 from ores_reporting_configurations_tbl c
        where c.tenant_id = p_target_tenant_id and c.party_id = v_root_party_id
          and c.configuration_type_code = b.configuration_type_code
          and c.name = b.configuration_name
          and c.valid_to = ores_utility_infinity_timestamp_fn());

    insert into ores_reporting_report_configurations_tbl (
        tenant_id, id, version, party_id, report_definition_id, configuration_type_code,
        configuration_id, modified_by, performed_by, change_reason_code, change_commentary
    )
    select
        p_target_tenant_id, gen_random_uuid(), 0, v_root_party_id, d.id,
        b.configuration_type_code, c.id,
        coalesce(ores_iam_current_service_fn(), current_user), current_user,
        'system.external_data_import', 'Published from DQ dataset'
    from ores_dq_report_configurations_artefact_tbl b
    join ores_reporting_report_definitions_tbl d
      on d.tenant_id = p_target_tenant_id and d.party_id = v_root_party_id
     and d.name = b.report_name and d.valid_to = ores_utility_infinity_timestamp_fn()
    join ores_reporting_configurations_tbl c
      on c.tenant_id = p_target_tenant_id and c.party_id = v_root_party_id
     and c.configuration_type_code = b.configuration_type_code
     and c.name = b.configuration_name and c.valid_to = ores_utility_infinity_timestamp_fn()
    where b.dataset_id = p_dataset_id
      and not exists (
        select 1 from ores_reporting_report_configurations_tbl r
        where r.tenant_id = p_target_tenant_id
          and r.party_id = v_root_party_id
          and r.report_definition_id = d.id
          and r.configuration_type_code = b.configuration_type_code
          and r.valid_to = ores_utility_infinity_timestamp_fn());

    get diagnostics v_bound = row_count;

    -- A catalogue also moves which document a definition binds: a report that
    -- gains a run settings row of its own, a report that moves to another pricing
    -- engine. The insert above never touches a binding the party already holds, so
    -- a moved binding needs the path below, which writes the staged binding over
    -- the row in place as a new version of it. The identity of the binding stays, so
    -- anything that named it still does.
    if p_mode = 'upsert' then
        perform ores_utility_allow_version_replace_fn();

        insert into ores_reporting_report_configurations_tbl (
            tenant_id, id, version, party_id, report_definition_id, configuration_type_code,
            configuration_id, modified_by, performed_by, change_reason_code, change_commentary
        )
        select
            p_target_tenant_id, r.id, r.version, v_root_party_id, d.id,
            b.configuration_type_code, c.id,
            coalesce(ores_iam_current_service_fn(), current_user), current_user,
            'system.external_data_import', 'Rebound from DQ dataset'
        from ores_dq_report_configurations_artefact_tbl b
        join ores_reporting_report_definitions_tbl d
          on d.tenant_id = p_target_tenant_id and d.party_id = v_root_party_id
         and d.name = b.report_name and d.valid_to = ores_utility_infinity_timestamp_fn()
        join ores_reporting_configurations_tbl c
          on c.tenant_id = p_target_tenant_id and c.party_id = v_root_party_id
         and c.configuration_type_code = b.configuration_type_code
         and c.name = b.configuration_name and c.valid_to = ores_utility_infinity_timestamp_fn()
        join ores_reporting_report_configurations_tbl r
          on r.tenant_id = p_target_tenant_id
         and r.party_id = v_root_party_id
         and r.report_definition_id = d.id
         and r.configuration_type_code = b.configuration_type_code
         and r.valid_to = ores_utility_infinity_timestamp_fn()
        where b.dataset_id = p_dataset_id
          and r.configuration_id is distinct from c.id;

        get diagnostics v_rebound = row_count;
    end if;

    select count(*) into v_staged_bindings
    from ores_dq_report_configurations_artefact_tbl
    where dataset_id = p_dataset_id;

    -- The members of each composite the dataset stages, named by report. A member
    -- whose name does not resolve for this party is refused, so a misspelt member
    -- never publishes a composite short of one. A member the composite already
    -- holds is left as it is, so a publish that runs again adds nothing; a later
    -- catalogue that changes a member's role or mode, or drops it, does not reach
    -- the rows already published. The member guard refuses a member the
    -- composite's type does not take.
    select string_agg(format('%s names %s', a.name, e ->> 'name'), '; ')
    into v_unresolved
    from ores_dq_report_definitions_artefact_tbl a
    cross join lateral jsonb_array_elements(a.members::jsonb) e
    join ores_reporting_report_definitions_tbl c
      on c.tenant_id = p_target_tenant_id and c.party_id = v_root_party_id
     and c.name = a.name and c.valid_to = ores_utility_infinity_timestamp_fn()
    where a.dataset_id = p_dataset_id
      and a.members is not null
      and not exists (
        select 1 from ores_reporting_report_definitions_tbl m
        where m.tenant_id = p_target_tenant_id and m.party_id = v_root_party_id
          and m.name = e ->> 'name' and m.valid_to = ores_utility_infinity_timestamp_fn());

    if v_unresolved is not null then
        raise exception 'A composite names a member the party does not hold: %.', v_unresolved
            using errcode = '23503';
    end if;

    insert into ores_reporting_report_members_tbl (
        tenant_id, composite_definition_id, member_definition_id, version,
        member_role, mode, maximum_age_seconds,
        modified_by, performed_by, change_reason_code, change_commentary
    )
    select
        p_target_tenant_id, c.id, m.id, 0,
        e ->> 'role', coalesce(e ->> 'mode', 'launch'),
        coalesce((e ->> 'maximum_age_seconds')::integer, 0),
        coalesce(ores_iam_current_service_fn(), current_user), current_user,
        'system.external_data_import', 'Published from DQ dataset'
    from ores_dq_report_definitions_artefact_tbl a
    cross join lateral jsonb_array_elements(a.members::jsonb) e
    join ores_reporting_report_definitions_tbl c
      on c.tenant_id = p_target_tenant_id and c.party_id = v_root_party_id
     and c.name = a.name and c.valid_to = ores_utility_infinity_timestamp_fn()
    join ores_reporting_report_definitions_tbl m
      on m.tenant_id = p_target_tenant_id and m.party_id = v_root_party_id
     and m.name = e ->> 'name' and m.valid_to = ores_utility_infinity_timestamp_fn()
    where a.dataset_id = p_dataset_id
      and a.members is not null
      and not exists (
        select 1 from ores_reporting_report_members_tbl r
        where r.tenant_id = p_target_tenant_id
          and r.composite_definition_id = c.id
          and r.member_definition_id = m.id
          and r.valid_to = ores_utility_infinity_timestamp_fn());

    get diagnostics v_members = row_count;

    -- Return summary
    return query
    select 'inserted'::text, v_inserted
    where v_inserted > 0
    union all select 'updated'::text, v_updated
    where v_updated > 0
    union all select 'bound'::text, v_bound
    where v_bound > 0
    union all select 'rebound'::text, v_rebound
    where v_rebound > 0
    union all select 'members'::text, v_members
    where v_members > 0
    union all select 'skipped'::text, v_staged_bindings - v_bound - v_rebound
    where v_staged_bindings - v_bound - v_rebound > 0;
end;
$$ language plpgsql security definer set search_path = public, pg_temp;

-- =============================================================================
-- Risk Report Configs: reporting.v1.ops.publish_risk_report_configs_from_dq
-- =============================================================================

-- Publishes the risk report configurations a dataset stages for the target
-- party, each with its analytics and their parameters. The copy, the re-keying and
-- the reporting configuration each one is registered as are the shared
-- ores_dq_publish_configuration_document_fn. A staged parameter names its parameter,
-- and the analytic type comes from the staged analytic it points at, so the
-- publish resolves the pair to the definition of the target database. A
-- definition binds a configuration by name, as it binds its pricing engines, so
-- this publish needs no definition and many definitions can share one row.
--
-- A staged row may name a scope portfolio. The portfolio is resolved by name for
-- the target party and written as the configuration's portfolio scope. A scope
-- that names a portfolio the party does not hold is refused: the configuration
-- would read no books, and every run of it would fail.
-- compass:except(entity_writes/sql_writer) expires=2027-05-18 approver=marco reason=publishes the risk report configs the dq catalogue defines into the tenant in one idempotent pass, the reporting publish-from-dq pattern beside it
create or replace function ores_reporting_publish_risk_report_configs_from_dq_fn(
    p_dataset_id uuid,
    p_target_tenant_id uuid,
    p_mode text default 'upsert',
    p_params jsonb default '{}'::jsonb
)
returns table (action text, record_count bigint) as $$
declare
    v_party_id uuid;
    v_missing  text;
    v_problems text;
    v_scoped   bigint;
    r          record;
begin
    v_party_id := ores_refdata_publish_target_party_fn(p_target_tenant_id, p_params);
    if v_party_id is null then
        return query select 'skipped_no_party'::text, 0::bigint;
        return;
    end if;

    select string_agg(distinct a.scope_portfolio, ', ') into v_missing
    from ores_dq_risk_report_configs_artefact_tbl a
    where a.dataset_id = p_dataset_id
      and a.scope_portfolio is not null
      and not exists (
          select 1 from ores_refdata_portfolios_tbl pf
          where pf.tenant_id = p_target_tenant_id
            and pf.party_id = v_party_id
            and pf.name = a.scope_portfolio
            and pf.valid_to = ores_utility_infinity_timestamp_fn());
    if v_missing is not null then
        raise exception 'Dataset % scopes risk report configurations to portfolios the party does not hold: %.',
            p_dataset_id, v_missing;
    end if;

    for r in
        select * from ores_dq_publish_configuration_document_fn(
            p_dataset_id, p_target_tenant_id, v_party_id,
            'risk_report_config', 'ores.reporting', 'ores_reporting_',
            array['risk_report_configs', 'configuration_analytics',
                  'configuration_analytic_parameters', 'configuration_market_bindings'],
            array[]::text[],
            jsonb_build_object('configuration_analytic_parameters', jsonb_build_object(
                'ore_parameter_id',
                'select d.id from ores_ore_parameters_tbl d '
                || 'join ores_dq_configuration_analytics_artefact_tbl p '
                || 'on p.dataset_id = a.dataset_id and p.id = a.configuration_analytic_id '
                || 'where d.tenant_id = ores_utility_system_tenant_id_fn() '
                || 'and d.scope = ''analytic'' and d.subtype = p.analytic_type_code '
                || 'and d.name = a.parameter_name '
                || 'and d.valid_to = ores_utility_infinity_timestamp_fn() '
                -- A contract may hold a closed version window beside the live one,
                -- and a generation whose id scheme changed leaves its row behind, so
                -- the row this resolves to is chosen rather than assumed unique.
                || 'order by d.introduced_in desc nulls last, d.valid_from desc '
                || 'limit 1')))
    loop
        action := r.action;
        record_count := r.record_count;
        return next;
    end loop;

    select string_agg(format('%s: %s', x.name, x.problem), '; ' order by x.name)
    into v_problems
    from (
        select c.name,
               ores_reporting_configuration_analytics_problem_fn(
                   p_target_tenant_id, c.configuration_id) as problem
        from ores_reporting_risk_report_configs_tbl c
        where c.tenant_id = p_target_tenant_id
          and c.party_id = v_party_id
          and c.valid_to = ores_utility_infinity_timestamp_fn()
          and c.id in (select ores_dq_party_uuid_fn(v_party_id, a.id)
                       from ores_dq_risk_report_configs_artefact_tbl a
                       where a.dataset_id = p_dataset_id)
    ) x
    where x.problem is not null;
    if v_problems is not null then
        raise exception 'Dataset % stages risk report configurations whose analytics make no run: %.',
            p_dataset_id, v_problems;
    end if;

    insert into ores_reporting_risk_report_config_portfolios_tbl (
        tenant_id, risk_report_config_id, portfolio_id, valid_from, valid_to
    )
    select distinct on (live_id, pf.id)
           p_target_tenant_id, live_id, pf.id,
           clock_timestamp(), ores_utility_infinity_timestamp_fn()
    from (
        select a.scope_portfolio,
               ores_dq_party_uuid_fn(v_party_id, a.id) as live_id
        from ores_dq_risk_report_configs_artefact_tbl a
        where a.dataset_id = p_dataset_id
          and a.scope_portfolio is not null
    ) s
    join ores_refdata_portfolios_tbl pf
      on pf.tenant_id = p_target_tenant_id
     and pf.party_id = v_party_id
     and pf.name = s.scope_portfolio
     and pf.valid_to = ores_utility_infinity_timestamp_fn()
    where exists (
        select 1 from ores_reporting_risk_report_configs_tbl c
        where c.tenant_id = p_target_tenant_id
          and c.id = s.live_id
          and c.valid_to = ores_utility_infinity_timestamp_fn())
      and not exists (
        select 1 from ores_reporting_risk_report_config_portfolios_tbl o
        where o.tenant_id = p_target_tenant_id
          and o.risk_report_config_id = s.live_id
          and o.portfolio_id = pf.id
          and o.valid_to = ores_utility_infinity_timestamp_fn());

    get diagnostics v_scoped = row_count;
    if v_scoped > 0 then
        action := 'scoped';
        record_count := v_scoped;
        return next;
    end if;

    -- A publish writes a configuration once, and a later dataset states what the
    -- configuration became: a report that moved to the live market data, a base
    -- currency that follows the entity, a scope or a text that changed. The
    -- upsert writes that statement as a new version of the configuration the
    -- party holds, so a run reaches the settings the dataset states without the
    -- database being built again. The identity and the analytics are the
    -- document publisher's, and this pass reads them rather than copying them.
    if p_mode = 'upsert' then
        insert into ores_reporting_risk_report_configs_tbl (
            tenant_id, id, version, party_id, name, description, configuration_id,
            base_currency, market_data_type, market_data_date,
            input_path, input_path_market, input_path_portfolio, output_path, log_file,
            portfolio_recurse_into_sub_directories,
            modified_by, performed_by, change_reason_code, change_commentary
        )
        select
            p_target_tenant_id, c.id, c.version, v_party_id, c.name,
            coalesce(a.description, c.description), c.configuration_id,
            coalesce(a.base_currency, c.base_currency), a.market_data_type, a.market_data_date,
            c.input_path, c.input_path_market, c.input_path_portfolio, c.output_path, c.log_file,
            c.portfolio_recurse_into_sub_directories,
            coalesce(ores_iam_current_service_fn(), current_user), current_user,
            'system.external_data_import', 'Republished from DQ dataset'
        from ores_dq_risk_report_configs_artefact_tbl a
        join ores_reporting_risk_report_configs_tbl c
          on c.tenant_id = p_target_tenant_id
         and c.party_id = v_party_id
         and c.id = ores_dq_party_uuid_fn(v_party_id, a.id)
         and c.valid_to = ores_utility_infinity_timestamp_fn()
        where a.dataset_id = p_dataset_id
          and (c.market_data_type is distinct from a.market_data_type
               or c.market_data_date is distinct from a.market_data_date
               or (a.base_currency is not null and c.base_currency is distinct from a.base_currency)
               or (a.description is not null and c.description is distinct from a.description));

        get diagnostics v_scoped = row_count;
        if v_scoped > 0 then
            action := 'updated';
            record_count := v_scoped;
            return next;
        end if;
    end if;
end;
$$ language plpgsql security definer set search_path = public, pg_temp;

comment on function ores_reporting_publish_risk_report_configs_from_dq_fn(uuid, uuid, text, jsonb) is
'Publishes the risk report configurations a dataset stages for the target party,
 each registered as a reporting configuration, with the portfolio scope a staged
 row names. The upsert mode writes a staged statement of the market data a
 configuration reads onto the row the party already holds, as a new version of
 it, because a dataset states that statement for one database and a later
 dataset moves it.';

-- Engine Settings: reporting.v1.ops.publish_engine_settings_from_dq
--
-- Publishes the engine settings a dataset stages for the target party. A
-- document is the central row and the parts it stages, each part a row that
-- names the central row by engine_settings_id. The central row is registered as
-- a reporting configuration of type engine_settings, so a report definition
-- binds it by name. A part that is not staged leaves the engine default for
-- every setting in it.
create or replace function ores_reporting_publish_engine_settings_from_dq_fn(
    p_dataset_id uuid,
    p_target_tenant_id uuid,
    p_mode text default 'upsert',
    p_params jsonb default '{}'::jsonb
)
returns table (action text, record_count bigint) as $$
declare
    v_party_id uuid;
    r          record;
begin
    v_party_id := ores_refdata_publish_target_party_fn(p_target_tenant_id, p_params);
    if v_party_id is null then
        return query select 'skipped_no_party'::text, 0::bigint;
        return;
    end if;

    for r in
        select * from ores_dq_publish_configuration_document_fn(
            p_dataset_id, p_target_tenant_id, v_party_id,
            'engine_settings', 'ores.reporting', 'ores_reporting_',
            array['engine_settings', 'engine_settings_fixings',
                  'engine_settings_building', 'engine_settings_execution'])
    loop
        action := r.action;
        record_count := r.record_count;
        return next;
    end loop;
end;
$$ language plpgsql security definer set search_path = public, pg_temp;

comment on function ores_reporting_publish_engine_settings_from_dq_fn(uuid, uuid, text, jsonb) is
'Publishes the engine settings a dataset stages for the target party, each
 registered as a reporting configuration. A publish only inserts, so the mode
 has no effect.';
