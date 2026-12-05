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
 * Dataset Bundle Discovery Functions
 *
 * Read-only list and preview functions over the bundles and their members.
 * No table holds a publication history: a bundle is a run and not a
 * transaction, so a run leaves no audit row and the record of what it wrote is
 * the provenance on each published row. Actual publication is handled by the
 * workflow engine: the dq service dispatches each dataset to its target_subject
 * NATS endpoint, and each target service handles publish-from-dq in its own SQL
 * tree.
 *
 * Usage:
 *   -- List available bundles
 *   SELECT * FROM ores_dq_bundles_list_fn();
 *
 *   -- Preview what will be published
 *   SELECT * FROM ores_dq_bundle_preview_fn('base');
 */

-- =============================================================================
-- Discovery Functions
-- =============================================================================

/** The row type the roster returns, which a replace cannot change in place. */
drop function if exists ores_dq_bundles_list_fn();

/**
 * Lists all available dataset bundles with their level and member counts.
 *
 * The level is what decides which tenant holds the rows a publish writes, so a
 * caller that shows a bundle without its level is showing half the answer.
 */
create or replace function ores_dq_bundles_list_fn()
returns table (
    bundle_code text,
    bundle_name text,
    description text,
    level text,
    dataset_count bigint,
    caller_may_publish boolean
) as $$
begin
    return query
    select
        b.code,
        b.name,
        b.description,
        b.level,
        count(m.dataset_code)::bigint,
        -- The level admits the caller or it does not, and that is a fact about
        -- the two of them, not a question to ask the publish and wait for the
        -- answer: a tenant publishes its own bundles, and a platform or world
        -- bundle is the system tenant's because it writes there once.
        coalesce(
            b.level = 'tenant'
            or (b.level in ('platform', 'world')
                and ores_iam_current_tenant_id_fn() = ores_utility_system_tenant_id_fn()),
            false)::boolean
    from ores_dq_dataset_bundles_tbl b
    left join ores_dq_dataset_bundle_members_tbl m
        on m.bundle_code = b.code
        and m.valid_to = ores_utility_infinity_timestamp_fn()
    where b.valid_to = ores_utility_infinity_timestamp_fn()
    group by b.code, b.name, b.description, b.level
    order by b.code;
end;
$$ language plpgsql;

/**
 * Lists datasets in a bundle with their publication readiness status.
 */
drop function if exists ores_dq_bundle_datasets_list_fn(text);

/**
 * Lists datasets in a bundle with their publication readiness status.
 *
 * The staged count is the number of rows the member's own artefact table holds
 * for that dataset, which is what a person means by "is there anything to
 * publish?". It costs one count per member, so it is taken for the bundle a
 * caller names and never for the whole roster.
 */
create or replace function ores_dq_bundle_datasets_list_fn(p_bundle_code text)
returns table (
    display_order integer,
    dataset_id uuid,
    dataset_code text,
    dataset_name text,
    artefact_type text,
    artefact_table text,
    target_subject text,
    has_dataset boolean,
    has_artefact_type boolean,
    is_publishable boolean,
    optional boolean,
    staged_count bigint,
    has_run boolean,
    last_published_at text,
    last_published_by text,
    last_outcome text,
    last_inserted bigint,
    last_updated bigint,
    last_skipped bigint,
    last_deleted bigint,
    last_instance_id text
) as $$
declare
    v_member record;
    v_last record;
    v_staged bigint;
    v_table text;
    v_rows bigint;
begin
    for v_member in
        select
            m.display_order,
            d.id as dataset_id,
            m.dataset_code,
            d.name as dataset_name,
            d.artefact_type as artefact_type,
            at.artefact_table,
            at.target_subject as target_subject,
            (d.id is not null)::boolean as has_dataset,
            (d.id is not null and at.code is not null)::boolean as has_artefact_type,
            -- The same three facts the roster states, so one definition of ready
            -- answers the publish path and the screen that names the reason.
            (d.id is not null and at.code is not null and
             at.target_subject is not null)::boolean as is_publishable,
            m.optional
        from ores_dq_dataset_bundle_members_tbl m
        left join ores_dq_datasets_tbl d
            on d.code = m.dataset_code
            and d.valid_to = ores_utility_infinity_timestamp_fn()
        left join ores_dq_artefact_types_tbl at
            on at.code = d.artefact_type
        where m.bundle_code = p_bundle_code
          and m.valid_to = ores_utility_infinity_timestamp_fn()
        order by m.display_order
    loop
        v_staged := 0;
        -- An artefact type names the table or tables a dataset stages into, and
        -- names them without the product prefix the create scripts give every
        -- table. A family such as the scripts states several, comma separated,
        -- so the count sums them: a row is staged if it is in any of them.
        if v_member.dataset_id is not null and v_member.artefact_table is not null then
            foreach v_table in array string_to_array(v_member.artefact_table, ',') loop
                v_table := btrim(v_table);
                continue when v_table = '';
                execute format('select count(*) from %I where dataset_id = $1',
                               case when v_table like 'ores\_%'
                                    then v_table
                                    else 'ores_' || v_table end)
                    into v_rows
                    using v_member.dataset_id;
                v_staged := v_staged + v_rows;
            end loop;
        end if;

        display_order := v_member.display_order;
        dataset_id := v_member.dataset_id;
        dataset_code := v_member.dataset_code;
        dataset_name := v_member.dataset_name;
        artefact_type := v_member.artefact_type;
        artefact_table := v_member.artefact_table;
        target_subject := v_member.target_subject;
        has_dataset := v_member.has_dataset;
        has_artefact_type := v_member.has_artefact_type;
        is_publishable := v_member.is_publishable;
        optional := v_member.optional;
        staged_count := v_staged;

        -- The last run the caller's tenant recorded for this dataset, and nothing
        -- older: a member shows what its newest run wrote, which is the answer to
        -- "is this published?" and not to "what does the target table hold?". The
        -- log is the only place a run is stated, and it names the whole run now
        -- through the instance, so a receipt reads the same rows by instance.
        select p.published_at,
               p.published_by,
               p.outcome,
               p.records_inserted,
               p.records_updated,
               p.records_skipped,
               p.records_deleted,
               p.instance_id
          into v_last
          from ores_dq_dataset_publications_tbl p
         where p.dataset_code = v_member.dataset_code
           and p.tenant_id = ores_iam_current_tenant_id_fn()
         order by p.published_at desc, p.id desc
         limit 1;

        has_run := found;
        last_published_at := null;
        last_published_by := null;
        last_outcome := null;
        last_inserted := 0;
        last_updated := 0;
        last_skipped := 0;
        last_deleted := 0;
        last_instance_id := null;
        if has_run then
            last_published_at := to_char(v_last.published_at at time zone 'UTC',
                                         'YYYY-MM-DD"T"HH24:MI:SS.US"Z"');
            last_published_by := coalesce(v_last.published_by, '');
            last_outcome := coalesce(v_last.outcome, '');
            last_inserted := coalesce(v_last.records_inserted, 0);
            last_updated := coalesce(v_last.records_updated, 0);
            last_skipped := coalesce(v_last.records_skipped, 0);
            last_deleted := coalesce(v_last.records_deleted, 0);
            last_instance_id := coalesce(v_last.instance_id::text, '');
        end if;
        return next;
    end loop;
end;
$$ language plpgsql;

/**
 * Preview what would be published for a bundle.
 * Returns summary statistics without actually publishing.
 */
create or replace function ores_dq_bundle_preview_fn(p_bundle_code text)
returns table (
    metric text,
    value bigint
) as $$
begin
    -- Check bundle exists
    if not exists (
        select 1 from ores_dq_dataset_bundles_tbl
        where code = p_bundle_code
        and valid_to = ores_utility_infinity_timestamp_fn()
    ) then
        raise exception 'Bundle not found: %', p_bundle_code;
    end if;

    -- Use CTE to compute all counts in a single pass
    return query
    with bundle_members as (
        select
            m.dataset_code,
            d.id as dataset_id,
            d.artefact_type,
            at.target_subject
        from ores_dq_dataset_bundle_members_tbl m
        left join ores_dq_datasets_tbl d
            on d.code = m.dataset_code
            and d.valid_to = ores_utility_infinity_timestamp_fn()
        left join ores_dq_artefact_types_tbl at
            on at.code = d.artefact_type
        where m.bundle_code = p_bundle_code
          and m.valid_to = ores_utility_infinity_timestamp_fn()
    )
    select 'total_datasets'::text, count(*)::bigint from bundle_members
    union all
    select 'publishable_datasets', count(*)::bigint from bundle_members
        where dataset_id is not null and target_subject is not null
    union all
    select 'missing_datasets', count(*)::bigint from bundle_members
        where dataset_id is null
    union all
    select 'no_target_subject', count(*)::bigint from bundle_members
        where dataset_id is not null and (target_subject is null or artefact_type = 'none');
end;
$$ language plpgsql;

/**
 * Records one publication run.
 *
 * The run log is written by every target service, and none of them holds a grant
 * on the DQ tables it would need to read the dataset's code, its target table or
 * the person who asked. This function reads them once and appends the row, so the
 * caller passes what only it knows: the instance it ran under, what the run wrote
 * and what it said. The instance is recorded, not only read for the publisher: it
 * is what makes one run's rows answerable as one run.
 *
 * A run is recorded whatever its outcome, because a log of the successes alone
 * answers "when was this last published?" with an older run that did write
 * something.
 */
-- compass:except(entity_writes/sql_writer) expires=2027-11-27 approver=marco reason=the run log is appended by the step that publishes a dataset, and the generated repository would need a grant on tables the target service cannot read
create or replace function ores_dq_record_publication_fn(
    p_dataset_id uuid,
    p_instance_id uuid,
    p_mode text,
    p_inserted bigint,
    p_updated bigint,
    p_skipped bigint,
    p_deleted bigint,
    p_outcome text,
    p_messages jsonb
) returns void as $$
declare
    v_code text;
    v_target_table text;
    v_published_by text;
begin
    select d.code, coalesce(at.target_table, '')
      into v_code, v_target_table
      from ores_dq_datasets_tbl d
      left join ores_dq_artefact_types_tbl at on at.code = d.artefact_type
     where d.id = p_dataset_id
       and d.valid_to = ores_utility_infinity_timestamp_fn();

    -- A dataset with no target table cannot publish, so a run that reached the
    -- log has one. An empty one here means the store changed under the run.
    if v_code is null or v_target_table = '' then
        return;
    end if;

    select coalesce(created_by, '')
      into v_published_by
      from ores_workflow_workflow_instances_tbl
     where id = p_instance_id;
    if v_published_by is null or v_published_by = '' then
        v_published_by := 'unknown';
    end if;

    insert into ores_dq_dataset_publications_tbl (
        tenant_id, dataset_id, dataset_code, instance_id, mode, target_table,
        records_inserted, records_updated, records_skipped, records_deleted,
        published_by, outcome, messages)
    values (
        ores_iam_current_tenant_id_fn(), p_dataset_id, v_code, p_instance_id, p_mode,
        v_target_table, p_inserted, p_updated, p_skipped, p_deleted,
        v_published_by, p_outcome, p_messages);
end;
$$ language plpgsql security definer set search_path = public, pg_temp;

revoke execute on function ores_dq_record_publication_fn(
    uuid, uuid, text, bigint, bigint, bigint, bigint, text, jsonb) from public;

-- The step that publishes a dataset runs in the target's service, so every
-- service role records through this function. It takes the tenant from the
-- session and states only the run, so the grant opens no read across a tenant.
grant execute on function ores_dq_record_publication_fn(
    uuid, uuid, text, bigint, bigint, bigint, bigint, text, jsonb)
    to :iam_service_user,
       :refdata_service_user,
       :dq_service_user,
       :variability_service_user,
       :assets_service_user,
       :scheduler_service_user,
       :reporting_service_user,
       :telemetry_service_user,
       :trading_service_user,
       :compute_service_user,
       :synthetic_service_user,
       :workflow_service_user,
       :ore_service_user,
       :marketdata_service_user,
       :analytics_service_user,
       :storage_service_user,
       :inbox_service_user,
       :test_dml_user,
       :test_ddl_user;

/**
 * The dataset a code names, and the artefact tables its family stages into.
 *
 * A dataset names one artefact type, and the type names a table or a family of
 * them, so this is the one place that answers which tables hold a dataset's rows.
 * Nothing is raised: a code no dataset answers returns no row, because a listing
 * of an unknown dataset is empty rather than wrong.
 *
 * The caller's own dataset row wins when a code is stated in more than one
 * tenant: a tenant that holds a copy reads its copy, and everyone else reads the
 * shared one in the system tenant. The read is invoker-rights, so the datasets
 * read policy admits exactly those two rows.
 */
create or replace function ores_dq_dataset_stage_fn(p_dataset_code text)
returns table (dataset_id uuid, artefact_table text) as $$
begin
    return query
    select d.id, at.artefact_table
      from ores_dq_datasets_tbl d
      join ores_dq_artefact_types_tbl at on at.code = d.artefact_type
     where d.code = p_dataset_code
       and d.valid_to = ores_utility_infinity_timestamp_fn()
     order by (d.tenant_id = ores_iam_current_tenant_id_fn()) desc
     limit 1;
end;
$$ language plpgsql set search_path = public, pg_temp;

/**
 * One table of one dataset's family, named by the caller.
 *
 * The caller names a table it was shown, so this refuses any table the dataset's
 * own artefact type does not name, and any dataset no type answers. The answer
 * carries the dataset's id and the caller's table name, which the family check
 * has just proved to be the store's own spelling: that is the only name a later
 * statement may interpolate.
 */
create or replace function ores_dq_dataset_table_fn(
    p_dataset_code text,
    p_table_name text
) returns table (dataset_id uuid, table_name text) as $$
declare
    v_artefact_table text;
    v_dataset_id uuid;
    v_allowed boolean := false;
    v_table text;
begin
    select s.dataset_id, s.artefact_table into v_dataset_id, v_artefact_table
      from ores_dq_dataset_stage_fn(p_dataset_code) s;

    if v_artefact_table is null then
        raise exception 'No dataset called % is readable here', coalesce(p_dataset_code, '');
    end if;

    foreach v_table in array string_to_array(v_artefact_table, ',') loop
        v_table := btrim(v_table);
        if v_table not like 'ores\_%' then
            v_table := 'ores_' || v_table;
        end if;
        if v_table = p_table_name then
            v_allowed := true;
            exit;
        end if;
    end loop;

    if not v_allowed then
        raise exception 'This dataset stages into no table called %', coalesce(p_table_name, '');
    end if;

    return query select v_dataset_id, p_table_name;
end;
$$ language plpgsql set search_path = public, pg_temp;

/**
 * Lists the tables one dataset stages into, with each table's own columns and
 * the rows it holds for the dataset.
 *
 * A dataset names one artefact type and the type names a table or a family of
 * them, so the dataset itself does not say which tables hold its rows. The count
 * is per table and not the sum the roster states: a family's sum answers "how
 * much is staged" and never "which table is empty".
 */
create or replace function ores_dq_dataset_tables_fn(p_dataset_code text)
returns table (
    table_name text,
    display_order integer,
    columns text,
    staged_count bigint
) as $$
declare
    v_artefact_table text;
    v_dataset_id uuid;
    v_table text;
    v_rows bigint;
    v_columns text;
    v_n integer := 0;
begin
    select s.dataset_id, s.artefact_table into v_dataset_id, v_artefact_table
      from ores_dq_dataset_stage_fn(p_dataset_code) s;

    if v_artefact_table is null then
        return;
    end if;

    foreach v_table in array string_to_array(v_artefact_table, ',') loop
        v_table := btrim(v_table);
        continue when v_table = '';
        if v_table not like 'ores\_%' then
            v_table := 'ores_' || v_table;
        end if;

        v_n := v_n + 1;
        v_rows := 0;
        -- A staged row belongs to the tenant that published it, and a shared row
        -- to the system tenant. Both are readable; another tenant's copy is not.
        execute format(
            'select count(*) from %I where dataset_id = $1'
            '  and tenant_id in (ores_iam_current_tenant_id_fn(),'
            '                    ores_utility_system_tenant_id_fn())', v_table)
            into v_rows using v_dataset_id;

        select string_agg(c.column_name, ', ' order by c.ordinal_position)
          into v_columns
          from information_schema.columns c
         where c.table_schema = 'public' and c.table_name = v_table
           and c.column_name not in ('dataset_id', 'tenant_id', 'row_id', 'version',
                                     'change_reason_code', 'change_commentary',
                                     'modified_by', 'recorded_at');

        table_name := v_table;
        display_order := v_n;
        columns := coalesce(v_columns, '');
        staged_count := v_rows;
        return next;
    end loop;
end;
$$ language plpgsql set search_path = public, pg_temp;

/**
 * One page of the rows a dataset stages into one of its own tables.
 *
 * The columns come with the rows, because every artefact family carries its own
 * and no screen knows them. The table is checked against the dataset's own
 * artefact type rather than trusted: the caller names a table it was shown, and
 * this function refuses any other.
 *
 * A dataset that names no table, or a table the dataset does not stage into, is
 * refused with an exception rather than an error object: the answer is either a
 * page or a refusal, and a caller that has to inspect the answer to learn which
 * one it got is a caller that will get it wrong.
 *
 * A column states the kind of value it holds, and an image column holds an
 * image's code rather than the uuid the artefact table stores. The join to the
 * image costs what the page costs because it is per row of one page, and it
 * turns a reference a screen would have to resolve into the one thing a screen
 * can draw with: the code its route takes. Only a column called image_id is
 * treated this way, because the name is the only statement the store makes about
 * what a reference points at.
 */
create or replace function ores_dq_dataset_rows_fn(
    p_dataset_code text,
    p_table_name text,
    p_limit integer default 15,
    p_offset integer default 0
) returns jsonb as $$
declare
    v_dataset_id uuid;
    v_has_image boolean := false;
    v_row_expression text;
    v_row_select text;
    v_row_source text;
    v_columns jsonb;
    v_rows jsonb;
    v_total bigint;
begin
    select h.dataset_id into v_dataset_id
      from ores_dq_dataset_table_fn(p_dataset_code, p_table_name) h;

    select coalesce(jsonb_agg(jsonb_build_object(
               'name', c.column_name,
               'type', c.data_type,
               'kind', case when c.column_name = 'image_id' then 'image' else 'text' end)
             order by c.ordinal_position), '[]'::jsonb)
      into v_columns
      from information_schema.columns c
     where c.table_schema = 'public' and c.table_name = p_table_name
       and c.column_name not in ('dataset_id', 'tenant_id', 'row_id', 'version',
                                 'change_reason_code', 'change_commentary',
                                 'modified_by', 'recorded_at');

    select exists (
        select 1 from information_schema.columns c
         where c.table_schema = 'public' and c.table_name = p_table_name
           and c.column_name = 'image_id')
      into v_has_image;

    execute format(
        'select count(*) from %I where dataset_id = $1'
        '  and tenant_id in (ores_iam_current_tenant_id_fn(),'
        '                    ores_utility_system_tenant_id_fn())', p_table_name)
        into v_total using v_dataset_id;

    -- The columns every family shares are dropped from the rows, and so is the
    -- provenance a correction stamps: they say which dataset, tenant and version
    -- wrote a row and who changed it last, and the page read answers values. A
    -- row keeps its row_id, which is the only name a caller may give back to read
    -- or correct that row.
    --
    -- row_id is the order because it is the row's identity and never changes.
    -- ctid is a physical address, so a correction moves a row to another page and
    -- a reader paging through can repeat one row and skip another.
    if v_has_image then
        v_row_expression :=
            'jsonb_set(to_jsonb(t) - ''dataset_id'' - ''tenant_id'' - ''version'''
            ' - ''change_reason_code'' - ''change_commentary'' - ''modified_by'''
            ' - ''recorded_at'' - ''ores_dq_image_code'', '
            '          ''{image_id}'', coalesce(to_jsonb(t.ores_dq_image_code), ''null''::jsonb))';
        -- The alias is prefixed so it cannot collide with a column an artefact
        -- family of its own might carry: the join's answer is read by name and
        -- dropped by name, and a family column of the same name would be dropped
        -- with it.
        v_row_select := 'r.*, i.code as ores_dq_image_code';
        v_row_source := format(
            'from %I r left join ores_assets_images_tbl i'
            '  on i.id = r.image_id'
            ' and i.valid_to = ores_utility_infinity_timestamp_fn()', p_table_name);
    else
        v_row_expression :=
            'to_jsonb(t) - ''dataset_id'' - ''tenant_id'' - ''version'''
            ' - ''change_reason_code'' - ''change_commentary'' - ''modified_by'''
            ' - ''recorded_at''';
        v_row_select := 'r.*';
        v_row_source := format('from %I r', p_table_name);
    end if;

    execute format(
        'select coalesce(jsonb_agg(%s), ''[]''::jsonb) '
        'from ('
        '  select %s %s where r.dataset_id = $1'
        '    and r.tenant_id in (ores_iam_current_tenant_id_fn(),'
        '                        ores_utility_system_tenant_id_fn())'
        '  order by r.row_id limit $2 offset $3'
        ') t', v_row_expression, v_row_select, v_row_source)
        into v_rows using v_dataset_id, greatest(1, least(coalesce(p_limit, 15), 1000)),
                           greatest(0, coalesce(p_offset, 0));

    return jsonb_build_object('columns', v_columns, 'rows', v_rows, 'total', v_total);
end;
$$ language plpgsql set search_path = public, pg_temp;

/**
 * One row of one of a dataset's tables, by the identity the store gave it.
 *
 * The columns come with the row for the same reason they come with a page: no
 * screen knows a family's shape, and a record page draws what it is given. The
 * row is answered whole --- its values, its version, and the provenance its last
 * correction stamped --- because a person about to correct it has to see who
 * changed it last and why.
 *
 * A dataset that stages no such table, and an identity no row answers, are both
 * refused with an exception. The identity is the row_id a page read hands out,
 * and the artefact table's primary key keeps that unique, so no identity can
 * name more than one row.
 */
create or replace function ores_dq_dataset_row_fn(
    p_dataset_code text,
    p_table_name text,
    p_row_id uuid
) returns jsonb as $$
declare
    v_dataset_id uuid;
    v_table text;
    v_has_image boolean := false;
    v_row_expression text;
    v_row_select text;
    v_row_source text;
    v_columns jsonb;
    v_row jsonb;
begin
    select h.dataset_id, h.table_name into v_dataset_id, v_table
      from ores_dq_dataset_table_fn(p_dataset_code, p_table_name) h;

    select coalesce(jsonb_agg(jsonb_build_object(
               'name', c.column_name,
               'type', c.data_type,
               'kind', case when c.column_name = 'image_id' then 'image' else 'text' end)
             order by c.ordinal_position), '[]'::jsonb)
      into v_columns
      from information_schema.columns c
     where c.table_schema = 'public' and c.table_name = v_table
       and c.column_name not in ('dataset_id', 'tenant_id', 'row_id', 'version',
                                 'change_reason_code', 'change_commentary',
                                 'modified_by', 'recorded_at');

    select exists (
        select 1 from information_schema.columns c
         where c.table_schema = 'public' and c.table_name = v_table
           and c.column_name = 'image_id')
      into v_has_image;

    -- The record keeps what a page drops: its version and its provenance are the
    -- point of reading one row, and a reader who cannot see them cannot tell a
    -- seeded row from a corrected one.
    if v_has_image then
        v_row_expression :=
            'jsonb_set(to_jsonb(t) - ''dataset_id'' - ''tenant_id'''
            ' - ''ores_dq_image_code'', '
            '          ''{image_id}'', coalesce(to_jsonb(t.ores_dq_image_code), ''null''::jsonb))';
        v_row_select := 'r.*, i.code as ores_dq_image_code';
        v_row_source := format(
            'from %I r left join ores_assets_images_tbl i'
            '  on i.id = r.image_id'
            ' and i.valid_to = ores_utility_infinity_timestamp_fn()', v_table);
    else
        v_row_expression := 'to_jsonb(t) - ''dataset_id'' - ''tenant_id''';
        v_row_select := 'r.*';
        v_row_source := format('from %I r', v_table);
    end if;

    execute format(
        'select %s from ('
        '  select %s %s where r.dataset_id = $1 and r.row_id = $2'
        '    and r.tenant_id in (ores_iam_current_tenant_id_fn(),'
        '                        ores_utility_system_tenant_id_fn())'
        '  limit 1'
        ') t', v_row_expression, v_row_select, v_row_source)
        into v_row using v_dataset_id, p_row_id;

    if v_row is null then
        raise exception 'This dataset stages no row called %', coalesce(p_row_id::text, '');
    end if;

    return jsonb_build_object('columns', v_columns, 'row', v_row);
end;
$$ language plpgsql set search_path = public, pg_temp;

/**
 * Corrects one staged row, and stamps who changed it, when, and why.
 *
 * The identity is the row_id a page read hands out. What the store owns is not a
 * person's to state, so a body that names =dataset_id=, =tenant_id=, =row_id=,
 * =version= or the provenance is refused rather than ignored: a body that could
 * move a row to another dataset or tenant would rewrite another row's provenance.
 *
 * A row in the system tenant is shared, and this session answers it as another
 * tenant's: a tenant that could correct a shared row would change what every
 * other tenant publishes, which is the same hazard the publish gate refuses.
 *
 * The body is judged first and the row second, so a caller who names a column
 * the store owns reads that refusal, not that the row is out of reach.
 *
 * A correction made here lasts until the next seed. The seeder rewrites these
 * tables from files, and nothing reconciles the two, so the change reason and
 * the commentary are what tells a person whether the file needs correcting too.
 * The version is bumped only where the family keeps one.
 */
create or replace function ores_dq_dataset_row_update_fn(
    p_dataset_code text,
    p_table_name text,
    p_row_id uuid,
    p_changes jsonb,
    p_change_reason_code text default null,
    p_change_commentary text default null
) returns jsonb as $$
declare
    v_dataset_id uuid;
    v_table text;
    v_shared_columns constant text[] := array[
        'dataset_id', 'tenant_id', 'row_id', 'version',
        'change_reason_code', 'change_commentary', 'modified_by', 'recorded_at'];
    v_row_tenant uuid;
    v_key text;
    v_value jsonb;
    v_image_id uuid;
    v_type text;
    v_set text[] := array[]::text[];
    v_has_version boolean := false;
    v_applies_to_amend boolean;
    v_requires_commentary boolean;
    v_changed integer := 0;
begin
    select h.dataset_id, h.table_name into v_dataset_id, v_table
      from ores_dq_dataset_table_fn(p_dataset_code, p_table_name) h;

    if coalesce(p_changes, '{}'::jsonb) = '{}'::jsonb then
        raise exception 'A correction must name the column it changes';
    end if;

    if coalesce(btrim(p_change_reason_code), '') = ''
       and coalesce(btrim(p_change_commentary), '') = '' then
        raise exception 'A correction must state why it was made';
    end if;

    if coalesce(btrim(p_change_reason_code), '') <> '' then
        select cr.applies_to_amend, cr.requires_commentary
          into v_applies_to_amend, v_requires_commentary
          from ores_dq_change_reasons_tbl cr
         where cr.code = p_change_reason_code
           and cr.tenant_id in (ores_iam_current_tenant_id_fn(),
                                ores_utility_system_tenant_id_fn())
           and cr.valid_to = ores_utility_infinity_timestamp_fn()
         limit 1;

        if v_applies_to_amend is null then
            raise exception 'No change reason called % is available here',
                p_change_reason_code;
        end if;
        if not v_applies_to_amend then
            raise exception 'The change reason % does not apply to an amendment',
                p_change_reason_code;
        end if;
        if v_requires_commentary
           and coalesce(btrim(p_change_commentary), '') = '' then
            raise exception 'The change reason % requires a commentary',
                p_change_reason_code;
        end if;
    end if;

    for v_key, v_value in select * from jsonb_each(coalesce(p_changes, '{}'::jsonb)) loop
        if v_key = any(v_shared_columns) then
            raise exception 'A correction may not change %', v_key;
        end if;

        select c.data_type into v_type
          from information_schema.columns c
         where c.table_schema = 'public' and c.table_name = v_table
           and c.column_name = v_key;

        if v_type is null then
            raise exception 'This table carries no column called %', v_key;
        end if;

        -- A page answers an image column as the image's code, so a correction
        -- states the code, and this resolves it back to the uuid the row holds.
        if v_key = 'image_id' and jsonb_typeof(v_value) = 'string' then
            select i.id into v_image_id
              from ores_assets_images_tbl i
             where i.code = v_value #>> '{}'
               and i.valid_to = ores_utility_infinity_timestamp_fn()
             limit 1;
            if v_image_id is null then
                raise exception 'No image called % is available here', v_value #>> '{}';
            end if;
            v_set := v_set || format('%I = %L::uuid', v_key, v_image_id);
            continue;
        end if;

        if jsonb_typeof(v_value) = 'null' then
            v_set := v_set || format('%I = null', v_key);
        elsif v_type = 'jsonb' then
            v_set := v_set || format('%I = %L::jsonb', v_key, v_value::text);
        else
            v_set := v_set || format('%I = %L::%s', v_key, v_value #>> '{}', v_type);
        end if;
    end loop;

    -- The body is judged before the row is read, so a caller who names a column
    -- the store owns is told that, and not that the row is out of reach.
    execute format(
        'select tenant_id from %I where dataset_id = $1 and row_id = $2'
        '  and tenant_id in (ores_iam_current_tenant_id_fn(),'
        '                    ores_utility_system_tenant_id_fn())'
        '  limit 1', v_table)
        into v_row_tenant using v_dataset_id, p_row_id;

    if v_row_tenant is null then
        raise exception 'This dataset stages no row called %', coalesce(p_row_id::text, '');
    end if;

    if v_row_tenant <> ores_iam_current_tenant_id_fn() then
        raise exception 'That row belongs to another tenant, so this session may not correct it';
    end if;

    select exists (
        select 1 from information_schema.columns c
         where c.table_schema = 'public' and c.table_name = v_table
           and c.column_name = 'version')
      into v_has_version;

    execute format(
        'update %I set %s%s,'
        '  change_reason_code = $3,'
        '  change_commentary = $4,'
        '  modified_by = ores_iam_current_actor_fn(),'
        '  recorded_at = now()'
        ' where dataset_id = $1 and row_id = $2',
        v_table, array_to_string(v_set, ', '),
        case when v_has_version then ', version = version + 1' else '' end)
        using v_dataset_id, p_row_id,
              nullif(btrim(p_change_reason_code), ''),
              nullif(btrim(p_change_commentary), '');

    get diagnostics v_changed = row_count;

    if v_changed = 0 then
        raise exception 'This dataset stages no row called %', coalesce(p_row_id::text, '');
    end if;

    return ores_dq_dataset_row_fn(p_dataset_code, v_table, p_row_id);
end;
$$ language plpgsql set search_path = public, pg_temp;
