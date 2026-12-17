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
 * Refdata Publish-from-DQ Functions
 *
 * SECURITY DEFINER functions called by the refdata service to bulk-install
 * template data from DQ artefact tables into refdata tables.
 *
 * Each function reads from ores_dq_<entity>_artefact_tbl (cross-service read,
 * runs at DDL-owner privilege) and writes only to ores_refdata_* tables
 * (intra-service write, normal grant model).
 *
 * Per-entity NATS subjects: refdata.v1.<entity>.publish-from-dq
 * Invoked by: ores.refdata.core handlers
 * Naming convention: ores_refdata_publish_<entity>_from_dq_fn
 */

-- =============================================================================
-- Countries
-- =============================================================================

-- compass:except(entity_writes/sql_writer) expires=2027-05-18 approver=marco reason=predates the check
create or replace function ores_refdata_publish_countries_from_dq_fn(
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
    v_inserted bigint := 0;
    v_updated bigint := 0;
    v_skipped bigint := 0;
    v_deleted bigint := 0;
    v_dataset_name text;
    v_coding_scheme_code text;
    r record;
    v_resolved_image_id uuid;
    v_exists boolean;
    v_new_version integer;
begin
    -- A publish is an upsert by design: it replaces the row it finds.
    -- Stating version 0 asserts the row does not exist, so the publish
    -- asks for the version replace the store grants a bulk writer.
    perform ores_utility_allow_version_replace_fn();
    select name, coding_scheme_code into v_dataset_name, v_coding_scheme_code
    from ores_dq_datasets_tbl
    where id = p_dataset_id
      and valid_to = ores_utility_infinity_timestamp_fn();

    if v_dataset_name is null then
        raise exception 'Dataset not found: %', p_dataset_id;
    end if;

    if p_mode not in ('upsert', 'insert_only', 'replace_all') then
        raise exception 'Invalid mode: %. Use upsert, insert_only, or replace_all', p_mode;
    end if;

    if p_mode = 'replace_all' then
        update ores_refdata_countries_tbl
        set valid_to = current_timestamp
        where tenant_id = p_target_tenant_id
          and valid_to = ores_utility_infinity_timestamp_fn();

        get diagnostics v_deleted = row_count;
    end if;

    -- The ZZ sentinel (ISO 3166-1's own reserved user-assigned code) is not
    -- part of any real ISO country dataset, so it never arrives via the DQ
    -- artefact loop below -- ensure it exists for the target tenant here, so
    -- supranational calendars (e.g. TARGET) can reference it after
    -- provisioning a new tenant.
    insert into ores_refdata_countries_tbl (
        tenant_id, alpha2_code, version, alpha3_code, numeric_code, name, official_name,
        modified_by, performed_by, change_reason_code, change_commentary
    ) values (
        p_target_tenant_id, 'ZZ', 0, 'ZZZ', '999',
        'Supranational / Not Country-Specific', 'Supranational / Not Country-Specific',
        coalesce(ores_iam_current_service_fn(), current_user), current_user, 'system.external_data_import',
        'ISO 3166-1 user-assigned sentinel for supranational calendars'
    )
    on conflict (tenant_id, alpha2_code)
    where valid_to = ores_utility_infinity_timestamp_fn()
    do nothing;

    for r in
        select
            dq.alpha2_code,
            dq.alpha3_code,
            dq.numeric_code,
            dq.name,
            dq.official_name,
            dq.image_id
        from ores_dq_countries_artefact_tbl dq
        where dq.dataset_id = p_dataset_id
          and dq.tenant_id = ores_utility_system_tenant_id_fn()
    loop
        select exists (
            select 1 from ores_refdata_countries_tbl existing
            where existing.alpha2_code = r.alpha2_code
              and existing.valid_to = ores_utility_infinity_timestamp_fn()
        ) into v_exists;

        if p_mode = 'insert_only' and v_exists then
            v_skipped := v_skipped + 1;
            continue;
        end if;

        if r.image_id is not null then
            select assets.id into v_resolved_image_id
            from ores_dq_images_artefact_tbl dq_img
            join ores_assets_images_tbl assets on assets.code = dq_img.key
              and assets.tenant_id = p_target_tenant_id
            where dq_img.image_id = r.image_id
              and dq_img.tenant_id = ores_utility_system_tenant_id_fn()
              and assets.valid_to = ores_utility_infinity_timestamp_fn();

            if v_resolved_image_id is null then
                raise warning 'Image % not found in assets_images_tbl for country %. Populate images first.',
                    r.image_id, r.alpha2_code;
            end if;
        else
            v_resolved_image_id := null;
        end if;

        insert into ores_refdata_countries_tbl (
            tenant_id,
            alpha2_code, version, alpha3_code, numeric_code, name, official_name,
            coding_scheme_code, image_id,
            modified_by, performed_by, change_reason_code, change_commentary
        ) values (
            p_target_tenant_id,
            r.alpha2_code, 0, r.alpha3_code, r.numeric_code, r.name, r.official_name,
            v_coding_scheme_code, v_resolved_image_id,
            coalesce(ores_iam_current_service_fn(), current_user), current_user, 'system.external_data_import',
            'Imported from DQ dataset: ' || v_dataset_name
        )
        returning version into v_new_version;

        if v_new_version = 1 then
            v_inserted := v_inserted + 1;
        else
            v_updated := v_updated + 1;
        end if;
    end loop;

    return query
    select 'inserted'::text, v_inserted
    where v_inserted > 0
    union all select 'updated'::text, v_updated
    where v_updated > 0
    union all select 'skipped'::text, v_skipped
    where v_skipped > 0
    union all select 'deleted'::text, v_deleted
    where v_deleted > 0;
end;
$$ language plpgsql security definer set search_path = public, pg_temp;

-- =============================================================================
-- Currencies
-- =============================================================================

-- compass:except(entity_writes/sql_writer) expires=2027-05-18 approver=marco reason=predates the check
create or replace function ores_refdata_publish_currencies_from_dq_fn(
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
    v_inserted bigint := 0;
    v_updated bigint := 0;
    v_skipped bigint := 0;
    v_deleted bigint := 0;
    v_dataset_name text;
    v_coding_scheme_code text;
    v_monetary_nature_filter text;
    r record;
    v_resolved_image_id uuid;
    v_exists boolean;
    v_new_version integer;
begin
    -- A publish is an upsert by design: it replaces the row it finds.
    -- Stating version 0 asserts the row does not exist, so the publish
    -- asks for the version replace the store grants a bulk writer.
    perform ores_utility_allow_version_replace_fn();
    select name, coding_scheme_code into v_dataset_name, v_coding_scheme_code
    from ores_dq_datasets_tbl
    where id = p_dataset_id
      and valid_to = ores_utility_infinity_timestamp_fn();

    if v_dataset_name is null then
        raise exception 'Dataset not found: %', p_dataset_id;
    end if;

    if p_mode not in ('upsert', 'insert_only', 'replace_all') then
        raise exception 'Invalid mode: %. Use upsert, insert_only, or replace_all', p_mode;
    end if;

    v_monetary_nature_filter := p_params ->> 'monetary_nature_filter';

    if p_mode = 'replace_all' then
        update ores_refdata_currencies_tbl
        set valid_to = current_timestamp
        where tenant_id = p_target_tenant_id
          and valid_to = ores_utility_infinity_timestamp_fn();

        get diagnostics v_deleted = row_count;
    end if;

    for r in
        select
            dq.iso_code,
            dq.name,
            dq.numeric_code,
            dq.symbol,
            dq.fraction_symbol,
            dq.fractions_per_unit,
            dq.rounding_type,
            dq.rounding_precision,
            dq.format,
            dq.monetary_nature,
            dq.market_tier,
            dq.image_id,
            dq.spot_days,
            dq.day_basis,
            dq.base_precedence
        from ores_dq_currencies_artefact_tbl dq
        where dq.dataset_id = p_dataset_id
          and dq.tenant_id = ores_utility_system_tenant_id_fn()
          and (v_monetary_nature_filter is null or dq.monetary_nature = v_monetary_nature_filter)
    loop
        select exists (
            select 1 from ores_refdata_currencies_tbl existing
            where existing.iso_code = r.iso_code
              and existing.valid_to = ores_utility_infinity_timestamp_fn()
        ) into v_exists;

        if p_mode = 'insert_only' and v_exists then
            v_skipped := v_skipped + 1;
            continue;
        end if;

        if r.image_id is not null then
            select assets.id into v_resolved_image_id
            from ores_dq_images_artefact_tbl dq_img
            join ores_assets_images_tbl assets on assets.code = dq_img.key
              and assets.tenant_id = p_target_tenant_id
            where dq_img.image_id = r.image_id
              and dq_img.tenant_id = ores_utility_system_tenant_id_fn()
              and assets.valid_to = ores_utility_infinity_timestamp_fn();

            if v_resolved_image_id is null then
                raise warning 'Image % not found in assets_images_tbl for currency %. Populate images first.',
                    r.image_id, r.iso_code;
            end if;
        else
            v_resolved_image_id := null;
        end if;

        insert into ores_refdata_currencies_tbl (
            tenant_id,
            iso_code, version, name, numeric_code, symbol, fraction_symbol,
            fractions_per_unit, rounding_type, rounding_precision, format, monetary_nature, market_tier,
            image_id,
            spot_days, day_basis, base_precedence,
            modified_by, performed_by, change_reason_code, change_commentary
        ) values (
            p_target_tenant_id,
            r.iso_code, 0, r.name, r.numeric_code, r.symbol, r.fraction_symbol,
            r.fractions_per_unit, r.rounding_type, r.rounding_precision, r.format, r.monetary_nature, r.market_tier,
            v_resolved_image_id,
            r.spot_days, r.day_basis, r.base_precedence,
            coalesce(ores_iam_current_service_fn(), current_user), current_user, 'system.external_data_import',
            'Imported from DQ dataset: ' || v_dataset_name
        )
        returning version into v_new_version;

        if v_new_version = 1 then
            v_inserted := v_inserted + 1;
        else
            v_updated := v_updated + 1;
        end if;
    end loop;

    return query
    select 'inserted'::text, v_inserted
    where v_inserted > 0
    union all select 'updated'::text, v_updated
    where v_updated > 0
    union all select 'skipped'::text, v_skipped
    where v_skipped > 0
    union all select 'deleted'::text, v_deleted
    where v_deleted > 0;
end;
$$ language plpgsql security definer set search_path = public, pg_temp;

-- =============================================================================
-- Currency Pairs
-- =============================================================================

-- compass:except(entity_writes/sql_writer) expires=2027-05-18 approver=marco reason=predates the check
create or replace function ores_refdata_publish_currency_pairs_from_dq_fn(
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
    v_inserted bigint := 0;
    v_updated bigint := 0;
    v_skipped bigint := 0;
    v_deleted bigint := 0;
    v_dataset_name text;
    v_classification_filter text;
    r record;
    v_exists boolean;
    v_new_version integer;
begin
    -- A publish is an upsert by design: it replaces the row it finds.
    -- Stating version 0 asserts the row does not exist, so the publish
    -- asks for the version replace the store grants a bulk writer.
    perform ores_utility_allow_version_replace_fn();
    select name into v_dataset_name
    from ores_dq_datasets_tbl
    where id = p_dataset_id
      and valid_to = ores_utility_infinity_timestamp_fn();

    if v_dataset_name is null then
        raise exception 'Dataset not found: %', p_dataset_id;
    end if;

    if p_mode not in ('upsert', 'insert_only', 'replace_all') then
        raise exception 'Invalid mode: %. Use upsert, insert_only, or replace_all', p_mode;
    end if;

    v_classification_filter := p_params ->> 'classification_filter';

    if p_mode = 'replace_all' then
        update ores_refdata_currency_pairs_tbl
        set valid_to = current_timestamp
        where tenant_id = p_target_tenant_id
          and valid_to = ores_utility_infinity_timestamp_fn();

        get diagnostics v_deleted = row_count;
    end if;

    for r in
        select
            dq.pair_code,
            dq.base_currency,
            dq.quote_currency,
            dq.classification,
            dq.default_cut_code
        from ores_dq_currency_pairs_artefact_tbl dq
        where dq.dataset_id = p_dataset_id
          and dq.tenant_id = ores_utility_system_tenant_id_fn()
          and (v_classification_filter is null or dq.classification = v_classification_filter)
    loop
        select exists (
            select 1 from ores_refdata_currency_pairs_tbl existing
            where existing.tenant_id = p_target_tenant_id
              and existing.pair_code = r.pair_code
              and existing.valid_to = ores_utility_infinity_timestamp_fn()
        ) into v_exists;

        if p_mode = 'insert_only' and v_exists then
            v_skipped := v_skipped + 1;
            continue;
        end if;

        insert into ores_refdata_currency_pairs_tbl (
            tenant_id,
            pair_code, version, base_currency, quote_currency,
            classification, default_cut_code,
            modified_by, performed_by, change_reason_code, change_commentary
        ) values (
            p_target_tenant_id,
            r.pair_code, 0, r.base_currency, r.quote_currency,
            r.classification, r.default_cut_code,
            coalesce(ores_iam_current_service_fn(), current_user), current_user, 'system.external_data_import',
            'Imported from DQ dataset: ' || v_dataset_name
        )
        returning version into v_new_version;

        if v_new_version = 1 then
            v_inserted := v_inserted + 1;
        else
            v_updated := v_updated + 1;
        end if;
    end loop;

    return query
    select 'inserted'::text, v_inserted
    where v_inserted > 0
    union all select 'updated'::text, v_updated
    where v_updated > 0
    union all select 'skipped'::text, v_skipped
    where v_skipped > 0
    union all select 'deleted'::text, v_deleted
    where v_deleted > 0;
end;
$$ language plpgsql security definer set search_path = public, pg_temp;

-- =============================================================================
-- Currency Pair Conventions
-- =============================================================================

-- compass:except(entity_writes/sql_writer) expires=2027-05-18 approver=marco reason=predates the check
create or replace function ores_refdata_publish_currency_pair_conventions_from_dq_fn(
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
    v_inserted bigint := 0;
    v_updated bigint := 0;
    v_skipped bigint := 0;
    v_deleted bigint := 0;
    v_dataset_name text;
    r record;
    v_exists boolean;
    v_new_version integer;
    v_calendar_code text;
begin
    -- A publish is an upsert by design: it replaces the row it finds.
    -- Stating version 0 asserts the row does not exist, so the publish
    -- asks for the version replace the store grants a bulk writer.
    perform ores_utility_allow_version_replace_fn();
    select name into v_dataset_name
    from ores_dq_datasets_tbl
    where id = p_dataset_id
      and valid_to = ores_utility_infinity_timestamp_fn();

    if v_dataset_name is null then
        raise exception 'Dataset not found: %', p_dataset_id;
    end if;

    if p_mode not in ('upsert', 'insert_only', 'replace_all') then
        raise exception 'Invalid mode: %. Use upsert, insert_only, or replace_all', p_mode;
    end if;

    if p_mode = 'replace_all' then
        update ores_refdata_currency_pair_conventions_tbl
        set valid_to = current_timestamp
        where tenant_id = p_target_tenant_id
          and valid_to = ores_utility_infinity_timestamp_fn();

        get diagnostics v_deleted = row_count;

        update ores_refdata_currency_pair_convention_calendars_tbl
        set valid_to = current_timestamp
        where tenant_id = p_target_tenant_id
          and valid_to = ores_utility_infinity_timestamp_fn();
    end if;

    for r in
        select
            dq.pair_code,
            dq.pip_factor,
            dq.tick_size,
            dq.decimal_places,
            dq.advance_calendar,
            dq.business_day_convention,
            dq.spot_relative,
            dq.end_of_month
        from ores_dq_currency_pair_conventions_artefact_tbl dq
        where dq.dataset_id = p_dataset_id
          and dq.tenant_id = ores_utility_system_tenant_id_fn()
    loop
        select exists (
            select 1 from ores_refdata_currency_pair_conventions_tbl existing
            where existing.tenant_id = p_target_tenant_id
              and existing.pair_code = r.pair_code
              and existing.valid_to = ores_utility_infinity_timestamp_fn()
        ) into v_exists;

        if p_mode = 'insert_only' and v_exists then
            v_skipped := v_skipped + 1;
            continue;
        end if;

        insert into ores_refdata_currency_pair_conventions_tbl (
            tenant_id,
            pair_code, version, pip_factor, tick_size, decimal_places,
            business_day_convention, spot_relative, end_of_month,
            modified_by, performed_by, change_reason_code, change_commentary
        ) values (
            p_target_tenant_id,
            r.pair_code, 0, r.pip_factor, r.tick_size, r.decimal_places,
            r.business_day_convention, r.spot_relative, r.end_of_month,
            coalesce(ores_iam_current_service_fn(), current_user), current_user, 'system.external_data_import',
            'Imported from DQ dataset: ' || v_dataset_name
        )
        returning version into v_new_version;

        if v_new_version = 1 then
            v_inserted := v_inserted + 1;
        else
            v_updated := v_updated + 1;
        end if;

        -- advance_calendar comma-joins one or two calendar codes (see
        -- refdata_currency_pair_conventions_seed_populate.sql); each maps to
        -- its own row in the pair<->calendar junction table, not a column on
        -- the convention itself. Close out any calendars no longer present
        -- (the update-not-insert path) before inserting the current set.
        update ores_refdata_currency_pair_convention_calendars_tbl
        set valid_to = current_timestamp
        where tenant_id = p_target_tenant_id
          and pair_code = r.pair_code
          and valid_to = ores_utility_infinity_timestamp_fn()
          and calendar_code != all(
              coalesce(string_to_array(r.advance_calendar, ','), array[]::text[]));

        if r.advance_calendar is not null then
            foreach v_calendar_code in array string_to_array(r.advance_calendar, ',')
            loop
                if not exists (
                    select 1 from ores_refdata_currency_pair_convention_calendars_tbl existing
                    where existing.tenant_id = p_target_tenant_id
                      and existing.pair_code = r.pair_code
                      and existing.calendar_code = v_calendar_code
                      and existing.valid_to = ores_utility_infinity_timestamp_fn()
                ) then
                    insert into ores_refdata_currency_pair_convention_calendars_tbl (
                        tenant_id,
                        pair_code, calendar_code, version,
                        modified_by, performed_by, change_reason_code, change_commentary
                    ) values (
                        p_target_tenant_id,
                        r.pair_code, v_calendar_code, 0,
                        coalesce(ores_iam_current_service_fn(), current_user), current_user,
                        'system.external_data_import',
                        'Imported from DQ dataset: ' || v_dataset_name
                    );
                end if;
            end loop;
        end if;
    end loop;

    return query
    select 'inserted'::text, v_inserted
    where v_inserted > 0
    union all select 'updated'::text, v_updated
    where v_updated > 0
    union all select 'skipped'::text, v_skipped
    where v_skipped > 0
    union all select 'deleted'::text, v_deleted
    where v_deleted > 0;
end;
$$ language plpgsql security definer set search_path = public, pg_temp;

-- =============================================================================
-- Account Types
-- =============================================================================

-- compass:except(entity_writes/sql_writer) expires=2027-05-18 approver=marco reason=predates the check
create or replace function ores_refdata_publish_trading_account_types_from_dq_fn(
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
    v_inserted bigint := 0;
    v_updated bigint := 0;
    v_skipped bigint := 0;
    v_deleted bigint := 0;
    v_dataset_name text;
    r record;
    v_exists boolean;
    v_new_version integer;
begin
    -- A publish is an upsert by design: it replaces the row it finds.
    -- Stating version 0 asserts the row does not exist, so the publish
    -- asks for the version replace the store grants a bulk writer.
    perform ores_utility_allow_version_replace_fn();
    select name into v_dataset_name
    from ores_dq_datasets_tbl
    where id = p_dataset_id
      and valid_to = ores_utility_infinity_timestamp_fn();

    if v_dataset_name is null then
        raise exception 'Dataset not found: %', p_dataset_id;
    end if;

    if p_mode not in ('upsert', 'insert_only', 'replace_all') then
        raise exception 'Invalid mode: %. Use upsert, insert_only, or replace_all', p_mode;
    end if;

    if p_mode = 'replace_all' then
        update ores_refdata_trading_account_types_tbl
        set valid_to = current_timestamp
        where valid_to = ores_utility_infinity_timestamp_fn();

        get diagnostics v_deleted = row_count;
    end if;

    for r in
        select
            dq.code,
            dq.coding_scheme_code,
            dq.source,
            dq.description
        from ores_dq_trading_account_types_artefact_tbl dq
        where dq.dataset_id = p_dataset_id
          and dq.tenant_id = ores_utility_system_tenant_id_fn()
    loop
        select exists (
            select 1 from ores_refdata_trading_account_types_tbl existing
            where existing.code = r.code
              and existing.coding_scheme_code = r.coding_scheme_code
              and existing.valid_to = ores_utility_infinity_timestamp_fn()
        ) into v_exists;

        if p_mode = 'insert_only' and v_exists then
            v_skipped := v_skipped + 1;
            continue;
        end if;

        insert into ores_refdata_trading_account_types_tbl (
            tenant_id,
            code, version, coding_scheme_code, source, description,
            modified_by, performed_by, change_reason_code, change_commentary
        ) values (
            p_target_tenant_id,
            r.code, 0, r.coding_scheme_code, r.source, r.description,
            coalesce(ores_iam_current_service_fn(), current_user), current_user, 'system.external_data_import',
            'Imported from DQ dataset: ' || v_dataset_name
        )
        returning version into v_new_version;

        if v_new_version = 1 then
            v_inserted := v_inserted + 1;
        else
            v_updated := v_updated + 1;
        end if;
    end loop;

    return query
    select 'inserted'::text, v_inserted
    where v_inserted > 0
    union all select 'updated'::text, v_updated
    where v_updated > 0
    union all select 'skipped'::text, v_skipped
    where v_skipped > 0
    union all select 'deleted'::text, v_deleted
    where v_deleted > 0;
end;
$$ language plpgsql security definer set search_path = public, pg_temp;

-- =============================================================================
-- Asset Classes
-- =============================================================================

-- compass:except(entity_writes/sql_writer) expires=2027-05-18 approver=marco reason=predates the check
create or replace function ores_refdata_publish_asset_classes_from_dq_fn(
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
    v_inserted bigint := 0;
    v_updated bigint := 0;
    v_skipped bigint := 0;
    v_deleted bigint := 0;
    v_dataset_name text;
    r record;
    v_exists boolean;
    v_new_version integer;
begin
    -- A publish is an upsert by design: it replaces the row it finds.
    -- Stating version 0 asserts the row does not exist, so the publish
    -- asks for the version replace the store grants a bulk writer.
    perform ores_utility_allow_version_replace_fn();
    select name into v_dataset_name
    from ores_dq_datasets_tbl
    where id = p_dataset_id
      and valid_to = ores_utility_infinity_timestamp_fn();

    if v_dataset_name is null then
        raise exception 'Dataset not found: %', p_dataset_id;
    end if;

    if p_mode not in ('upsert', 'insert_only', 'replace_all') then
        raise exception 'Invalid mode: %. Use upsert, insert_only, or replace_all', p_mode;
    end if;

    if p_mode = 'replace_all' then
        update ores_refdata_asset_classes_tbl
        set valid_to = current_timestamp
        where valid_to = ores_utility_infinity_timestamp_fn();

        get diagnostics v_deleted = row_count;
    end if;

    for r in
        select
            dq.code,
            dq.coding_scheme_code,
            dq.source,
            dq.description
        from ores_dq_asset_classes_artefact_tbl dq
        where dq.dataset_id = p_dataset_id
          and dq.tenant_id = ores_utility_system_tenant_id_fn()
    loop
        select exists (
            select 1 from ores_refdata_asset_classes_tbl existing
            where existing.code = r.code
              and existing.coding_scheme_code = r.coding_scheme_code
              and existing.valid_to = ores_utility_infinity_timestamp_fn()
        ) into v_exists;

        if p_mode = 'insert_only' and v_exists then
            v_skipped := v_skipped + 1;
            continue;
        end if;

        insert into ores_refdata_asset_classes_tbl (
            tenant_id,
            code, version, coding_scheme_code, source, description,
            modified_by, performed_by, change_reason_code, change_commentary
        ) values (
            p_target_tenant_id,
            r.code, 0, r.coding_scheme_code, r.source, r.description,
            coalesce(ores_iam_current_service_fn(), current_user), current_user, 'system.external_data_import',
            'Imported from DQ dataset: ' || v_dataset_name
        )
        returning version into v_new_version;

        if v_new_version = 1 then
            v_inserted := v_inserted + 1;
        else
            v_updated := v_updated + 1;
        end if;
    end loop;

    return query
    select 'inserted'::text, v_inserted
    where v_inserted > 0
    union all select 'updated'::text, v_updated
    where v_updated > 0
    union all select 'skipped'::text, v_skipped
    where v_skipped > 0
    union all select 'deleted'::text, v_deleted
    where v_deleted > 0;
end;
$$ language plpgsql security definer set search_path = public, pg_temp;

-- =============================================================================
-- Asset Measures
-- =============================================================================

-- compass:except(entity_writes/sql_writer) expires=2027-05-18 approver=marco reason=predates the check
create or replace function ores_refdata_publish_asset_measures_from_dq_fn(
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
    v_inserted bigint := 0;
    v_updated bigint := 0;
    v_skipped bigint := 0;
    v_deleted bigint := 0;
    v_dataset_name text;
    r record;
    v_exists boolean;
    v_new_version integer;
begin
    -- A publish is an upsert by design: it replaces the row it finds.
    -- Stating version 0 asserts the row does not exist, so the publish
    -- asks for the version replace the store grants a bulk writer.
    perform ores_utility_allow_version_replace_fn();
    select name into v_dataset_name
    from ores_dq_datasets_tbl
    where id = p_dataset_id
      and valid_to = ores_utility_infinity_timestamp_fn();

    if v_dataset_name is null then
        raise exception 'Dataset not found: %', p_dataset_id;
    end if;

    if p_mode not in ('upsert', 'insert_only', 'replace_all') then
        raise exception 'Invalid mode: %. Use upsert, insert_only, or replace_all', p_mode;
    end if;

    if p_mode = 'replace_all' then
        update ores_refdata_asset_measures_tbl
        set valid_to = current_timestamp
        where valid_to = ores_utility_infinity_timestamp_fn();

        get diagnostics v_deleted = row_count;
    end if;

    for r in
        select
            dq.code,
            dq.coding_scheme_code,
            dq.source,
            dq.description
        from ores_dq_asset_measures_artefact_tbl dq
        where dq.dataset_id = p_dataset_id
          and dq.tenant_id = ores_utility_system_tenant_id_fn()
    loop
        select exists (
            select 1 from ores_refdata_asset_measures_tbl existing
            where existing.code = r.code
              and existing.coding_scheme_code = r.coding_scheme_code
              and existing.valid_to = ores_utility_infinity_timestamp_fn()
        ) into v_exists;

        if p_mode = 'insert_only' and v_exists then
            v_skipped := v_skipped + 1;
            continue;
        end if;

        insert into ores_refdata_asset_measures_tbl (
            tenant_id,
            code, version, coding_scheme_code, source, description,
            modified_by, performed_by, change_reason_code, change_commentary
        ) values (
            p_target_tenant_id,
            r.code, 0, r.coding_scheme_code, r.source, r.description,
            coalesce(ores_iam_current_service_fn(), current_user), current_user, 'system.external_data_import',
            'Imported from DQ dataset: ' || v_dataset_name
        )
        returning version into v_new_version;

        if v_new_version = 1 then
            v_inserted := v_inserted + 1;
        else
            v_updated := v_updated + 1;
        end if;
    end loop;

    return query
    select 'inserted'::text, v_inserted
    where v_inserted > 0
    union all select 'updated'::text, v_updated
    where v_updated > 0
    union all select 'skipped'::text, v_skipped
    where v_skipped > 0
    union all select 'deleted'::text, v_deleted
    where v_deleted > 0;
end;
$$ language plpgsql security definer set search_path = public, pg_temp;

-- =============================================================================
-- Benchmark Rates
-- =============================================================================

-- compass:except(entity_writes/sql_writer) expires=2027-05-18 approver=marco reason=predates the check
create or replace function ores_refdata_publish_benchmark_rates_from_dq_fn(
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
    v_inserted bigint := 0;
    v_updated bigint := 0;
    v_skipped bigint := 0;
    v_deleted bigint := 0;
    v_dataset_name text;
    r record;
    v_exists boolean;
    v_new_version integer;
begin
    -- A publish is an upsert by design: it replaces the row it finds.
    -- Stating version 0 asserts the row does not exist, so the publish
    -- asks for the version replace the store grants a bulk writer.
    perform ores_utility_allow_version_replace_fn();
    select name into v_dataset_name
    from ores_dq_datasets_tbl
    where id = p_dataset_id
      and valid_to = ores_utility_infinity_timestamp_fn();

    if v_dataset_name is null then
        raise exception 'Dataset not found: %', p_dataset_id;
    end if;

    if p_mode not in ('upsert', 'insert_only', 'replace_all') then
        raise exception 'Invalid mode: %. Use upsert, insert_only, or replace_all', p_mode;
    end if;

    if p_mode = 'replace_all' then
        update ores_refdata_benchmark_rates_tbl
        set valid_to = current_timestamp
        where valid_to = ores_utility_infinity_timestamp_fn();

        get diagnostics v_deleted = row_count;
    end if;

    for r in
        select
            dq.code,
            dq.coding_scheme_code,
            dq.source,
            dq.description
        from ores_dq_benchmark_rates_artefact_tbl dq
        where dq.dataset_id = p_dataset_id
          and dq.tenant_id = ores_utility_system_tenant_id_fn()
    loop
        select exists (
            select 1 from ores_refdata_benchmark_rates_tbl existing
            where existing.code = r.code
              and existing.coding_scheme_code = r.coding_scheme_code
              and existing.valid_to = ores_utility_infinity_timestamp_fn()
        ) into v_exists;

        if p_mode = 'insert_only' and v_exists then
            v_skipped := v_skipped + 1;
            continue;
        end if;

        insert into ores_refdata_benchmark_rates_tbl (
            tenant_id,
            code, version, coding_scheme_code, source, description,
            modified_by, performed_by, change_reason_code, change_commentary
        ) values (
            p_target_tenant_id,
            r.code, 0, r.coding_scheme_code, r.source, r.description,
            coalesce(ores_iam_current_service_fn(), current_user), current_user, 'system.external_data_import',
            'Imported from DQ dataset: ' || v_dataset_name
        )
        returning version into v_new_version;

        if v_new_version = 1 then
            v_inserted := v_inserted + 1;
        else
            v_updated := v_updated + 1;
        end if;
    end loop;

    return query
    select 'inserted'::text, v_inserted
    where v_inserted > 0
    union all select 'updated'::text, v_updated
    where v_updated > 0
    union all select 'skipped'::text, v_skipped
    where v_skipped > 0
    union all select 'deleted'::text, v_deleted
    where v_deleted > 0;
end;
$$ language plpgsql security definer set search_path = public, pg_temp;

-- =============================================================================
-- Business Centres
-- =============================================================================

-- compass:except(entity_writes/sql_writer) expires=2027-05-18 approver=marco reason=predates the check
create or replace function ores_refdata_publish_business_centres_from_dq_fn(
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
    v_inserted bigint := 0;
    v_updated bigint := 0;
    v_skipped bigint := 0;
    v_deleted bigint := 0;
    v_dataset_name text;
    r record;
    v_exists boolean;
    v_new_version integer;
    v_country_alpha2 text;
    v_city_name text;
begin
    -- A publish is an upsert by design: it replaces the row it finds.
    -- Stating version 0 asserts the row does not exist, so the publish
    -- asks for the version replace the store grants a bulk writer.
    perform ores_utility_allow_version_replace_fn();
    select name into v_dataset_name
    from ores_dq_datasets_tbl
    where id = p_dataset_id
      and valid_to = ores_utility_infinity_timestamp_fn();

    if v_dataset_name is null then
        raise exception 'Dataset not found: %', p_dataset_id;
    end if;

    if p_mode not in ('upsert', 'insert_only', 'replace_all') then
        raise exception 'Invalid mode: %. Use upsert, insert_only, or replace_all', p_mode;
    end if;

    if p_mode = 'replace_all' then
        update ores_refdata_business_centres_tbl
        set valid_to = current_timestamp
        where valid_to = ores_utility_infinity_timestamp_fn();

        get diagnostics v_deleted = row_count;
    end if;

    for r in
        select
            dq.code,
            dq.coding_scheme_code,
            dq.source,
            dq.description
        from ores_dq_business_centres_artefact_tbl dq
        where dq.dataset_id = p_dataset_id
          and dq.tenant_id = ores_utility_system_tenant_id_fn()
    loop
        select exists (
            select 1 from ores_refdata_business_centres_tbl existing
            where existing.code = r.code
              and existing.coding_scheme_code = r.coding_scheme_code
              and existing.valid_to = ores_utility_infinity_timestamp_fn()
        ) into v_exists;

        if p_mode = 'insert_only' and v_exists then
            v_skipped := v_skipped + 1;
            continue;
        end if;

        v_country_alpha2 := left(r.code, 2);
        if not exists (
            select 1 from ores_refdata_countries_tbl
            where alpha2_code = v_country_alpha2
              and tenant_id = p_target_tenant_id
              and valid_to = ores_utility_infinity_timestamp_fn()
        ) then
            v_country_alpha2 := null;
        end if;

        if r.code in ('NYFD', 'NYSE') then
            v_country_alpha2 := 'US';
        end if;

        v_city_name := trim((regexp_match(r.description, '^([^,(]+)'))[1]);

        insert into ores_refdata_business_centres_tbl (
            tenant_id,
            code, version, coding_scheme_code, country_alpha2_code,
            source, description, city_name,
            modified_by, performed_by, change_reason_code, change_commentary
        ) values (
            p_target_tenant_id,
            r.code, 0, r.coding_scheme_code, v_country_alpha2,
            r.source, r.description, v_city_name,
            coalesce(ores_iam_current_service_fn(), current_user), current_user, 'system.external_data_import',
            'Imported from DQ dataset: ' || v_dataset_name
        )
        returning version into v_new_version;

        if v_new_version = 1 then
            v_inserted := v_inserted + 1;
        else
            v_updated := v_updated + 1;
        end if;
    end loop;

    return query
    select 'inserted'::text, v_inserted
    where v_inserted > 0
    union all select 'updated'::text, v_updated
    where v_updated > 0
    union all select 'skipped'::text, v_skipped
    where v_skipped > 0
    union all select 'deleted'::text, v_deleted
    where v_deleted > 0;
end;
$$ language plpgsql security definer set search_path = public, pg_temp;

-- =============================================================================
-- Business Processes
-- =============================================================================

-- compass:except(entity_writes/sql_writer) expires=2027-05-18 approver=marco reason=predates the check
create or replace function ores_refdata_publish_business_processes_from_dq_fn(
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
    v_inserted bigint := 0;
    v_updated bigint := 0;
    v_skipped bigint := 0;
    v_deleted bigint := 0;
    v_dataset_name text;
    r record;
    v_exists boolean;
    v_new_version integer;
begin
    -- A publish is an upsert by design: it replaces the row it finds.
    -- Stating version 0 asserts the row does not exist, so the publish
    -- asks for the version replace the store grants a bulk writer.
    perform ores_utility_allow_version_replace_fn();
    select name into v_dataset_name
    from ores_dq_datasets_tbl
    where id = p_dataset_id
      and valid_to = ores_utility_infinity_timestamp_fn();

    if v_dataset_name is null then
        raise exception 'Dataset not found: %', p_dataset_id;
    end if;

    if p_mode not in ('upsert', 'insert_only', 'replace_all') then
        raise exception 'Invalid mode: %. Use upsert, insert_only, or replace_all', p_mode;
    end if;

    if p_mode = 'replace_all' then
        update ores_refdata_business_processes_tbl
        set valid_to = current_timestamp
        where valid_to = ores_utility_infinity_timestamp_fn();

        get diagnostics v_deleted = row_count;
    end if;

    for r in
        select
            dq.code,
            dq.coding_scheme_code,
            dq.source,
            dq.description
        from ores_dq_business_processes_artefact_tbl dq
        where dq.dataset_id = p_dataset_id
          and dq.tenant_id = ores_utility_system_tenant_id_fn()
    loop
        select exists (
            select 1 from ores_refdata_business_processes_tbl existing
            where existing.code = r.code
              and existing.coding_scheme_code = r.coding_scheme_code
              and existing.valid_to = ores_utility_infinity_timestamp_fn()
        ) into v_exists;

        if p_mode = 'insert_only' and v_exists then
            v_skipped := v_skipped + 1;
            continue;
        end if;

        insert into ores_refdata_business_processes_tbl (
            tenant_id,
            code, version, coding_scheme_code, source, description,
            modified_by, performed_by, change_reason_code, change_commentary
        ) values (
            p_target_tenant_id,
            r.code, 0, r.coding_scheme_code, r.source, r.description,
            coalesce(ores_iam_current_service_fn(), current_user), current_user, 'system.external_data_import',
            'Imported from DQ dataset: ' || v_dataset_name
        )
        returning version into v_new_version;

        if v_new_version = 1 then
            v_inserted := v_inserted + 1;
        else
            v_updated := v_updated + 1;
        end if;
    end loop;

    return query
    select 'inserted'::text, v_inserted
    where v_inserted > 0
    union all select 'updated'::text, v_updated
    where v_updated > 0
    union all select 'skipped'::text, v_skipped
    where v_skipped > 0
    union all select 'deleted'::text, v_deleted
    where v_deleted > 0;
end;
$$ language plpgsql security definer set search_path = public, pg_temp;

-- =============================================================================
-- Cashflow Types
-- =============================================================================

-- compass:except(entity_writes/sql_writer) expires=2027-05-18 approver=marco reason=predates the check
create or replace function ores_refdata_publish_cashflow_types_from_dq_fn(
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
    v_inserted bigint := 0;
    v_updated bigint := 0;
    v_skipped bigint := 0;
    v_deleted bigint := 0;
    v_dataset_name text;
    r record;
    v_exists boolean;
    v_new_version integer;
begin
    -- A publish is an upsert by design: it replaces the row it finds.
    -- Stating version 0 asserts the row does not exist, so the publish
    -- asks for the version replace the store grants a bulk writer.
    perform ores_utility_allow_version_replace_fn();
    select name into v_dataset_name
    from ores_dq_datasets_tbl
    where id = p_dataset_id
      and valid_to = ores_utility_infinity_timestamp_fn();

    if v_dataset_name is null then
        raise exception 'Dataset not found: %', p_dataset_id;
    end if;

    if p_mode not in ('upsert', 'insert_only', 'replace_all') then
        raise exception 'Invalid mode: %. Use upsert, insert_only, or replace_all', p_mode;
    end if;

    if p_mode = 'replace_all' then
        update ores_refdata_cashflow_types_tbl
        set valid_to = current_timestamp
        where valid_to = ores_utility_infinity_timestamp_fn();

        get diagnostics v_deleted = row_count;
    end if;

    for r in
        select
            dq.code,
            dq.coding_scheme_code,
            dq.source,
            dq.description
        from ores_dq_cashflow_types_artefact_tbl dq
        where dq.dataset_id = p_dataset_id
          and dq.tenant_id = ores_utility_system_tenant_id_fn()
    loop
        select exists (
            select 1 from ores_refdata_cashflow_types_tbl existing
            where existing.code = r.code
              and existing.coding_scheme_code = r.coding_scheme_code
              and existing.valid_to = ores_utility_infinity_timestamp_fn()
        ) into v_exists;

        if p_mode = 'insert_only' and v_exists then
            v_skipped := v_skipped + 1;
            continue;
        end if;

        insert into ores_refdata_cashflow_types_tbl (
            tenant_id,
            code, version, coding_scheme_code, source, description,
            modified_by, performed_by, change_reason_code, change_commentary
        ) values (
            p_target_tenant_id,
            r.code, 0, r.coding_scheme_code, r.source, r.description,
            coalesce(ores_iam_current_service_fn(), current_user), current_user, 'system.external_data_import',
            'Imported from DQ dataset: ' || v_dataset_name
        )
        returning version into v_new_version;

        if v_new_version = 1 then
            v_inserted := v_inserted + 1;
        else
            v_updated := v_updated + 1;
        end if;
    end loop;

    return query
    select 'inserted'::text, v_inserted
    where v_inserted > 0
    union all select 'updated'::text, v_updated
    where v_updated > 0
    union all select 'skipped'::text, v_skipped
    where v_skipped > 0
    union all select 'deleted'::text, v_deleted
    where v_deleted > 0;
end;
$$ language plpgsql security definer set search_path = public, pg_temp;

-- =============================================================================
-- Entity Classifications
-- =============================================================================

-- compass:except(entity_writes/sql_writer) expires=2027-05-18 approver=marco reason=predates the check
create or replace function ores_refdata_publish_entity_classifications_from_dq_fn(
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
    v_inserted bigint := 0;
    v_updated bigint := 0;
    v_skipped bigint := 0;
    v_deleted bigint := 0;
    v_dataset_name text;
    r record;
    v_exists boolean;
    v_new_version integer;
begin
    -- A publish is an upsert by design: it replaces the row it finds.
    -- Stating version 0 asserts the row does not exist, so the publish
    -- asks for the version replace the store grants a bulk writer.
    perform ores_utility_allow_version_replace_fn();
    select name into v_dataset_name
    from ores_dq_datasets_tbl
    where id = p_dataset_id
      and valid_to = ores_utility_infinity_timestamp_fn();

    if v_dataset_name is null then
        raise exception 'Dataset not found: %', p_dataset_id;
    end if;

    if p_mode not in ('upsert', 'insert_only', 'replace_all') then
        raise exception 'Invalid mode: %. Use upsert, insert_only, or replace_all', p_mode;
    end if;

    if p_mode = 'replace_all' then
        update ores_refdata_entity_classifications_tbl
        set valid_to = current_timestamp
        where valid_to = ores_utility_infinity_timestamp_fn();

        get diagnostics v_deleted = row_count;
    end if;

    for r in
        select
            dq.code,
            dq.coding_scheme_code,
            dq.source,
            dq.description
        from ores_dq_entity_classifications_artefact_tbl dq
        where dq.dataset_id = p_dataset_id
          and dq.tenant_id = ores_utility_system_tenant_id_fn()
    loop
        select exists (
            select 1 from ores_refdata_entity_classifications_tbl existing
            where existing.code = r.code
              and existing.coding_scheme_code = r.coding_scheme_code
              and existing.valid_to = ores_utility_infinity_timestamp_fn()
        ) into v_exists;

        if p_mode = 'insert_only' and v_exists then
            v_skipped := v_skipped + 1;
            continue;
        end if;

        insert into ores_refdata_entity_classifications_tbl (
            tenant_id,
            code, version, coding_scheme_code, source, description,
            modified_by, performed_by, change_reason_code, change_commentary
        ) values (
            p_target_tenant_id,
            r.code, 0, r.coding_scheme_code, r.source, r.description,
            coalesce(ores_iam_current_service_fn(), current_user), current_user, 'system.external_data_import',
            'Imported from DQ dataset: ' || v_dataset_name
        )
        returning version into v_new_version;

        if v_new_version = 1 then
            v_inserted := v_inserted + 1;
        else
            v_updated := v_updated + 1;
        end if;
    end loop;

    return query
    select 'inserted'::text, v_inserted
    where v_inserted > 0
    union all select 'updated'::text, v_updated
    where v_updated > 0
    union all select 'skipped'::text, v_skipped
    where v_skipped > 0
    union all select 'deleted'::text, v_deleted
    where v_deleted > 0;
end;
$$ language plpgsql security definer set search_path = public, pg_temp;

-- =============================================================================
-- Local Jurisdictions
-- =============================================================================

-- compass:except(entity_writes/sql_writer) expires=2027-05-18 approver=marco reason=predates the check
create or replace function ores_refdata_publish_local_jurisdictions_from_dq_fn(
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
    v_inserted bigint := 0;
    v_updated bigint := 0;
    v_skipped bigint := 0;
    v_deleted bigint := 0;
    v_dataset_name text;
    r record;
    v_exists boolean;
    v_new_version integer;
begin
    -- A publish is an upsert by design: it replaces the row it finds.
    -- Stating version 0 asserts the row does not exist, so the publish
    -- asks for the version replace the store grants a bulk writer.
    perform ores_utility_allow_version_replace_fn();
    select name into v_dataset_name
    from ores_dq_datasets_tbl
    where id = p_dataset_id
      and valid_to = ores_utility_infinity_timestamp_fn();

    if v_dataset_name is null then
        raise exception 'Dataset not found: %', p_dataset_id;
    end if;

    if p_mode not in ('upsert', 'insert_only', 'replace_all') then
        raise exception 'Invalid mode: %. Use upsert, insert_only, or replace_all', p_mode;
    end if;

    if p_mode = 'replace_all' then
        update ores_refdata_local_jurisdictions_tbl
        set valid_to = current_timestamp
        where valid_to = ores_utility_infinity_timestamp_fn();

        get diagnostics v_deleted = row_count;
    end if;

    for r in
        select
            dq.code,
            dq.coding_scheme_code,
            dq.source,
            dq.description
        from ores_dq_local_jurisdictions_artefact_tbl dq
        where dq.dataset_id = p_dataset_id
          and dq.tenant_id = ores_utility_system_tenant_id_fn()
    loop
        select exists (
            select 1 from ores_refdata_local_jurisdictions_tbl existing
            where existing.code = r.code
              and existing.coding_scheme_code = r.coding_scheme_code
              and existing.valid_to = ores_utility_infinity_timestamp_fn()
        ) into v_exists;

        if p_mode = 'insert_only' and v_exists then
            v_skipped := v_skipped + 1;
            continue;
        end if;

        insert into ores_refdata_local_jurisdictions_tbl (
            tenant_id,
            code, version, coding_scheme_code, source, description,
            modified_by, performed_by, change_reason_code, change_commentary
        ) values (
            p_target_tenant_id,
            r.code, 0, r.coding_scheme_code, r.source, r.description,
            coalesce(ores_iam_current_service_fn(), current_user), current_user, 'system.external_data_import',
            'Imported from DQ dataset: ' || v_dataset_name
        )
        returning version into v_new_version;

        if v_new_version = 1 then
            v_inserted := v_inserted + 1;
        else
            v_updated := v_updated + 1;
        end if;
    end loop;

    return query
    select 'inserted'::text, v_inserted
    where v_inserted > 0
    union all select 'updated'::text, v_updated
    where v_updated > 0
    union all select 'skipped'::text, v_skipped
    where v_skipped > 0
    union all select 'deleted'::text, v_deleted
    where v_deleted > 0;
end;
$$ language plpgsql security definer set search_path = public, pg_temp;

-- =============================================================================
-- Party Relationships
-- =============================================================================

-- compass:except(entity_writes/sql_writer) expires=2027-05-18 approver=marco reason=predates the check
create or replace function ores_refdata_publish_party_relationships_from_dq_fn(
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
    v_inserted bigint := 0;
    v_updated bigint := 0;
    v_skipped bigint := 0;
    v_deleted bigint := 0;
    v_dataset_name text;
    r record;
    v_exists boolean;
    v_new_version integer;
begin
    -- A publish is an upsert by design: it replaces the row it finds.
    -- Stating version 0 asserts the row does not exist, so the publish
    -- asks for the version replace the store grants a bulk writer.
    perform ores_utility_allow_version_replace_fn();
    select name into v_dataset_name
    from ores_dq_datasets_tbl
    where id = p_dataset_id
      and valid_to = ores_utility_infinity_timestamp_fn();

    if v_dataset_name is null then
        raise exception 'Dataset not found: %', p_dataset_id;
    end if;

    if p_mode not in ('upsert', 'insert_only', 'replace_all') then
        raise exception 'Invalid mode: %. Use upsert, insert_only, or replace_all', p_mode;
    end if;

    if p_mode = 'replace_all' then
        update ores_refdata_party_relationships_tbl
        set valid_to = current_timestamp
        where valid_to = ores_utility_infinity_timestamp_fn();

        get diagnostics v_deleted = row_count;
    end if;

    for r in
        select
            dq.code,
            dq.coding_scheme_code,
            dq.source,
            dq.description
        from ores_dq_party_relationships_artefact_tbl dq
        where dq.dataset_id = p_dataset_id
          and dq.tenant_id = ores_utility_system_tenant_id_fn()
    loop
        select exists (
            select 1 from ores_refdata_party_relationships_tbl existing
            where existing.code = r.code
              and existing.coding_scheme_code = r.coding_scheme_code
              and existing.valid_to = ores_utility_infinity_timestamp_fn()
        ) into v_exists;

        if p_mode = 'insert_only' and v_exists then
            v_skipped := v_skipped + 1;
            continue;
        end if;

        insert into ores_refdata_party_relationships_tbl (
            tenant_id,
            code, version, coding_scheme_code, source, description,
            modified_by, performed_by, change_reason_code, change_commentary
        ) values (
            p_target_tenant_id,
            r.code, 0, r.coding_scheme_code, r.source, r.description,
            coalesce(ores_iam_current_service_fn(), current_user), current_user, 'system.external_data_import',
            'Imported from DQ dataset: ' || v_dataset_name
        )
        returning version into v_new_version;

        if v_new_version = 1 then
            v_inserted := v_inserted + 1;
        else
            v_updated := v_updated + 1;
        end if;
    end loop;

    return query
    select 'inserted'::text, v_inserted
    where v_inserted > 0
    union all select 'updated'::text, v_updated
    where v_updated > 0
    union all select 'skipped'::text, v_skipped
    where v_skipped > 0
    union all select 'deleted'::text, v_deleted
    where v_deleted > 0;
end;
$$ language plpgsql security definer set search_path = public, pg_temp;

-- =============================================================================
-- Party Roles
-- =============================================================================

-- compass:except(entity_writes/sql_writer) expires=2027-05-18 approver=marco reason=predates the check
create or replace function ores_refdata_publish_party_roles_from_dq_fn(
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
    v_inserted bigint := 0;
    v_updated bigint := 0;
    v_skipped bigint := 0;
    v_deleted bigint := 0;
    v_dataset_name text;
    r record;
    v_exists boolean;
    v_new_version integer;
begin
    -- A publish is an upsert by design: it replaces the row it finds.
    -- Stating version 0 asserts the row does not exist, so the publish
    -- asks for the version replace the store grants a bulk writer.
    perform ores_utility_allow_version_replace_fn();
    select name into v_dataset_name
    from ores_dq_datasets_tbl
    where id = p_dataset_id
      and valid_to = ores_utility_infinity_timestamp_fn();

    if v_dataset_name is null then
        raise exception 'Dataset not found: %', p_dataset_id;
    end if;

    if p_mode not in ('upsert', 'insert_only', 'replace_all') then
        raise exception 'Invalid mode: %. Use upsert, insert_only, or replace_all', p_mode;
    end if;

    if p_mode = 'replace_all' then
        update ores_refdata_party_roles_tbl
        set valid_to = current_timestamp
        where valid_to = ores_utility_infinity_timestamp_fn();

        get diagnostics v_deleted = row_count;
    end if;

    for r in
        select
            dq.code,
            dq.coding_scheme_code,
            dq.source,
            dq.description
        from ores_dq_party_roles_artefact_tbl dq
        where dq.dataset_id = p_dataset_id
          and dq.tenant_id = ores_utility_system_tenant_id_fn()
    loop
        select exists (
            select 1 from ores_refdata_party_roles_tbl existing
            where existing.code = r.code
              and existing.coding_scheme_code = r.coding_scheme_code
              and existing.valid_to = ores_utility_infinity_timestamp_fn()
        ) into v_exists;

        if p_mode = 'insert_only' and v_exists then
            v_skipped := v_skipped + 1;
            continue;
        end if;

        insert into ores_refdata_party_roles_tbl (
            tenant_id,
            code, version, coding_scheme_code, source, description,
            modified_by, performed_by, change_reason_code, change_commentary
        ) values (
            p_target_tenant_id,
            r.code, 0, r.coding_scheme_code, r.source, r.description,
            coalesce(ores_iam_current_service_fn(), current_user), current_user, 'system.external_data_import',
            'Imported from DQ dataset: ' || v_dataset_name
        )
        returning version into v_new_version;

        if v_new_version = 1 then
            v_inserted := v_inserted + 1;
        else
            v_updated := v_updated + 1;
        end if;
    end loop;

    return query
    select 'inserted'::text, v_inserted
    where v_inserted > 0
    union all select 'updated'::text, v_updated
    where v_updated > 0
    union all select 'skipped'::text, v_skipped
    where v_skipped > 0
    union all select 'deleted'::text, v_deleted
    where v_deleted > 0;
end;
$$ language plpgsql security definer set search_path = public, pg_temp;

-- =============================================================================
-- Person Roles
-- =============================================================================

-- compass:except(entity_writes/sql_writer) expires=2027-05-18 approver=marco reason=predates the check
create or replace function ores_refdata_publish_person_roles_from_dq_fn(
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
    v_inserted bigint := 0;
    v_updated bigint := 0;
    v_skipped bigint := 0;
    v_deleted bigint := 0;
    v_dataset_name text;
    r record;
    v_exists boolean;
    v_new_version integer;
begin
    -- A publish is an upsert by design: it replaces the row it finds.
    -- Stating version 0 asserts the row does not exist, so the publish
    -- asks for the version replace the store grants a bulk writer.
    perform ores_utility_allow_version_replace_fn();
    select name into v_dataset_name
    from ores_dq_datasets_tbl
    where id = p_dataset_id
      and valid_to = ores_utility_infinity_timestamp_fn();

    if v_dataset_name is null then
        raise exception 'Dataset not found: %', p_dataset_id;
    end if;

    if p_mode not in ('upsert', 'insert_only', 'replace_all') then
        raise exception 'Invalid mode: %. Use upsert, insert_only, or replace_all', p_mode;
    end if;

    if p_mode = 'replace_all' then
        update ores_refdata_person_roles_tbl
        set valid_to = current_timestamp
        where valid_to = ores_utility_infinity_timestamp_fn();

        get diagnostics v_deleted = row_count;
    end if;

    for r in
        select
            dq.code,
            dq.coding_scheme_code,
            dq.source,
            dq.description
        from ores_dq_person_roles_artefact_tbl dq
        where dq.dataset_id = p_dataset_id
          and dq.tenant_id = ores_utility_system_tenant_id_fn()
    loop
        select exists (
            select 1 from ores_refdata_person_roles_tbl existing
            where existing.code = r.code
              and existing.coding_scheme_code = r.coding_scheme_code
              and existing.valid_to = ores_utility_infinity_timestamp_fn()
        ) into v_exists;

        if p_mode = 'insert_only' and v_exists then
            v_skipped := v_skipped + 1;
            continue;
        end if;

        insert into ores_refdata_person_roles_tbl (
            tenant_id,
            code, version, coding_scheme_code, source, description,
            modified_by, performed_by, change_reason_code, change_commentary
        ) values (
            p_target_tenant_id,
            r.code, 0, r.coding_scheme_code, r.source, r.description,
            coalesce(ores_iam_current_service_fn(), current_user), current_user, 'system.external_data_import',
            'Imported from DQ dataset: ' || v_dataset_name
        )
        returning version into v_new_version;

        if v_new_version = 1 then
            v_inserted := v_inserted + 1;
        else
            v_updated := v_updated + 1;
        end if;
    end loop;

    return query
    select 'inserted'::text, v_inserted
    where v_inserted > 0
    union all select 'updated'::text, v_updated
    where v_updated > 0
    union all select 'skipped'::text, v_skipped
    where v_skipped > 0
    union all select 'deleted'::text, v_deleted
    where v_deleted > 0;
end;
$$ language plpgsql security definer set search_path = public, pg_temp;

-- =============================================================================
-- Regulatory Corporate Sectors
-- =============================================================================

-- compass:except(entity_writes/sql_writer) expires=2027-05-18 approver=marco reason=predates the check
create or replace function ores_refdata_publish_regulatory_corporate_sectors_from_dq_fn(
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
    v_inserted bigint := 0;
    v_updated bigint := 0;
    v_skipped bigint := 0;
    v_deleted bigint := 0;
    v_dataset_name text;
    r record;
    v_exists boolean;
    v_new_version integer;
begin
    -- A publish is an upsert by design: it replaces the row it finds.
    -- Stating version 0 asserts the row does not exist, so the publish
    -- asks for the version replace the store grants a bulk writer.
    perform ores_utility_allow_version_replace_fn();
    select name into v_dataset_name
    from ores_dq_datasets_tbl
    where id = p_dataset_id
      and valid_to = ores_utility_infinity_timestamp_fn();

    if v_dataset_name is null then
        raise exception 'Dataset not found: %', p_dataset_id;
    end if;

    if p_mode not in ('upsert', 'insert_only', 'replace_all') then
        raise exception 'Invalid mode: %. Use upsert, insert_only, or replace_all', p_mode;
    end if;

    if p_mode = 'replace_all' then
        update ores_refdata_regulatory_corporate_sectors_tbl
        set valid_to = current_timestamp
        where valid_to = ores_utility_infinity_timestamp_fn();

        get diagnostics v_deleted = row_count;
    end if;

    for r in
        select
            dq.code,
            dq.coding_scheme_code,
            dq.source,
            dq.description
        from ores_dq_regulatory_corporate_sectors_artefact_tbl dq
        where dq.dataset_id = p_dataset_id
          and dq.tenant_id = ores_utility_system_tenant_id_fn()
    loop
        select exists (
            select 1 from ores_refdata_regulatory_corporate_sectors_tbl existing
            where existing.code = r.code
              and existing.coding_scheme_code = r.coding_scheme_code
              and existing.valid_to = ores_utility_infinity_timestamp_fn()
        ) into v_exists;

        if p_mode = 'insert_only' and v_exists then
            v_skipped := v_skipped + 1;
            continue;
        end if;

        insert into ores_refdata_regulatory_corporate_sectors_tbl (
            tenant_id,
            code, version, coding_scheme_code, source, description,
            modified_by, performed_by, change_reason_code, change_commentary
        ) values (
            p_target_tenant_id,
            r.code, 0, r.coding_scheme_code, r.source, r.description,
            coalesce(ores_iam_current_service_fn(), current_user), current_user, 'system.external_data_import',
            'Imported from DQ dataset: ' || v_dataset_name
        )
        returning version into v_new_version;

        if v_new_version = 1 then
            v_inserted := v_inserted + 1;
        else
            v_updated := v_updated + 1;
        end if;
    end loop;

    return query
    select 'inserted'::text, v_inserted
    where v_inserted > 0
    union all select 'updated'::text, v_updated
    where v_updated > 0
    union all select 'skipped'::text, v_skipped
    where v_skipped > 0
    union all select 'deleted'::text, v_deleted
    where v_deleted > 0;
end;
$$ language plpgsql security definer set search_path = public, pg_temp;

-- =============================================================================
-- Reporting Regimes
-- =============================================================================

-- compass:except(entity_writes/sql_writer) expires=2027-05-18 approver=marco reason=predates the check
create or replace function ores_refdata_publish_reporting_regimes_from_dq_fn(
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
    v_inserted bigint := 0;
    v_updated bigint := 0;
    v_skipped bigint := 0;
    v_deleted bigint := 0;
    v_dataset_name text;
    r record;
    v_exists boolean;
    v_new_version integer;
begin
    -- A publish is an upsert by design: it replaces the row it finds.
    -- Stating version 0 asserts the row does not exist, so the publish
    -- asks for the version replace the store grants a bulk writer.
    perform ores_utility_allow_version_replace_fn();
    select name into v_dataset_name
    from ores_dq_datasets_tbl
    where id = p_dataset_id
      and valid_to = ores_utility_infinity_timestamp_fn();

    if v_dataset_name is null then
        raise exception 'Dataset not found: %', p_dataset_id;
    end if;

    if p_mode not in ('upsert', 'insert_only', 'replace_all') then
        raise exception 'Invalid mode: %. Use upsert, insert_only, or replace_all', p_mode;
    end if;

    if p_mode = 'replace_all' then
        update ores_refdata_reporting_regimes_tbl
        set valid_to = current_timestamp
        where valid_to = ores_utility_infinity_timestamp_fn();

        get diagnostics v_deleted = row_count;
    end if;

    for r in
        select
            dq.code,
            dq.coding_scheme_code,
            dq.source,
            dq.description
        from ores_dq_reporting_regimes_artefact_tbl dq
        where dq.dataset_id = p_dataset_id
          and dq.tenant_id = ores_utility_system_tenant_id_fn()
    loop
        select exists (
            select 1 from ores_refdata_reporting_regimes_tbl existing
            where existing.code = r.code
              and existing.coding_scheme_code = r.coding_scheme_code
              and existing.valid_to = ores_utility_infinity_timestamp_fn()
        ) into v_exists;

        if p_mode = 'insert_only' and v_exists then
            v_skipped := v_skipped + 1;
            continue;
        end if;

        insert into ores_refdata_reporting_regimes_tbl (
            tenant_id,
            code, version, coding_scheme_code, source, description,
            modified_by, performed_by, change_reason_code, change_commentary
        ) values (
            p_target_tenant_id,
            r.code, 0, r.coding_scheme_code, r.source, r.description,
            coalesce(ores_iam_current_service_fn(), current_user), current_user, 'system.external_data_import',
            'Imported from DQ dataset: ' || v_dataset_name
        )
        returning version into v_new_version;

        if v_new_version = 1 then
            v_inserted := v_inserted + 1;
        else
            v_updated := v_updated + 1;
        end if;
    end loop;

    return query
    select 'inserted'::text, v_inserted
    where v_inserted > 0
    union all select 'updated'::text, v_updated
    where v_updated > 0
    union all select 'skipped'::text, v_skipped
    where v_skipped > 0
    union all select 'deleted'::text, v_deleted
    where v_deleted > 0;
end;
$$ language plpgsql security definer set search_path = public, pg_temp;

-- =============================================================================
-- Supervisory Bodies
-- =============================================================================

-- compass:except(entity_writes/sql_writer) expires=2027-05-18 approver=marco reason=predates the check
create or replace function ores_refdata_publish_supervisory_bodies_from_dq_fn(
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
    v_inserted bigint := 0;
    v_updated bigint := 0;
    v_skipped bigint := 0;
    v_deleted bigint := 0;
    v_dataset_name text;
    r record;
    v_exists boolean;
    v_new_version integer;
begin
    -- A publish is an upsert by design: it replaces the row it finds.
    -- Stating version 0 asserts the row does not exist, so the publish
    -- asks for the version replace the store grants a bulk writer.
    perform ores_utility_allow_version_replace_fn();
    select name into v_dataset_name
    from ores_dq_datasets_tbl
    where id = p_dataset_id
      and valid_to = ores_utility_infinity_timestamp_fn();

    if v_dataset_name is null then
        raise exception 'Dataset not found: %', p_dataset_id;
    end if;

    if p_mode not in ('upsert', 'insert_only', 'replace_all') then
        raise exception 'Invalid mode: %. Use upsert, insert_only, or replace_all', p_mode;
    end if;

    if p_mode = 'replace_all' then
        update ores_refdata_supervisory_bodies_tbl
        set valid_to = current_timestamp
        where valid_to = ores_utility_infinity_timestamp_fn();

        get diagnostics v_deleted = row_count;
    end if;

    for r in
        select
            dq.code,
            dq.coding_scheme_code,
            dq.source,
            dq.description
        from ores_dq_supervisory_bodies_artefact_tbl dq
        where dq.dataset_id = p_dataset_id
          and dq.tenant_id = ores_utility_system_tenant_id_fn()
    loop
        select exists (
            select 1 from ores_refdata_supervisory_bodies_tbl existing
            where existing.code = r.code
              and existing.coding_scheme_code = r.coding_scheme_code
              and existing.valid_to = ores_utility_infinity_timestamp_fn()
        ) into v_exists;

        if p_mode = 'insert_only' and v_exists then
            v_skipped := v_skipped + 1;
            continue;
        end if;

        insert into ores_refdata_supervisory_bodies_tbl (
            tenant_id,
            code, version, coding_scheme_code, source, description,
            modified_by, performed_by, change_reason_code, change_commentary
        ) values (
            p_target_tenant_id,
            r.code, 0, r.coding_scheme_code, r.source, r.description,
            coalesce(ores_iam_current_service_fn(), current_user), current_user, 'system.external_data_import',
            'Imported from DQ dataset: ' || v_dataset_name
        )
        returning version into v_new_version;

        if v_new_version = 1 then
            v_inserted := v_inserted + 1;
        else
            v_updated := v_updated + 1;
        end if;
    end loop;

    return query
    select 'inserted'::text, v_inserted
    where v_inserted > 0
    union all select 'updated'::text, v_updated
    where v_updated > 0
    union all select 'skipped'::text, v_skipped
    where v_skipped > 0
    union all select 'deleted'::text, v_deleted
    where v_deleted > 0;
end;
$$ language plpgsql security definer set search_path = public, pg_temp;

-- =============================================================================
-- Counterparty Aliases
-- =============================================================================

/**
 * Publishes counterparty aliases from a DQ dataset into a tenant.
 *
 * An alias is a name a source system uses for a counterparty, such as the
 * CPTY_A an ORE document puts in its envelope. The staging row names the
 * counterparty by LEI, because a counterparty's id differs from tenant to
 * tenant: the alias is written as an identifier, under the row's scheme, of
 * the counterparty that holds that LEI in the target tenant. A name already
 * held, and a LEI the tenant holds no counterparty for, are skipped. A publish
 * only inserts: it never changes an alias the tenant already holds, whatever
 * the mode.
 */
-- compass:except(entity_writes/sql_writer) expires=2027-05-18 approver=marco reason=predates the check
create or replace function ores_refdata_publish_counterparty_aliases_from_dq_fn(
    p_dataset_id uuid,
    p_target_tenant_id uuid,
    p_mode text default 'upsert',
    p_params jsonb default '{}'::jsonb
)
returns table (action text, record_count bigint) as $$
declare
    v_dataset_name text;
    v_staged bigint;
    v_inserted bigint;
begin
    select name into v_dataset_name
    from ores_dq_datasets_tbl
    where id = p_dataset_id
      and valid_to = ores_utility_infinity_timestamp_fn();

    if v_dataset_name is null then
        raise exception 'Dataset not found: %', p_dataset_id;
    end if;

    select count(*) into v_staged
    from ores_dq_counterparty_identifiers_artefact_tbl
    where dataset_id = p_dataset_id;

    insert into ores_refdata_counterparty_identifiers_tbl (
        tenant_id, id, version, counterparty_id, id_scheme, id_value, description,
        modified_by, performed_by, change_reason_code, change_commentary
    )
    select distinct on (a.id_scheme, a.id_value)
        p_target_tenant_id, gen_random_uuid(), 0, ci.counterparty_id, a.id_scheme,
        a.id_value, a.description,
        coalesce(ores_iam_current_service_fn(), current_user), current_user,
        'system.external_data_import', 'Imported from DQ dataset: ' || v_dataset_name
    from ores_dq_counterparty_identifiers_artefact_tbl a
    join ores_refdata_counterparty_identifiers_tbl ci
      on ci.tenant_id = p_target_tenant_id
     and ci.id_scheme = 'LEI'
     and ci.id_value = a.lei
     and ci.valid_to = ores_utility_infinity_timestamp_fn()
    where a.dataset_id = p_dataset_id
      and not exists (
        select 1 from ores_refdata_counterparty_identifiers_tbl o
        where o.tenant_id = p_target_tenant_id
          and o.id_scheme = a.id_scheme
          and o.id_value = a.id_value
          and o.valid_to = ores_utility_infinity_timestamp_fn())
    order by a.id_scheme, a.id_value, ci.counterparty_id;

    get diagnostics v_inserted = row_count;

    return query
    select 'inserted'::text, v_inserted
    where v_inserted > 0
    union all select 'skipped'::text, v_staged - v_inserted
    where v_staged - v_inserted > 0;
end;
$$ language plpgsql security definer set search_path = public, pg_temp;

-- =============================================================================
-- Netting Agreements, Netting Sets, CSAs and Netting Set Aliases
-- =============================================================================

/**
 * The party a party-scoped publish writes for.
 *
 * The party named by the publish parameters, which must be an active party of
 * the target tenant, else the tenant's root party: the one with no parent that
 * is not the system party. The system tenant has no root party of its own, so
 * a publish into it that finds none writes for its system party. Null when no
 * party is named and any other tenant holds no root party, as while a tenant is
 * provisioned before its party exists.
 */
create or replace function ores_refdata_publish_target_party_fn(
    p_target_tenant_id uuid,
    p_params jsonb
)
returns uuid as $$
declare
    v_named text := p_params ->> 'party_id';
    v_party_id uuid;
begin
    if v_named is null then
        select id into v_party_id
        from ores_refdata_parties_tbl
        where tenant_id = p_target_tenant_id
          and parent_party_id is null
          and party_category <> 'System'
          and valid_to = ores_utility_infinity_timestamp_fn()
        order by id
        limit 1;
        if v_party_id is null and p_target_tenant_id = ores_utility_system_tenant_id_fn() then
            select s.id into v_party_id
            from ores_refdata_read_system_party_fn(p_target_tenant_id) s;
        end if;
        return v_party_id;
    end if;

    select id into v_party_id
    from ores_refdata_parties_tbl
    where tenant_id = p_target_tenant_id
      and id::text = v_named
      and valid_to = ores_utility_infinity_timestamp_fn();

    if v_party_id is null then
        raise exception 'Invalid party_id: %. No active party of tenant % has this id.',
            v_named, p_target_tenant_id
            using errcode = '23503';
    end if;
    return v_party_id;
end;
$$ language plpgsql stable security definer set search_path = public, pg_temp;

/**
 * Publishes netting agreements from a DQ dataset to a party.
 *
 * Each staged agreement is written between the target party and the
 * counterparty that holds the staged LEI in the target tenant. An agreement
 * whose number the target party already holds, and one whose LEI names no
 * counterparty, are skipped. A publish only inserts.
 */
-- compass:except(entity_writes/sql_writer) expires=2027-05-18 approver=marco reason=predates the check
create or replace function ores_refdata_publish_netting_agreements_from_dq_fn(
    p_dataset_id uuid,
    p_target_tenant_id uuid,
    p_mode text default 'upsert',
    p_params jsonb default '{}'::jsonb
)
returns table (action text, record_count bigint) as $$
declare
    v_dataset_name text;
    v_party_id uuid;
    v_staged bigint;
    v_inserted bigint;
begin
    select name into v_dataset_name
    from ores_dq_datasets_tbl
    where id = p_dataset_id
      and valid_to = ores_utility_infinity_timestamp_fn();

    if v_dataset_name is null then
        raise exception 'Dataset not found: %', p_dataset_id;
    end if;

    v_party_id := ores_refdata_publish_target_party_fn(p_target_tenant_id, p_params);
    if v_party_id is null then
        return query select 'skipped_no_party'::text, 0::bigint;
        return;
    end if;

    select count(*) into v_staged
    from ores_dq_netting_agreements_artefact_tbl
    where dataset_id = p_dataset_id;

    insert into ores_refdata_netting_agreements_tbl (
        tenant_id, id, version, agreement_number, party_id, counterparty_id,
        agreement_type, governing_law, description,
        modified_by, performed_by, change_reason_code, change_commentary
    )
    select distinct on (a.agreement_number)
        p_target_tenant_id, gen_random_uuid(), 0, a.agreement_number, v_party_id,
        ci.counterparty_id, a.agreement_type, a.governing_law, a.description,
        coalesce(ores_iam_current_service_fn(), current_user), current_user,
        'system.external_data_import', 'Imported from DQ dataset: ' || v_dataset_name
    from ores_dq_netting_agreements_artefact_tbl a
    join ores_refdata_counterparty_identifiers_tbl ci
      on ci.tenant_id = p_target_tenant_id
     and ci.id_scheme = 'LEI'
     and ci.id_value = a.counterparty_lei
     and ci.valid_to = ores_utility_infinity_timestamp_fn()
    where a.dataset_id = p_dataset_id
      and not exists (
        select 1 from ores_refdata_netting_agreements_tbl o
        where o.tenant_id = p_target_tenant_id
          and o.party_id = v_party_id
          and o.agreement_number = a.agreement_number
          and o.valid_to = ores_utility_infinity_timestamp_fn())
    order by a.agreement_number, ci.counterparty_id;

    get diagnostics v_inserted = row_count;

    return query
    select 'inserted'::text, v_inserted
    where v_inserted > 0
    union all select 'skipped'::text, v_staged - v_inserted
    where v_staged - v_inserted > 0;
end;
$$ language plpgsql security definer set search_path = public, pg_temp;

/**
 * Publishes netting sets from a DQ dataset to a party.
 *
 * A staged set is written for the target party. A set opened under an
 * agreement takes the agreement's counterparty; the agreement is found by
 * number among the party's agreements. A set with no agreement takes the
 * counterparty holding its staged LEI, if it names one. A set whose code the
 * target party already holds, and one whose agreement or LEI does not resolve,
 * are skipped. A publish only inserts.
 *
 * Agreement numbers and set codes are unique within a party, so a set looks
 * its agreement up among the target party's only. A set must share its
 * agreement's party, so an agreement of another party leaves the set
 * unresolved rather than refused.
 */
-- compass:except(entity_writes/sql_writer) expires=2027-05-18 approver=marco reason=predates the check
create or replace function ores_refdata_publish_netting_sets_from_dq_fn(
    p_dataset_id uuid,
    p_target_tenant_id uuid,
    p_mode text default 'upsert',
    p_params jsonb default '{}'::jsonb
)
returns table (action text, record_count bigint) as $$
declare
    v_dataset_name text;
    v_party_id uuid;
    v_staged bigint;
    v_inserted bigint;
begin
    select name into v_dataset_name
    from ores_dq_datasets_tbl
    where id = p_dataset_id
      and valid_to = ores_utility_infinity_timestamp_fn();

    if v_dataset_name is null then
        raise exception 'Dataset not found: %', p_dataset_id;
    end if;

    v_party_id := ores_refdata_publish_target_party_fn(p_target_tenant_id, p_params);
    if v_party_id is null then
        return query select 'skipped_no_party'::text, 0::bigint;
        return;
    end if;

    select count(*) into v_staged
    from ores_dq_netting_sets_artefact_tbl
    where dataset_id = p_dataset_id;

    insert into ores_refdata_netting_sets_tbl (
        tenant_id, id, version, code, netting_agreement_id, counterparty_id, party_id,
        call_type, initial_margin_type, risk_weight, description,
        modified_by, performed_by, change_reason_code, change_commentary
    )
    select distinct on (s.code)
        p_target_tenant_id, gen_random_uuid(), 0, s.code, ag.id,
        coalesce(ag.counterparty_id, ci.counterparty_id), v_party_id,
        s.call_type, s.initial_margin_type, s.risk_weight, s.description,
        coalesce(ores_iam_current_service_fn(), current_user), current_user,
        'system.external_data_import', 'Imported from DQ dataset: ' || v_dataset_name
    from ores_dq_netting_sets_artefact_tbl s
    left join ores_refdata_netting_agreements_tbl ag
      on ag.tenant_id = p_target_tenant_id
     and ag.party_id = v_party_id
     and ag.agreement_number = s.agreement_number
     and ag.valid_to = ores_utility_infinity_timestamp_fn()
    left join ores_refdata_counterparty_identifiers_tbl ci
      on ci.tenant_id = p_target_tenant_id
     and ci.id_scheme = 'LEI'
     and ci.id_value = s.counterparty_lei
     and ci.valid_to = ores_utility_infinity_timestamp_fn()
    where s.dataset_id = p_dataset_id
      and (s.agreement_number is null or ag.id is not null)
      and (s.counterparty_lei is null or ci.counterparty_id is not null)
      and not exists (
        select 1 from ores_refdata_netting_sets_tbl o
        where o.tenant_id = p_target_tenant_id
          and o.party_id = v_party_id
          and o.code = s.code
          and o.valid_to = ores_utility_infinity_timestamp_fn())
    order by s.code, ci.counterparty_id;

    get diagnostics v_inserted = row_count;

    return query
    select 'inserted'::text, v_inserted
    where v_inserted > 0
    union all select 'skipped'::text, v_staged - v_inserted
    where v_staged - v_inserted > 0;
end;
$$ language plpgsql security definer set search_path = public, pg_temp;

/**
 * Publishes CSAs from a DQ dataset to a party.
 *
 * Each staged CSA is written for the netting set holding its code in the
 * target party, with its eligible currencies in the staged order. A set that
 * already holds a CSA, and a code that names no set of the party, are
 * skipped. A publish only inserts.
 */
-- compass:except(entity_writes/sql_writer) expires=2027-05-18 approver=marco reason=predates the check
create or replace function ores_refdata_publish_csas_from_dq_fn(
    p_dataset_id uuid,
    p_target_tenant_id uuid,
    p_mode text default 'upsert',
    p_params jsonb default '{}'::jsonb
)
returns table (action text, record_count bigint) as $$
declare
    v_dataset_name text;
    v_modified_by text := coalesce(ores_iam_current_service_fn(), current_user);
    v_commentary text;
    v_party_id uuid;
    v_staged bigint;
    v_inserted bigint;
begin
    select name into v_dataset_name
    from ores_dq_datasets_tbl
    where id = p_dataset_id
      and valid_to = ores_utility_infinity_timestamp_fn();

    if v_dataset_name is null then
        raise exception 'Dataset not found: %', p_dataset_id;
    end if;
    v_commentary := 'Imported from DQ dataset: ' || v_dataset_name;

    v_party_id := ores_refdata_publish_target_party_fn(p_target_tenant_id, p_params);
    if v_party_id is null then
        return query select 'skipped_no_party'::text, 0::bigint;
        return;
    end if;

    select count(*) into v_staged
    from ores_dq_csas_artefact_tbl
    where dataset_id = p_dataset_id;

    -- The CSAs and their eligible currencies are written in two statements. The
    -- sub-statements of one WITH run on one snapshot in no set order, so a
    -- currency's insert trigger could look for its CSA before the CSA was
    -- written, and the publish failed now and then with "No active CSA found".
    drop table if exists t_staged_csas;
    create temporary table t_staged_csas on commit drop as
        select gen_random_uuid() as csa_id, ns.id as netting_set_id, c.*
        from ores_dq_csas_artefact_tbl c
        join ores_refdata_netting_sets_tbl ns
          on ns.tenant_id = p_target_tenant_id
         and ns.party_id = v_party_id
         and ns.code = c.netting_set_code
         and ns.valid_to = ores_utility_infinity_timestamp_fn()
        where c.dataset_id = p_dataset_id
          and not exists (
            select 1 from ores_refdata_csas_tbl o
            where o.tenant_id = p_target_tenant_id
              and o.netting_set_id = ns.id
              and o.valid_to = ores_utility_infinity_timestamp_fn());

    insert into ores_refdata_csas_tbl (
        tenant_id, id, version, netting_set_id, party_id, is_active, bilateral, csa_currency,
        index_name, threshold_pay, threshold_receive, minimum_transfer_amount_pay,
        minimum_transfer_amount_receive, independent_amount_held,
        independent_amount_type, call_frequency, post_frequency, margin_period_of_risk,
        collateral_compounding_spread_receive, collateral_compounding_spread_pay,
        apply_initial_margin, initial_margin_type, calculate_im_amount,
        calculate_vm_amount, non_exempt_im_regulations,
        modified_by, performed_by, change_reason_code, change_commentary
    )
    select p_target_tenant_id, s.csa_id, 0, s.netting_set_id, v_party_id, s.is_active, s.bilateral,
        s.csa_currency, s.index_name, s.threshold_pay, s.threshold_receive,
        s.minimum_transfer_amount_pay, s.minimum_transfer_amount_receive,
        s.independent_amount_held, s.independent_amount_type, s.call_frequency,
        s.post_frequency, s.margin_period_of_risk,
        s.collateral_compounding_spread_receive, s.collateral_compounding_spread_pay,
        s.apply_initial_margin, s.initial_margin_type, s.calculate_im_amount,
        s.calculate_vm_amount, s.non_exempt_im_regulations,
        v_modified_by, current_user, 'system.external_data_import', v_commentary
    from t_staged_csas s;

    get diagnostics v_inserted = row_count;

    insert into ores_refdata_csa_eligible_currencies_tbl (
        tenant_id, id, version, csa_id, currency_code, position,
        modified_by, performed_by, change_reason_code, change_commentary
    )
    select p_target_tenant_id, gen_random_uuid(), 0, s.csa_id, trim(e.currency_code),
        (e.ordinal - 1)::integer,
        v_modified_by, current_user, 'system.external_data_import', v_commentary
    from t_staged_csas s
    cross join lateral unnest(string_to_array(s.eligible_currencies, ','))
        with ordinality as e(currency_code, ordinal)
    where trim(e.currency_code) <> '';

    return query
    select 'inserted'::text, v_inserted
    where v_inserted > 0
    union all select 'skipped'::text, v_staged - v_inserted
    where v_staged - v_inserted > 0;
end;
$$ language plpgsql security definer set search_path = public, pg_temp;

/**
 * Publishes netting set aliases from a DQ dataset to a party.
 *
 * Each alias is written, under its scheme, as an identifier of the netting set
 * holding the staged code in the target party. A name the party already holds,
 * and a code that names no set of the party, are skipped. A publish only
 * inserts.
 */
-- compass:except(entity_writes/sql_writer) expires=2027-05-18 approver=marco reason=predates the check
create or replace function ores_refdata_publish_netting_set_aliases_from_dq_fn(
    p_dataset_id uuid,
    p_target_tenant_id uuid,
    p_mode text default 'upsert',
    p_params jsonb default '{}'::jsonb
)
returns table (action text, record_count bigint) as $$
declare
    v_dataset_name text;
    v_party_id uuid;
    v_staged bigint;
    v_inserted bigint;
begin
    select name into v_dataset_name
    from ores_dq_datasets_tbl
    where id = p_dataset_id
      and valid_to = ores_utility_infinity_timestamp_fn();

    if v_dataset_name is null then
        raise exception 'Dataset not found: %', p_dataset_id;
    end if;

    v_party_id := ores_refdata_publish_target_party_fn(p_target_tenant_id, p_params);
    if v_party_id is null then
        return query select 'skipped_no_party'::text, 0::bigint;
        return;
    end if;

    select count(*) into v_staged
    from ores_dq_netting_set_identifiers_artefact_tbl
    where dataset_id = p_dataset_id;

    insert into ores_refdata_netting_set_identifiers_tbl (
        tenant_id, id, version, netting_set_id, party_id, id_scheme, id_value, description,
        modified_by, performed_by, change_reason_code, change_commentary
    )
    select distinct on (a.id_scheme, a.id_value)
        p_target_tenant_id, gen_random_uuid(), 0, ns.id, v_party_id, a.id_scheme,
        a.id_value, a.description,
        coalesce(ores_iam_current_service_fn(), current_user), current_user,
        'system.external_data_import', 'Imported from DQ dataset: ' || v_dataset_name
    from ores_dq_netting_set_identifiers_artefact_tbl a
    join ores_refdata_netting_sets_tbl ns
      on ns.tenant_id = p_target_tenant_id
     and ns.party_id = v_party_id
     and ns.code = a.netting_set_code
     and ns.valid_to = ores_utility_infinity_timestamp_fn()
    where a.dataset_id = p_dataset_id
      and not exists (
        select 1 from ores_refdata_netting_set_identifiers_tbl o
        where o.tenant_id = p_target_tenant_id
          and o.party_id = v_party_id
          and o.id_scheme = a.id_scheme
          and o.id_value = a.id_value
          and o.valid_to = ores_utility_infinity_timestamp_fn())
    order by a.id_scheme, a.id_value, ns.id;

    get diagnostics v_inserted = row_count;

    return query
    select 'inserted'::text, v_inserted
    where v_inserted > 0
    union all select 'skipped'::text, v_staged - v_inserted
    where v_staged - v_inserted > 0;
end;
$$ language plpgsql security definer set search_path = public, pg_temp;

-- =============================================================================
-- Sandbox Portfolios
-- =============================================================================

/**
 * Publishes the portfolios of a sample sandbox from a DQ dataset to a party.
 *
 * The publish opens one sandbox for the target party, named after the dataset
 * and the party, and writes each staged portfolio as a root portfolio of that
 * sandbox under its staged name. The sandbox is anchored at the party's
 * official top portfolio (the one named by the anchor_portfolio_name
 * parameter, else Global Portfolio, else the first by name), shared with
 * everyone who may read the anchor, and owned by the account of the actor
 * that publishes, else the tenant's administrator (a TenantAdmin, else a
 * SuperAdmin account). The owner is granted the right to open sandboxes at the
 * anchor. The staged id and parent are not used: a portfolio a document
 * names by its name needs no place in a tree, and a sandbox's roots have no
 * parent. A name the sandbox already holds is skipped, so a repeat publish
 * adds nothing. A publish only inserts.
 *
 * The publish does nothing, and says why, when no owner can be found or the
 * party holds no official portfolio to anchor at.
 */
-- compass:except(entity_writes/sql_writer) expires=2027-05-18 approver=marco reason=predates the check
create or replace function ores_refdata_publish_sandbox_portfolios_from_dq_fn(
    p_dataset_id uuid,
    p_target_tenant_id uuid,
    p_mode text default 'upsert',
    p_params jsonb default '{}'::jsonb
)
returns table (action text, record_count bigint) as $$
declare
    v_dataset_name text;
    v_party_id uuid;
    v_party_code text;
    v_anchor_id uuid;
    v_owner_id uuid;
    v_sandbox_id uuid;
    v_sandbox_name text;
    v_actor text;
    v_staged bigint;
    v_to_insert bigint;
    v_inserted bigint;
begin
    select name into v_dataset_name
    from ores_dq_datasets_tbl
    where id = p_dataset_id
      and valid_to = ores_utility_infinity_timestamp_fn();

    if v_dataset_name is null then
        raise exception 'Dataset not found: %', p_dataset_id;
    end if;

    v_party_id := ores_refdata_publish_target_party_fn(p_target_tenant_id, p_params);
    if v_party_id is null then
        return query select 'skipped_no_party'::text, 0::bigint;
        return;
    end if;

    select count(*) into v_staged
    from ores_dq_portfolios_artefact_tbl
    where dataset_id = p_dataset_id;

    select count(distinct s.name) into v_to_insert
    from ores_dq_portfolios_artefact_tbl s
    where s.dataset_id = p_dataset_id
      and not exists (
        select 1 from ores_refdata_portfolios_tbl o
        where o.tenant_id = p_target_tenant_id
          and o.party_id = v_party_id
          and o.name = s.name
          and o.valid_to = ores_utility_infinity_timestamp_fn());
    if v_to_insert = 0 then
        return query select 'skipped'::text, v_staged where v_staged > 0;
        return;
    end if;

    v_owner_id := ores_refdata_actor_account_id_fn(p_target_tenant_id);
    if v_owner_id is null then
        select a.id into v_owner_id
        from ores_iam_account_roles_tbl ar
        join ores_iam_roles_tbl r
          on r.id = ar.role_id and r.valid_to = ores_utility_infinity_timestamp_fn()
        join ores_iam_accounts_tbl a
          on a.id = ar.account_id and a.valid_to = ores_utility_infinity_timestamp_fn()
        where a.tenant_id = p_target_tenant_id
          and a.account_type = 'user'
          and ar.valid_to = ores_utility_infinity_timestamp_fn()
          and r.name in ('TenantAdmin', 'SuperAdmin')
        order by (r.name = 'TenantAdmin') desc, a.username
        limit 1;
    end if;
    if v_owner_id is null then
        return query select 'skipped_no_owner'::text, 0::bigint;
        return;
    end if;
    v_actor := coalesce(ores_iam_current_service_fn(), current_user);

    select short_code into v_party_code
    from ores_refdata_parties_tbl
    where tenant_id = p_target_tenant_id
      and id = v_party_id
      and valid_to = ores_utility_infinity_timestamp_fn();
    if v_party_code is null then
        return query select 'skipped_no_party'::text, 0::bigint;
        return;
    end if;

    select id into v_anchor_id
    from ores_refdata_portfolios_tbl
    where tenant_id = p_target_tenant_id
      and party_id = v_party_id
      and parent_portfolio_id is null
      and sandbox_id is null
      and valid_to = ores_utility_infinity_timestamp_fn()
    order by (name = coalesce(p_params ->> 'anchor_portfolio_name', 'Global Portfolio')) desc,
             name
    limit 1;
    if v_anchor_id is null then
        return query select 'skipped_no_anchor'::text, 0::bigint;
        return;
    end if;

    v_sandbox_name := v_dataset_name || ' (' || v_party_code || ')';

    select id into v_sandbox_id
    from ores_refdata_sandboxes_tbl
    where tenant_id = p_target_tenant_id
      and name = v_sandbox_name
      and valid_to = ores_utility_infinity_timestamp_fn();

    if v_sandbox_id is null then
        if not exists (
            select 1 from ores_refdata_portfolio_rights_tbl
            where tenant_id = p_target_tenant_id
              and account_id = v_owner_id
              and portfolio_id = v_anchor_id
              and right_code = 'open_sandbox'
              and valid_to = ores_utility_infinity_timestamp_fn()
        ) then
            insert into ores_refdata_portfolio_rights_tbl (
                tenant_id, id, version, account_id, portfolio_id, right_code,
                modified_by, performed_by, change_reason_code, change_commentary
            ) values (
                p_target_tenant_id, gen_random_uuid(), 0, v_owner_id, v_anchor_id, 'open_sandbox',
                v_actor, current_user,
                'system.external_data_import', 'Imported from DQ dataset: ' || v_dataset_name
            );
        end if;

        v_sandbox_id := gen_random_uuid();
        insert into ores_refdata_sandboxes_tbl (
            tenant_id, id, version, name, purpose, anchor_portfolio_id, owner_account_id,
            visibility, status, review_date, description,
            modified_by, performed_by, change_reason_code, change_commentary
        ) values (
            p_target_tenant_id, v_sandbox_id, 0, v_sandbox_name, 'sample', v_anchor_id, v_owner_id,
            'shared', 'open', current_date + 365,
            'Sample data from the ORE examples. Imports of the samples land here, apart from the official portfolios.',
            v_actor, current_user,
            'system.external_data_import', 'Imported from DQ dataset: ' || v_dataset_name
        );
    end if;

    insert into ores_refdata_portfolios_tbl (
        tenant_id, id, version, party_id, name, parent_portfolio_id, owner_unit_id,
        purpose_type, aggregation_ccy, is_virtual, status, sandbox_id,
        modified_by, performed_by, change_reason_code, change_commentary
    )
    select distinct on (s.name)
        p_target_tenant_id, gen_random_uuid(), 0, v_party_id, s.name, null, null,
        s.purpose_type, s.aggregation_ccy, s.is_virtual, 'Active', v_sandbox_id,
        v_actor, current_user,
        'system.external_data_import', 'Imported from DQ dataset: ' || v_dataset_name
    from ores_dq_portfolios_artefact_tbl s
    where s.dataset_id = p_dataset_id
      and not exists (
        select 1 from ores_refdata_portfolios_tbl o
        where o.tenant_id = p_target_tenant_id
          and o.party_id = v_party_id
          and o.name = s.name
          and o.valid_to = ores_utility_infinity_timestamp_fn())
    order by s.name;

    get diagnostics v_inserted = row_count;

    return query
    select 'inserted'::text, v_inserted
    where v_inserted > 0
    union all select 'skipped'::text, v_staged - v_inserted
    where v_staged - v_inserted > 0;
end;
$$ language plpgsql security definer set search_path = public, pg_temp;

-- =============================================================================
-- LEI Counterparties
-- =============================================================================

-- compass:except(entity_writes/sql_writer) expires=2027-05-18 approver=marco reason=predates the check
create or replace function ores_refdata_publish_lei_counterparties_from_dq_fn(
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
    v_inserted_counterparties bigint := 0;
    v_inserted_identifiers bigint := 0;
    v_inserted_bic_identifiers bigint := 0;
    v_dataset_name text;
    v_dataset_code text;
    v_entity_dataset_code text;
    v_relationship_dataset_code text;
    v_entity_dataset_id uuid;
    v_rel_dataset_id uuid;
    v_bic_dataset_id uuid;
begin
    -- A publish is an upsert by design: it replaces the row it finds.
    -- Stating version 0 asserts the row does not exist, so the publish
    -- asks for the version replace the store grants a bulk writer.
    perform ores_utility_allow_version_replace_fn();
    select name, code into v_dataset_name, v_dataset_code
    from ores_dq_datasets_tbl
    where id = p_dataset_id
      and valid_to = ores_utility_infinity_timestamp_fn();

    if v_dataset_name is null then
        raise exception 'Dataset not found: %', p_dataset_id;
    end if;

    -- See ores_refdata_publish_lei_parties_from_dq_fn for why the
    -- sibling entity/relationship dataset codes are derived from this
    -- dataset's own code rather than hardcoded to the 'gleif.' family.
    v_entity_dataset_code := coalesce(
        p_params ->> 'entity_dataset_code',
        replace(v_dataset_code, 'lei_counterparties', 'lei_entities'));
    v_relationship_dataset_code := coalesce(
        p_params ->> 'relationship_dataset_code',
        replace(v_dataset_code, 'lei_counterparties', 'lei_relationships'));

    select id into v_entity_dataset_id
    from ores_dq_datasets_tbl
    where code = v_entity_dataset_code
      and valid_to = ores_utility_infinity_timestamp_fn();

    select id into v_rel_dataset_id
    from ores_dq_datasets_tbl
    where code = v_relationship_dataset_code
      and valid_to = ores_utility_infinity_timestamp_fn();

    select id into v_bic_dataset_id
    from ores_dq_datasets_tbl
    where code = 'gleif.lei_bic'
      and valid_to = ores_utility_infinity_timestamp_fn();

    if v_entity_dataset_id is null or v_rel_dataset_id is null then
        raise exception 'LEI dataset not found for: % / %', v_entity_dataset_code, v_relationship_dataset_code;
    end if;

    -- Explicit drop, not just ON COMMIT DROP: this function may be
    -- called more than once within a single enclosing transaction
    -- (e.g. a multi-party orchestrator), so the temp table from a
    -- prior call in the same transaction must not collide.
    drop table if exists lei_counterparty_uuid_map;
    create temp table lei_counterparty_uuid_map (
        lei text primary key,
        counterparty_uuid uuid not null default gen_random_uuid(),
        parent_lei text null,
        depth int not null default 0,
        entity_legal_name text not null,
        entity_legal_address_country text not null,
        entity_entity_status text not null,
        entity_transliterated_name_1 text null,
        short_code text not null default ''
    ) on commit drop;

    insert into lei_counterparty_uuid_map (lei, entity_legal_name, entity_legal_address_country, entity_entity_status, entity_transliterated_name_1)
    select distinct on (e.lei)
        e.lei,
        e.entity_legal_name,
        e.entity_legal_address_country,
        e.entity_entity_status,
        e.entity_transliterated_name_1
    from ores_dq_lei_entities_artefact_tbl e
    where e.dataset_id = v_entity_dataset_id
    order by e.lei;

    -- A tenant may already hold some of these counterparties, from this
    -- dataset or another: a second dataset adds the LEIs the tenant lacks
    -- and leaves the rest alone. A parent is linked whether this run writes
    -- it or the tenant already holds it.
    delete from lei_counterparty_uuid_map m
    using ores_refdata_counterparty_identifiers_tbl ci
    where ci.tenant_id = p_target_tenant_id
      and ci.id_scheme = 'LEI'
      and ci.id_value = m.lei
      and ci.valid_to = ores_utility_infinity_timestamp_fn();

    if not exists (select 1 from lei_counterparty_uuid_map) then
        raise notice 'Target tenant already has every LEI counterparty, skipping.';
        return query select 'skipped'::text, 0::bigint;
        return;
    end if;

    update lei_counterparty_uuid_map m
    set parent_lei = r.relationship_end_node_node_id
    from ores_dq_lei_relationships_artefact_tbl r
    where r.relationship_start_node_node_id = m.lei
      and r.relationship_relationship_type = 'IS_DIRECTLY_CONSOLIDATED_BY'
      and r.relationship_relationship_status = 'ACTIVE'
      and r.dataset_id = v_rel_dataset_id
      and (exists (select 1 from lei_counterparty_uuid_map p
                   where p.lei = r.relationship_end_node_node_id)
           or exists (select 1 from ores_refdata_counterparty_identifiers_tbl ci
                      where ci.tenant_id = p_target_tenant_id
                        and ci.id_scheme = 'LEI'
                        and ci.id_value = r.relationship_end_node_node_id
                        and ci.valid_to = ores_utility_infinity_timestamp_fn()));

    declare
        v_changed boolean := true;
    begin
        while v_changed loop
            update lei_counterparty_uuid_map child
            set depth = parent.depth + 1
            from lei_counterparty_uuid_map parent
            where child.parent_lei = parent.lei
              and child.depth <= parent.depth;
            v_changed := found;
        end loop;
    end;

    update lei_counterparty_uuid_map m
    set short_code = sub.resolved_code
    from (
        select lei,
            case when cnt > 1 then base_code || rn::text
                 else base_code end as resolved_code
        from (
            select lei,
                ores_utility_generate_short_code_fn(
                    entity_legal_name, entity_transliterated_name_1, lei) as base_code,
                row_number() over (
                    partition by ores_utility_generate_short_code_fn(
                        entity_legal_name, entity_transliterated_name_1, lei)
                    order by lei) as rn,
                count(*) over (
                    partition by ores_utility_generate_short_code_fn(
                        entity_legal_name, entity_transliterated_name_1, lei)) as cnt
            from lei_counterparty_uuid_map
        ) numbered
    ) sub
    where sub.lei = m.lei;
    -- The business centre a registered country implies. The publisher states
    -- one centre per counterparty; a tenant that deals through more adds them
    -- through the junction.
    -- Explicit drop for the same reason as the uuid map above: a second call
    -- in the same transaction must not collide with the first call's table.
    drop table if exists lei_counterparty_centre_map;
    create temp table lei_counterparty_centre_map (
        country_code text not null,
        business_centre_code text not null
    ) on commit drop;

    insert into lei_counterparty_centre_map (country_code, business_centre_code) values
        ('AE', 'AEDU'), ('AT', 'ATVI'), ('AU', 'AUSY'), ('BE', 'BEBR'),
        ('BR', 'BRSP'), ('CA', 'CATO'), ('CH', 'CHZU'), ('CL', 'CLSA'),
        ('CN', 'CNBE'), ('CO', 'COBO'), ('CZ', 'CZPR'), ('DE', 'DEFR'),
        ('DK', 'DKCO'), ('ES', 'ESMA'), ('FI', 'FIHE'), ('FR', 'FRPA'),
        ('GB', 'GBLO'), ('GR', 'GRAT'), ('HK', 'HKHK'), ('HU', 'HUBU'),
        ('ID', 'IDJA'), ('IE', 'IEDU'), ('IL', 'ILTA'), ('IN', 'INMU'),
        ('IT', 'ITMI'), ('JP', 'JPTO'), ('KR', 'KRSE'), ('KY', 'KYGE'),
        ('LU', 'LULU'), ('MX', 'MXMC'), ('MY', 'MYKL'), ('NL', 'NLAM'),
        ('NO', 'NOOS'), ('NZ', 'NZAU'), ('PH', 'PHMA'), ('PL', 'PLWA'),
        ('PT', 'PTLI'), ('RO', 'ROBU'), ('RU', 'RUMO'), ('SA', 'SARI'),
        ('SE', 'SEST'), ('SG', 'SGSI'), ('TH', 'THBA'), ('TR', 'TRIS'),
        ('TW', 'TWTA'), ('US', 'USNY'), ('ZA', 'ZAJO');

    declare
        v_current_depth int := 0;
        v_max_depth int;
        v_level_count bigint;
    begin
        select max(depth) into v_max_depth from lei_counterparty_uuid_map;

        for v_current_depth in 0..coalesce(v_max_depth, 0) loop
            insert into ores_refdata_counterparties_tbl (
                tenant_id,
                id, version, full_name, short_code, transliterated_name, party_type,
                parent_counterparty_id, status,
                modified_by, performed_by, change_reason_code, change_commentary
            )
            select
                p_target_tenant_id,
                m.counterparty_uuid, 0,
                m.entity_legal_name,
                m.short_code, m.entity_transliterated_name_1, 'Corporate',
                coalesce(parent_map.counterparty_uuid, held_parent.counterparty_id),
                'Active',
                coalesce(ores_iam_current_service_fn(), current_user), current_user, 'system.external_data_import',
                'Imported from GLEIF LEI dataset: ' || v_dataset_name
            from lei_counterparty_uuid_map m
            left join lei_counterparty_uuid_map parent_map on parent_map.lei = m.parent_lei
            left join ores_refdata_counterparty_identifiers_tbl held_parent
                on parent_map.lei is null
               and held_parent.tenant_id = p_target_tenant_id
               and held_parent.id_scheme = 'LEI'
               and held_parent.id_value = m.parent_lei
               and held_parent.valid_to = ores_utility_infinity_timestamp_fn()
            where m.depth = v_current_depth;

            -- The centre each counterparty deals through, from the country its
            -- registered address sits in. A counterparty may deal through
            -- several; this import states the one its address implies.
            insert into ores_refdata_counterparty_business_centres_tbl (
                tenant_id, counterparty_id, business_centre_code, version,
                modified_by, performed_by, change_reason_code, change_commentary
            )
            select
                p_target_tenant_id, m.counterparty_uuid,
                coalesce(centre_map.business_centre_code, 'WRLD'), 0,
                coalesce(ores_iam_current_service_fn(), current_user), current_user,
                'system.external_data_import',
                'Imported from GLEIF LEI dataset: ' || v_dataset_name
            from lei_counterparty_uuid_map m
            left join lei_counterparty_centre_map centre_map
                on centre_map.country_code = m.entity_legal_address_country
            where m.depth = v_current_depth;

            get diagnostics v_level_count = row_count;
            v_inserted_counterparties := v_inserted_counterparties + v_level_count;
        end loop;
    end;

    -- Attach a logo to any newly-inserted counterparty whose LEI is in
    -- the known-logo map below, as part of this same publish -- not a
    -- separate post-hoc step racing this import's own completion (see
    -- the "GLEIF import should natively attach counterparty logos"
    -- task). One entry today (Barclays Plc, the Acme Corporation demo's
    -- real trading counterparty); extend the VALUES list as further
    -- logos are sourced. Each tenant gets its own copy of the
    -- system-tenant template image (ores_assets_get_template_image_fn),
    -- created once and reused on subsequent publishes into the same
    -- tenant.
    declare
        v_logo_map record;
        v_template record;
        v_image_id uuid;
    begin
        for v_logo_map in
            select * from (values
                ('213800LBQA1Y9L22JB70', 'demo_counterparty_logo')
            ) as m(lei, image_key)
        loop
            if not exists (
                select 1 from lei_counterparty_uuid_map where lei = v_logo_map.lei
            ) then
                continue;
            end if;

            select id into v_image_id
            from ores_assets_images_tbl
            where tenant_id = p_target_tenant_id
              and code = v_logo_map.image_key
              and valid_to = ores_utility_infinity_timestamp_fn();

            if v_image_id is null then
                select * into v_template
                from ores_assets_get_template_image_fn(v_logo_map.image_key);

                if v_template is not null then
                    v_image_id := gen_random_uuid();
                    insert into ores_assets_images_tbl (
                        id, tenant_id, version, code, description, mime_type, data,
                        modified_by, performed_by, change_reason_code, change_commentary
                    ) values (
                        v_image_id, p_target_tenant_id, 0, v_logo_map.image_key,
                        v_template.description, v_template.mime_type, v_template.data,
                        coalesce(ores_iam_current_service_fn(), current_user), current_user,
                        'system.external_data_import',
                        'Copied from system-tenant template: ' || v_logo_map.image_key
                    );
                end if;
            end if;

            if v_image_id is not null then
                update ores_refdata_counterparties_tbl
                set image_id = v_image_id
                where tenant_id = p_target_tenant_id
                  and id = (select counterparty_uuid from lei_counterparty_uuid_map where lei = v_logo_map.lei)
                  and valid_to = ores_utility_infinity_timestamp_fn();
            end if;
        end loop;
    end;

    insert into ores_refdata_counterparty_identifiers_tbl (
        tenant_id,
        id, version, counterparty_id, id_scheme, id_value,
        modified_by, performed_by, change_reason_code, change_commentary
    )
    select
        p_target_tenant_id,
        gen_random_uuid(), 0, m.counterparty_uuid, 'LEI', m.lei,
        coalesce(ores_iam_current_service_fn(), current_user), current_user, 'system.external_data_import',
        'Imported from GLEIF LEI dataset: ' || v_dataset_name
    from lei_counterparty_uuid_map m;

    get diagnostics v_inserted_identifiers = row_count;

    if v_bic_dataset_id is not null then
        insert into ores_refdata_counterparty_identifiers_tbl (
            tenant_id,
            id, version, counterparty_id, id_scheme, id_value,
            modified_by, performed_by, change_reason_code, change_commentary
        )
        select
            p_target_tenant_id,
            gen_random_uuid(), 0, m.counterparty_uuid, 'BIC', b.bic,
            coalesce(ores_iam_current_service_fn(), current_user), current_user, 'system.external_data_import',
            'Imported from GLEIF LEI-BIC dataset'
        from lei_counterparty_uuid_map m
        join ores_dq_lei_bic_artefact_tbl b
            on b.lei = m.lei
            and b.dataset_id = v_bic_dataset_id;

        get diagnostics v_inserted_bic_identifiers = row_count;
    end if;

    return query
    select 'inserted'::text, v_inserted_counterparties
    where v_inserted_counterparties > 0
    union all
    select 'inserted_identifiers'::text, v_inserted_identifiers
    where v_inserted_identifiers > 0
    union all
    select 'inserted_bic_identifiers'::text, v_inserted_bic_identifiers
    where v_inserted_bic_identifiers > 0;
end;
$$ language plpgsql security definer set search_path = public, pg_temp;

-- =============================================================================
-- LEI Parties
-- =============================================================================

-- compass:except(entity_writes/sql_writer) expires=2027-05-18 approver=marco reason=predates the check
create or replace function ores_refdata_publish_lei_parties_from_dq_fn(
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
    v_root_lei text;
    v_inserted_parties bigint := 0;
    v_inserted_identifiers bigint := 0;
    v_inserted_bic_identifiers bigint := 0;
    v_dataset_name text;
    v_dataset_code text;
    v_entity_dataset_code text;
    v_relationship_dataset_code text;
    v_entity_dataset_id uuid;
    v_rel_dataset_id uuid;
    v_bic_dataset_id uuid;
begin
    -- A publish is an upsert by design: it replaces the row it finds.
    -- Stating version 0 asserts the row does not exist, so the publish
    -- asks for the version replace the store grants a bulk writer.
    perform ores_utility_allow_version_replace_fn();
    select name, code into v_dataset_name, v_dataset_code
    from ores_dq_datasets_tbl
    where id = p_dataset_id
      and valid_to = ores_utility_infinity_timestamp_fn();

    if v_dataset_name is null then
        raise exception 'Dataset not found: %', p_dataset_id;
    end if;

    -- Sibling entity/relationship dataset codes are derived from this
    -- dataset's own code by convention (e.g. 'gleif.lei_parties.small'
    -- -> 'gleif.lei_entities.small'/'gleif.lei_relationships.small';
    -- 'acme.lei_parties' -> 'acme.lei_entities'/'acme.lei_relationships')
    -- rather than hardcoded to the 'gleif.' family -- any explicit
    -- override always wins, so a family whose datasets don't follow the
    -- convention isn't blocked.
    v_entity_dataset_code := coalesce(
        p_params ->> 'entity_dataset_code',
        replace(v_dataset_code, 'lei_parties', 'lei_entities'));
    v_relationship_dataset_code := coalesce(
        p_params ->> 'relationship_dataset_code',
        replace(v_dataset_code, 'lei_parties', 'lei_relationships'));

    select id into v_entity_dataset_id
    from ores_dq_datasets_tbl
    where code = v_entity_dataset_code
      and valid_to = ores_utility_infinity_timestamp_fn();

    select id into v_rel_dataset_id
    from ores_dq_datasets_tbl
    where code = v_relationship_dataset_code
      and valid_to = ores_utility_infinity_timestamp_fn();

    select id into v_bic_dataset_id
    from ores_dq_datasets_tbl
    where code = 'gleif.lei_bic'
      and valid_to = ores_utility_infinity_timestamp_fn();

    if v_entity_dataset_id is null or v_rel_dataset_id is null then
        raise exception 'LEI dataset not found for: % / %', v_entity_dataset_code, v_relationship_dataset_code;
    end if;

    v_root_lei := coalesce(
        p_params ->> 'root_lei',
        p_params -> 'lei_parties' ->> 'root_lei'
    );
    -- No root_lei: base bundle publish without tenant-specific params — skip gracefully.
    if v_root_lei is null or v_root_lei = '' then
        return query select 'skipped'::text, 0::bigint;
        return;
    end if;

    if not exists (
        select 1
        from ores_dq_lei_entities_artefact_tbl
        where lei = v_root_lei
          and dataset_id = v_entity_dataset_id
    ) then
        raise exception 'Root LEI not found in staging data: %', v_root_lei;
    end if;

    -- Root party already exists: another size variant already ran — skip gracefully.
    if exists (
        select 1
        from ores_refdata_parties_tbl p
        where p.tenant_id = p_target_tenant_id
          and p.parent_party_id is null
          and p.party_category <> 'System'
          and p.valid_to = ores_utility_infinity_timestamp_fn()
    ) then
        return query select 'skipped'::text, 0::bigint;
        return;
    end if;

    -- Explicit drop, not just ON COMMIT DROP: this function may be
    -- called more than once within a single enclosing transaction
    -- (e.g. a multi-party orchestrator), so the temp table from a
    -- prior call in the same transaction must not collide.
    drop table if exists lei_party_subtree;
    create temp table lei_party_subtree (
        lei text primary key,
        party_uuid uuid not null default gen_random_uuid(),
        parent_lei text null,
        depth int not null default 0,
        entity_legal_name text not null,
        entity_legal_address_country text not null,
        entity_entity_status text not null,
        entity_transliterated_name_1 text null,
        short_code text not null default ''
    ) on commit drop;

    with recursive subtree as (
        select e.lei, 0 as depth
        from ores_dq_lei_entities_artefact_tbl e
        where e.lei = v_root_lei
          and e.dataset_id = v_entity_dataset_id

        union

        select distinct r.relationship_start_node_node_id, s.depth + 1
        from ores_dq_lei_relationships_artefact_tbl r
        join subtree s on s.lei = r.relationship_end_node_node_id
        where r.relationship_relationship_type = 'IS_DIRECTLY_CONSOLIDATED_BY'
          and r.relationship_relationship_status = 'ACTIVE'
          and r.dataset_id = v_rel_dataset_id
    )
    insert into lei_party_subtree (lei, depth, entity_legal_name, entity_legal_address_country, entity_entity_status, entity_transliterated_name_1)
    select distinct on (s.lei)
        s.lei,
        s.depth,
        e.entity_legal_name,
        e.entity_legal_address_country,
        e.entity_entity_status,
        e.entity_transliterated_name_1
    from subtree s
    join ores_dq_lei_entities_artefact_tbl e on e.lei = s.lei
        and e.dataset_id = v_entity_dataset_id
    order by s.lei;

    update lei_party_subtree m
    set parent_lei = r.relationship_end_node_node_id
    from ores_dq_lei_relationships_artefact_tbl r
    where r.relationship_start_node_node_id = m.lei
      and r.relationship_relationship_type = 'IS_DIRECTLY_CONSOLIDATED_BY'
      and r.relationship_relationship_status = 'ACTIVE'
      and r.dataset_id = v_rel_dataset_id
      and m.lei <> v_root_lei;

    update lei_party_subtree m
    set short_code = sub.resolved_code
    from (
        select lei,
            case when cnt > 1 then base_code || rn::text
                 else base_code end as resolved_code
        from (
            select lei,
                ores_utility_generate_short_code_fn(
                    entity_legal_name, entity_transliterated_name_1, lei) as base_code,
                row_number() over (
                    partition by ores_utility_generate_short_code_fn(
                        entity_legal_name, entity_transliterated_name_1, lei)
                    order by lei) as rn,
                count(*) over (
                    partition by ores_utility_generate_short_code_fn(
                        entity_legal_name, entity_transliterated_name_1, lei)) as cnt
            from lei_party_subtree
        ) numbered
    ) sub
    where sub.lei = m.lei;

    declare
        v_current_depth int := 0;
        v_max_depth int;
        v_level_count bigint;
    begin
        select max(depth) into v_max_depth from lei_party_subtree;

        for v_current_depth in 0..coalesce(v_max_depth, 0) loop
            insert into ores_refdata_parties_tbl (
                tenant_id,
                id, version, full_name, short_code, transliterated_name,
                party_category, party_type,
                parent_party_id, business_center_code, status,
                modified_by, performed_by, change_reason_code, change_commentary
            )
            select
                p_target_tenant_id,
                m.party_uuid, 0,
                m.entity_legal_name,
                m.short_code, m.entity_transliterated_name_1,
                'Operational', 'Corporate',
                parent_map.party_uuid,
                coalesce(bc_map.business_center_code, 'WRLD'),
                'Inactive',
                coalesce(ores_iam_current_service_fn(), current_user), current_user, 'system.external_data_import',
                'Imported from GLEIF LEI dataset: ' || v_dataset_name
            from lei_party_subtree m
            left join lei_party_subtree parent_map on parent_map.lei = m.parent_lei
            left join (values
                ('AE', 'AEDU'), ('AT', 'ATVI'), ('AU', 'AUSY'), ('BE', 'BEBR'),
                ('BR', 'BRSP'), ('CA', 'CATO'), ('CH', 'CHZU'), ('CL', 'CLSA'),
                ('CN', 'CNBE'), ('CO', 'COBO'), ('CZ', 'CZPR'), ('DE', 'DEFR'),
                ('DK', 'DKCO'), ('ES', 'ESMA'), ('FI', 'FIHE'), ('FR', 'FRPA'),
                ('GB', 'GBLO'), ('GR', 'GRAT'), ('HK', 'HKHK'), ('HU', 'HUBU'),
                ('ID', 'IDJA'), ('IE', 'IEDU'), ('IL', 'ILTA'), ('IN', 'INMU'),
                ('IT', 'ITMI'), ('JP', 'JPTO'), ('KR', 'KRSE'), ('KY', 'KYGE'),
                ('LU', 'LULU'), ('MX', 'MXMC'), ('MY', 'MYKL'), ('NL', 'NLAM'),
                ('NO', 'NOOS'), ('NZ', 'NZAU'), ('PH', 'PHMA'), ('PL', 'PLWA'),
                ('PT', 'PTLI'), ('RO', 'ROBU'), ('RU', 'RUMO'), ('SA', 'SARI'),
                ('SE', 'SEST'), ('SG', 'SGSI'), ('TH', 'THBA'), ('TR', 'TRIS'),
                ('TW', 'TWTA'), ('US', 'USNY'), ('ZA', 'ZAJO')
            ) as bc_map(country_code, business_center_code)
                on bc_map.country_code = m.entity_legal_address_country
            where m.depth = v_current_depth;

            get diagnostics v_level_count = row_count;
            v_inserted_parties := v_inserted_parties + v_level_count;
        end loop;
    end;

    insert into ores_refdata_party_identifiers_tbl (
        tenant_id,
        id, version, party_id, id_scheme, id_value,
        modified_by, performed_by, change_reason_code, change_commentary
    )
    select
        p_target_tenant_id,
        gen_random_uuid(), 0, m.party_uuid, 'LEI', m.lei,
        coalesce(ores_iam_current_service_fn(), current_user), current_user, 'system.external_data_import',
        'Imported from GLEIF LEI dataset: ' || v_dataset_name
    from lei_party_subtree m;

    get diagnostics v_inserted_identifiers = row_count;

    if v_bic_dataset_id is not null then
        insert into ores_refdata_party_identifiers_tbl (
            tenant_id,
            id, version, party_id, id_scheme, id_value,
            modified_by, performed_by, change_reason_code, change_commentary
        )
        select
            p_target_tenant_id,
            gen_random_uuid(), 0, m.party_uuid, 'BIC', b.bic,
            coalesce(ores_iam_current_service_fn(), current_user), current_user, 'system.external_data_import',
            'Imported from GLEIF LEI-BIC dataset'
        from lei_party_subtree m
        join ores_dq_lei_bic_artefact_tbl b
            on b.lei = m.lei
            and b.dataset_id = v_bic_dataset_id;

        get diagnostics v_inserted_bic_identifiers = row_count;
    end if;

    return query
    select 'inserted'::text, v_inserted_parties
    where v_inserted_parties > 0
    union all
    select 'inserted_identifiers'::text, v_inserted_identifiers
    where v_inserted_identifiers > 0
    union all
    select 'inserted_bic_identifiers'::text, v_inserted_bic_identifiers
    where v_inserted_bic_identifiers > 0;
end;
$$ language plpgsql security definer set search_path = public, pg_temp;

-- =============================================================================
-- Business Units
-- =============================================================================

-- compass:except(entity_writes/sql_writer) expires=2027-05-18 approver=marco reason=predates the check
create or replace function ores_refdata_publish_business_units_from_dq_fn(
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
    v_current_depth int;
    v_max_depth int;
    v_level_count bigint;
begin
    -- A publish is an upsert by design: it replaces the row it finds.
    -- Stating version 0 asserts the row does not exist, so the publish
    -- asks for the version replace the store grants a bulk writer.
    perform ores_utility_allow_version_replace_fn();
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

    if exists (
        select 1 from ores_refdata_business_units_tbl
        where tenant_id = p_target_tenant_id
          and party_id = v_root_party_id
          and valid_to = ores_utility_infinity_timestamp_fn()
    ) then
        return query select 'skipped'::text, 0::bigint;
        return;
    end if;

    if not exists (
        select 1 from ores_refdata_business_unit_types_tbl
        where tenant_id = p_target_tenant_id
          and valid_to = ores_utility_infinity_timestamp_fn()
    ) then
        insert into ores_refdata_business_unit_types_tbl (
            id, tenant_id, version, coding_scheme_code, code, name, level, description,
            modified_by, performed_by, change_reason_code, change_commentary
        )
        select gen_random_uuid(), p_target_tenant_id, 0, 'ORES-ORG',
               code, name, level, description,
               coalesce(ores_iam_current_service_fn(), current_user), current_user,
               'system.external_data_import', 'Provisioned with organisation dataset'
        from (values
            ('DIVISION',      'Division',      0, 'Top-level functional grouping within a party.'),
            ('BRANCH',        'Branch',        0, 'Top-level geographic grouping within a party.'),
            ('BUSINESS_AREA', 'Business Area', 1, 'Cohesive set of business activities within a division.'),
            ('DESK',          'Trading Desk',  2, 'Operational trading or risk desk; direct owner of books.'),
            ('COST_CENTRE',   'Cost Centre',   2, 'Finance/accounting unit, leaf of the hierarchy.')
        ) as t(code, name, level, description);
    end if;

    -- Explicit drop, not just ON COMMIT DROP: this function may be
    -- called more than once within a single enclosing transaction
    -- (e.g. a multi-party orchestrator), so the temp table from a
    -- prior call in the same transaction must not collide.
    drop table if exists bu_publish_map;
    create temp table bu_publish_map (
        artefact_id uuid primary key,
        new_id uuid not null default gen_random_uuid(),
        parent_artefact_id uuid,
        depth int not null default 0,
        unit_name text not null,
        unit_code text,
        business_centre_code text,
        unit_type_code text
    ) on commit drop;

    insert into bu_publish_map (
        artefact_id, parent_artefact_id, depth,
        unit_name, unit_code, business_centre_code, unit_type_code
    )
    select id, parent_business_unit_id, 0,
           unit_name, unit_code, business_centre_code, unit_type_code
    from ores_dq_business_units_artefact_tbl
    where dataset_id = p_dataset_id
      and parent_business_unit_id is null;

    v_current_depth := 0;
    loop
        insert into bu_publish_map (
            artefact_id, parent_artefact_id, depth,
            unit_name, unit_code, business_centre_code, unit_type_code
        )
        select a.id, a.parent_business_unit_id, v_current_depth + 1,
               a.unit_name, a.unit_code, a.business_centre_code, a.unit_type_code
        from ores_dq_business_units_artefact_tbl a
        join bu_publish_map m on m.artefact_id = a.parent_business_unit_id
        where a.dataset_id = p_dataset_id
          and m.depth = v_current_depth
          and not exists (select 1 from bu_publish_map x where x.artefact_id = a.id);

        if not found then exit; end if;
        v_current_depth := v_current_depth + 1;
    end loop;

    select max(depth) into v_max_depth from bu_publish_map;

    for v_current_depth in 0..coalesce(v_max_depth, 0) loop
        insert into ores_refdata_business_units_tbl (
            tenant_id, id, version, party_id, unit_name,
            parent_business_unit_id, unit_code, business_centre_code,
            unit_type_id,
            modified_by, performed_by, change_reason_code, change_commentary
        )
        select
            p_target_tenant_id,
            m.new_id, 0, v_root_party_id, m.unit_name,
            parent_m.new_id, m.unit_code, m.business_centre_code,
            but.id,
            coalesce(ores_iam_current_service_fn(), current_user), current_user, 'system.external_data_import',
            'Published from organisation dataset'
        from bu_publish_map m
        left join bu_publish_map parent_m
            on parent_m.artefact_id = m.parent_artefact_id
        left join ores_refdata_business_unit_types_tbl but
            on but.tenant_id = p_target_tenant_id
           and but.code = m.unit_type_code
           and but.valid_to = ores_utility_infinity_timestamp_fn()
        where m.depth = v_current_depth;

        get diagnostics v_level_count = row_count;
        v_inserted := v_inserted + v_level_count;
    end loop;

    return query
    select 'inserted'::text, v_inserted
    where v_inserted > 0;
end;
$$ language plpgsql security definer set search_path = public, pg_temp;

-- =============================================================================
-- Portfolios
-- =============================================================================

-- compass:except(entity_writes/sql_writer) expires=2027-05-18 approver=marco reason=predates the check
create or replace function ores_refdata_publish_portfolios_from_dq_fn(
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
    v_dataset_code text;
    v_bu_dataset_code text;
    v_root_party_id uuid;
    v_bu_dataset_id uuid;
    v_inserted bigint := 0;
    v_current_depth int;
    v_max_depth int;
    v_level_count bigint;
begin
    -- A publish is an upsert by design: it replaces the row it finds.
    -- Stating version 0 asserts the row does not exist, so the publish
    -- asks for the version replace the store grants a bulk writer.
    perform ores_utility_allow_version_replace_fn();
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

    if exists (
        select 1 from ores_refdata_portfolios_tbl
        where tenant_id = p_target_tenant_id
          and party_id = v_root_party_id
          and valid_to = ores_utility_infinity_timestamp_fn()
    ) then
        return query select 'skipped'::text, 0::bigint;
        return;
    end if;

    -- The sibling business_units dataset code is derived from this
    -- dataset's own code by convention (e.g. 'testdata.portfolios' ->
    -- 'testdata.business_units'; 'acme.acme_uk.portfolios' ->
    -- 'acme.acme_uk.business_units') rather than hardcoded to a single
    -- dataset -- any explicit override always wins.
    select code into v_dataset_code
    from ores_dq_datasets_tbl
    where id = p_dataset_id
      and valid_to = ores_utility_infinity_timestamp_fn();

    v_bu_dataset_code := coalesce(
        p_params ->> 'business_units_dataset_code',
        replace(v_dataset_code, 'portfolios', 'business_units'));

    select id into v_bu_dataset_id
    from ores_dq_datasets_tbl
    where code = v_bu_dataset_code
      and valid_to = ores_utility_infinity_timestamp_fn();

    -- Explicit drop, not just ON COMMIT DROP: this function may be
    -- called more than once within a single enclosing transaction
    -- (e.g. a multi-party orchestrator), so the temp table from a
    -- prior call in the same transaction must not collide.
    drop table if exists bu_ref_map;
    create temp table bu_ref_map (
        artefact_id uuid primary key,
        published_id uuid not null
    ) on commit drop;

    if v_bu_dataset_id is not null then
        -- Scoped to the target party, not just (tenant, unit_name): two
        -- different parties can legitimately have identically-named
        -- business units (e.g. every legal entity in a holding group
        -- having its own "Global Markets" division), and an unscoped
        -- match would return multiple r rows for one artefact_id.
        insert into bu_ref_map (artefact_id, published_id)
        select a.id, r.id
        from ores_dq_business_units_artefact_tbl a
        join ores_refdata_business_units_tbl r
            on r.unit_name = a.unit_name
            and r.tenant_id = p_target_tenant_id
            and r.party_id = v_root_party_id
            and r.valid_to = ores_utility_infinity_timestamp_fn()
        where a.dataset_id = v_bu_dataset_id;
    end if;

    -- Explicit drop, not just ON COMMIT DROP: this function may be
    -- called more than once within a single enclosing transaction
    -- (e.g. a multi-party orchestrator), so the temp table from a
    -- prior call in the same transaction must not collide.
    drop table if exists portfolio_publish_map;
    create temp table portfolio_publish_map (
        artefact_id uuid primary key,
        new_id uuid not null default gen_random_uuid(),
        parent_artefact_id uuid,
        owner_unit_artefact_id uuid,
        depth int not null default 0,
        name text not null,
        purpose_type text,
        aggregation_ccy text,
        is_virtual boolean
    ) on commit drop;

    insert into portfolio_publish_map (
        artefact_id, parent_artefact_id, owner_unit_artefact_id, depth,
        name, purpose_type, aggregation_ccy, is_virtual
    )
    select id, parent_portfolio_id, owner_unit_id, 0,
           name, purpose_type, aggregation_ccy, is_virtual
    from ores_dq_portfolios_artefact_tbl
    where dataset_id = p_dataset_id
      and parent_portfolio_id is null;

    v_current_depth := 0;
    loop
        insert into portfolio_publish_map (
            artefact_id, parent_artefact_id, owner_unit_artefact_id, depth,
            name, purpose_type, aggregation_ccy, is_virtual
        )
        select a.id, a.parent_portfolio_id, a.owner_unit_id, v_current_depth + 1,
               a.name, a.purpose_type, a.aggregation_ccy, a.is_virtual
        from ores_dq_portfolios_artefact_tbl a
        join portfolio_publish_map m on m.artefact_id = a.parent_portfolio_id
        where a.dataset_id = p_dataset_id
          and m.depth = v_current_depth
          and not exists (select 1 from portfolio_publish_map x where x.artefact_id = a.id);

        if not found then exit; end if;
        v_current_depth := v_current_depth + 1;
    end loop;

    select max(depth) into v_max_depth from portfolio_publish_map;

    for v_current_depth in 0..coalesce(v_max_depth, 0) loop
        insert into ores_refdata_portfolios_tbl (
            tenant_id, id, version, party_id, name, parent_portfolio_id,
            owner_unit_id, purpose_type, aggregation_ccy, is_virtual,
            status, modified_by, performed_by, change_reason_code, change_commentary
        )
        select
            p_target_tenant_id,
            m.new_id, 0, v_root_party_id, m.name,
            parent_m.new_id,
            bu_map.published_id,
            m.purpose_type, m.aggregation_ccy, m.is_virtual,
            'Active',
            coalesce(ores_iam_current_service_fn(), current_user), current_user, 'system.external_data_import',
            'Published from organisation dataset'
        from portfolio_publish_map m
        left join portfolio_publish_map parent_m
            on parent_m.artefact_id = m.parent_artefact_id
        left join bu_ref_map bu_map
            on bu_map.artefact_id = m.owner_unit_artefact_id
        where m.depth = v_current_depth;

        get diagnostics v_level_count = row_count;
        v_inserted := v_inserted + v_level_count;
    end loop;

    return query
    select 'inserted'::text, v_inserted
    where v_inserted > 0;
end;
$$ language plpgsql security definer set search_path = public, pg_temp;

-- =============================================================================
-- Books
-- =============================================================================

-- compass:except(entity_writes/sql_writer) expires=2027-05-18 approver=marco reason=predates the check
create or replace function ores_refdata_publish_books_from_dq_fn(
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
    v_dataset_code text;
    v_portfolio_dataset_code text;
    v_root_party_id uuid;
    v_portfolio_dataset_id uuid;
    v_actor text;
    v_inserted bigint := 0;
begin
    -- A publish is an upsert by design: it replaces the row it finds.
    -- Stating version 0 asserts the row does not exist, so the publish
    -- asks for the version replace the store grants a bulk writer.
    perform ores_utility_allow_version_replace_fn();
    v_actor := coalesce(ores_iam_current_service_fn(), current_user);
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

    if exists (
        select 1 from ores_refdata_books_tbl
        where tenant_id = p_target_tenant_id
          and party_id = v_root_party_id
          and valid_to = ores_utility_infinity_timestamp_fn()
    ) then
        return query select 'skipped'::text, 0::bigint;
        return;
    end if;

    -- See ores_refdata_publish_portfolios_from_dq_fn for why the
    -- sibling portfolios dataset code is derived from this dataset's
    -- own code rather than hardcoded to a single dataset.
    select code into v_dataset_code
    from ores_dq_datasets_tbl
    where id = p_dataset_id
      and valid_to = ores_utility_infinity_timestamp_fn();

    v_portfolio_dataset_code := coalesce(
        p_params ->> 'portfolios_dataset_code',
        replace(v_dataset_code, 'books', 'portfolios'));

    select id into v_portfolio_dataset_id
    from ores_dq_datasets_tbl
    where code = v_portfolio_dataset_code
      and valid_to = ores_utility_infinity_timestamp_fn();

    -- Explicit drop, not just ON COMMIT DROP: this function may be
    -- called more than once within a single enclosing transaction
    -- (e.g. a multi-party orchestrator), so the temp table from a
    -- prior call in the same transaction must not collide.
    drop table if exists portfolio_ref_map;
    create temp table portfolio_ref_map (
        artefact_id uuid primary key,
        published_id uuid not null,
        published_owner_unit_id uuid
    ) on commit drop;

    if v_portfolio_dataset_id is not null then
        -- Scoped to the target party -- see the matching comment in
        -- ores_refdata_publish_portfolios_from_dq_fn's bu_ref_map join.
        insert into portfolio_ref_map (artefact_id, published_id, published_owner_unit_id)
        select a.id, r.id, r.owner_unit_id
        from ores_dq_portfolios_artefact_tbl a
        join ores_refdata_portfolios_tbl r
            on r.name = a.name
            and r.tenant_id = p_target_tenant_id
            and r.party_id = v_root_party_id
            and r.valid_to = ores_utility_infinity_timestamp_fn()
        where a.dataset_id = v_portfolio_dataset_id;
    end if;

    -- A book published from a curated dataset states the product types it
    -- permits rather than leaving the question open, and the dataset names
    -- them: the affinity rows ride the books dataset, keyed by the book's
    -- artefact id, which the published row keeps as its own id so the two
    -- cannot drift apart.
    insert into ores_refdata_books_tbl (
        tenant_id, id, version, party_id, name,
        parent_portfolio_id, functional_currency, gl_account_ref, cost_center,
        book_status, regulatory_book_type, book_purpose_type, ledger_feed_type,
        valuation_route, is_sweepable, rates_centre_code, owner_unit_id,
        restricts_product_types,
        modified_by, performed_by, change_reason_code, change_commentary
    )
    select
        p_target_tenant_id, a.id, 0, v_root_party_id, a.name,
        pmap.published_id, a.functional_currency, a.gl_account_ref, a.cost_center,
        a.book_status, a.regulatory_book_type, a.book_purpose_type, a.ledger_feed_type,
        a.valuation_route, a.is_sweepable,
        -- The artefact template can't know which party it will be
        -- published to, so a region-agnostic book (e.g. a group-level
        -- regulatory capital book) leaves rates_centre_code null in the
        -- artefact, meaning "inherit the publishing party's own
        -- location" rather than a hardcoded region. Desk-level books
        -- keep their real, party-independent region code in the
        -- artefact (a GBP rates desk trades out of London regardless of
        -- which legal entity owns the book).
        coalesce(a.rates_centre_code, v_root_party.business_center_code),
        pmap.published_owner_unit_id,
        true,
        v_actor, current_user, 'system.external_data_import',
        'Published from organisation dataset'
    from ores_dq_books_artefact_tbl a
    join portfolio_ref_map pmap on pmap.artefact_id = a.parent_portfolio_id
    cross join ores_refdata_parties_tbl v_root_party
    where a.dataset_id = p_dataset_id
      and v_root_party.id = v_root_party_id
      and v_root_party.tenant_id = p_target_tenant_id
      and v_root_party.valid_to = ores_utility_infinity_timestamp_fn();

    get diagnostics v_inserted = row_count;

    -- The book's set, from the affinity the dataset carries.
    insert into ores_refdata_book_product_types_tbl (
        book_id, tenant_id, product_type_code, version,
        modified_by, performed_by, change_reason_code, change_commentary
    )
    select a.book_id, p_target_tenant_id, a.product_type_code, 0,
        v_actor, current_user, 'system.external_data_import',
        'Published from organisation dataset'
    from ores_dq_book_product_types_artefact_tbl a
    join ores_refdata_books_tbl b
        on b.id = a.book_id
        and b.tenant_id = p_target_tenant_id
        and b.valid_to = ores_utility_infinity_timestamp_fn()
    where a.dataset_id = p_dataset_id;

    -- A desk states the union of its books' sets, and the party the union of
    -- all its books', which is the smallest set each level's children accept
    -- and is not a second curation: the affinity is stated once, on the books.
    -- A book with no desk is covered by the party's union, so a dataset whose
    -- books hang from no unit still states a chain the database accepts.
    insert into ores_refdata_business_unit_product_types_tbl (
        business_unit_id, tenant_id, product_type_code, version,
        modified_by, performed_by, change_reason_code, change_commentary
    )
    select distinct b.owner_unit_id, p_target_tenant_id, j.product_type_code, 0,
        v_actor, current_user, 'system.external_data_import',
        'Derived from the books of the desk'
    from ores_refdata_books_tbl b
    join ores_refdata_book_product_types_tbl j
        on j.book_id = b.id
        and j.valid_to = ores_utility_infinity_timestamp_fn()
    where b.tenant_id = p_target_tenant_id
      and b.party_id = v_root_party_id
      and b.valid_to = ores_utility_infinity_timestamp_fn()
      and b.owner_unit_id is not null;

    update ores_refdata_business_units_tbl u
    set restricts_product_types = true
    where u.tenant_id = p_target_tenant_id
      and u.party_id = v_root_party_id
      and u.valid_to = ores_utility_infinity_timestamp_fn()
      and exists (
          select 1
          from ores_refdata_business_unit_product_types_tbl j
          where j.business_unit_id = u.id
            and j.valid_to = ores_utility_infinity_timestamp_fn());

    insert into ores_refdata_party_product_types_tbl (
        party_id, tenant_id, product_type_code, version,
        modified_by, performed_by, change_reason_code, change_commentary
    )
    select distinct v_root_party_id, p_target_tenant_id, j.product_type_code, 0,
        v_actor, current_user, 'system.external_data_import',
        'Derived from the books of the party'
    from ores_refdata_book_product_types_tbl j
    join ores_refdata_books_tbl b
        on b.id = j.book_id
        and b.valid_to = ores_utility_infinity_timestamp_fn()
    where b.tenant_id = p_target_tenant_id
      and b.party_id = v_root_party_id
      and j.valid_to = ores_utility_infinity_timestamp_fn();

    update ores_refdata_parties_tbl p
    set restricts_product_types = true
    where p.tenant_id = p_target_tenant_id
      and p.id = v_root_party_id
      and p.valid_to = ores_utility_infinity_timestamp_fn()
      and exists (
          select 1
          from ores_refdata_party_product_types_tbl j
          where j.party_id = p.id
            and j.valid_to = ores_utility_infinity_timestamp_fn());

    return query
    select 'inserted'::text, v_inserted
    where v_inserted > 0;
end;
$$ language plpgsql security definer set search_path = public, pg_temp;

-- =============================================================================
-- CRM Topology Bundles: refdata.v1.ops.publish_crm_topology_bundles_from_dq
-- =============================================================================

/**
 * CRM Topology Bundles Publish-from-DQ Function
 *
 * SECURITY DEFINER function called by the refdata service's NATS
 * handler for the refdata.v1.ops.publish_crm_topology_bundles_from_dq
 * subject. Reads ores_dq_crm_topology_configs_artefact_tbl (system
 * tenant) and writes crm_topology_config/crm_driver_pair/
 * crm_enabled_derived_pair rows for the target (tenant, party) --
 * one config per distinct crm_name in the artefact, its driver
 * pairs/enabled derived pairs from that crm_name's rows.
 *
 * Idempotent by natural key at every level (config: tenant/party/name;
 * pair: tenant/party/config_id/base/quote) -- re-publishing never
 * duplicates a config or a pair that already exists; new pairs added to
 * the artefact for an already-published crm_name are picked up on
 * re-publish, matching insert_only semantics (this function has no
 * upsert/replace_all modes: CRM topology is provisioning seed data, not
 * a live feed, so there is nothing to overwrite once a party has its
 * own configs).
 */

-- compass:except(entity_writes/sql_writer) expires=2027-05-18 approver=marco reason=predates the check
create or replace function ores_refdata_publish_crm_topology_bundles_from_dq_fn(
    p_dataset_id uuid,
    p_target_tenant_id uuid,
    p_mode text default 'insert_only',
    p_params jsonb default '{}'::jsonb
)
returns table (
    action text,
    record_count bigint
) as $$
declare
    v_target_party_id uuid;
    v_dataset_name text;
    v_inserted bigint := 0;
    v_skipped bigint := 0;
    r_crm record;
    r_pair record;
    v_config_id uuid;
    v_actor text;
begin
    -- A publish is an upsert by design: it replaces the row it finds.
    -- Stating version 0 asserts the row does not exist, so the publish
    -- asks for the version replace the store grants a bulk writer.
    perform ores_utility_allow_version_replace_fn();
    select name into v_dataset_name
    from ores_dq_datasets_tbl
    where id = p_dataset_id
      and valid_to = ores_utility_infinity_timestamp_fn();

    if v_dataset_name is null then
        raise exception 'Dataset not found: %', p_dataset_id;
    end if;

    v_target_party_id := (p_params ->> 'party_id')::uuid;
    if v_target_party_id is null then
        raise exception 'p_params.party_id is required to publish CRM topology bundles';
    end if;

    v_actor := coalesce(ores_iam_current_service_fn(), current_user);

    for r_crm in
        select distinct crm_name, pivot_currency_code
        from ores_dq_crm_topology_configs_artefact_tbl
        where dataset_id = p_dataset_id
          and tenant_id = ores_utility_system_tenant_id_fn()
        order by crm_name
    loop
        select id into v_config_id
        from ores_refdata_crm_topology_configs_tbl
        where tenant_id = p_target_tenant_id
          and party_id = v_target_party_id
          and name = r_crm.crm_name
          and valid_to = ores_utility_infinity_timestamp_fn();

        if v_config_id is null then
            v_config_id := gen_random_uuid();
            insert into ores_refdata_crm_topology_configs_tbl (
                id, tenant_id, version, party_id, name, pivot_currency_code, enabled,
                modified_by, performed_by, change_reason_code, change_commentary,
                valid_from, valid_to
            ) values (
                v_config_id, p_target_tenant_id, 0, v_target_party_id,
                r_crm.crm_name, r_crm.pivot_currency_code, true,
                v_actor, current_user,
                'system.external_data_import', 'Published from DQ dataset: ' || v_dataset_name,
                current_timestamp, ores_utility_infinity_timestamp_fn()
            );
            v_inserted := v_inserted + 1;
        else
            v_skipped := v_skipped + 1;
        end if;

        for r_pair in
            select base_currency_code, quote_currency_code, row_kind
            from ores_dq_crm_topology_configs_artefact_tbl
            where dataset_id = p_dataset_id
              and tenant_id = ores_utility_system_tenant_id_fn()
              and crm_name = r_crm.crm_name
            order by row_kind, base_currency_code, quote_currency_code
        loop
            if r_pair.row_kind = 'driver' then
                if not exists (
                    select 1 from ores_refdata_crm_driver_pairs_tbl
                    where tenant_id = p_target_tenant_id
                      and party_id = v_target_party_id
                      and config_id = v_config_id
                      and base_currency_code = r_pair.base_currency_code
                      and quote_currency_code = r_pair.quote_currency_code
                      and valid_to = ores_utility_infinity_timestamp_fn()
                ) then
                    insert into ores_refdata_crm_driver_pairs_tbl (
                        id, tenant_id, version, party_id, config_id,
                        base_currency_code, quote_currency_code, enabled,
                        modified_by, performed_by, change_reason_code, change_commentary,
                        valid_from, valid_to
                    ) values (
                        gen_random_uuid(), p_target_tenant_id, 0, v_target_party_id, v_config_id,
                        r_pair.base_currency_code, r_pair.quote_currency_code, true,
                        v_actor, current_user,
                        'system.external_data_import', 'Published from DQ dataset: ' || v_dataset_name,
                        current_timestamp, ores_utility_infinity_timestamp_fn()
                    );
                    v_inserted := v_inserted + 1;
                else
                    v_skipped := v_skipped + 1;
                end if;
            elsif r_pair.row_kind = 'derived' then
                if not exists (
                    select 1 from ores_refdata_crm_enabled_derived_pairs_tbl
                    where tenant_id = p_target_tenant_id
                      and party_id = v_target_party_id
                      and config_id = v_config_id
                      and base_currency_code = r_pair.base_currency_code
                      and quote_currency_code = r_pair.quote_currency_code
                      and valid_to = ores_utility_infinity_timestamp_fn()
                ) then
                    insert into ores_refdata_crm_enabled_derived_pairs_tbl (
                        id, tenant_id, version, party_id, config_id,
                        base_currency_code, quote_currency_code, enabled,
                        modified_by, performed_by, change_reason_code, change_commentary,
                        valid_from, valid_to
                    ) values (
                        gen_random_uuid(), p_target_tenant_id, 0, v_target_party_id, v_config_id,
                        r_pair.base_currency_code, r_pair.quote_currency_code, true,
                        v_actor, current_user,
                        'system.external_data_import', 'Published from DQ dataset: ' || v_dataset_name,
                        current_timestamp, ores_utility_infinity_timestamp_fn()
                    );
                    v_inserted := v_inserted + 1;
                else
                    v_skipped := v_skipped + 1;
                end if;
            else
                raise exception 'Unclassified row_kind: % - extend this function', r_pair.row_kind;
            end if;
        end loop;
    end loop;

    return query
    select 'inserted'::text, v_inserted
    where v_inserted > 0
    union all select 'skipped'::text, v_skipped
    where v_skipped > 0;
end;
$$ language plpgsql security definer set search_path = public, pg_temp;

-- =============================================================================
-- Calendar Types
-- =============================================================================

-- compass:except(entity_writes/sql_writer) expires=2027-05-18 approver=marco reason=predates the check
create or replace function ores_refdata_publish_calendar_types_from_dq_fn(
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
    v_inserted bigint := 0;
    v_updated bigint := 0;
    v_skipped bigint := 0;
    v_deleted bigint := 0;
    v_dataset_name text;
    r record;
    v_exists boolean;
    v_new_version integer;
begin
    -- A publish is an upsert by design: it replaces the row it finds.
    -- Stating version 0 asserts the row does not exist, so the publish
    -- asks for the version replace the store grants a bulk writer.
    perform ores_utility_allow_version_replace_fn();
    select name into v_dataset_name
    from ores_dq_datasets_tbl
    where id = p_dataset_id
      and valid_to = ores_utility_infinity_timestamp_fn();

    if v_dataset_name is null then
        raise exception 'Dataset not found: %', p_dataset_id;
    end if;

    if p_mode not in ('upsert', 'insert_only', 'replace_all') then
        raise exception 'Invalid mode: %. Use upsert, insert_only, or replace_all', p_mode;
    end if;

    if p_mode = 'replace_all' then
        update ores_refdata_calendar_types_tbl
        set valid_to = current_timestamp
        where tenant_id = p_target_tenant_id
          and valid_to = ores_utility_infinity_timestamp_fn();

        get diagnostics v_deleted = row_count;
    end if;

    for r in
        select
            dq.code,
            dq.name,
            dq.description,
            dq.display_order
        from ores_dq_calendar_types_artefact_tbl dq
        where dq.dataset_id = p_dataset_id
          and dq.tenant_id = ores_utility_system_tenant_id_fn()
    loop
        select exists (
            select 1 from ores_refdata_calendar_types_tbl existing
            where existing.tenant_id = p_target_tenant_id
              and existing.code = r.code
              and existing.valid_to = ores_utility_infinity_timestamp_fn()
        ) into v_exists;

        if p_mode = 'insert_only' and v_exists then
            v_skipped := v_skipped + 1;
            continue;
        end if;

        insert into ores_refdata_calendar_types_tbl (
            tenant_id,
            code, version, name, description, display_order,
            modified_by, performed_by, change_reason_code, change_commentary
        ) values (
            p_target_tenant_id,
            r.code, 0, r.name, r.description, r.display_order,
            coalesce(ores_iam_current_service_fn(), current_user), current_user, 'system.external_data_import',
            'Imported from DQ dataset: ' || v_dataset_name
        )
        returning version into v_new_version;

        if v_new_version = 1 then
            v_inserted := v_inserted + 1;
        else
            v_updated := v_updated + 1;
        end if;
    end loop;

    return query
    select 'inserted'::text, v_inserted
    where v_inserted > 0
    union all select 'updated'::text, v_updated
    where v_updated > 0
    union all select 'skipped'::text, v_skipped
    where v_skipped > 0
    union all select 'deleted'::text, v_deleted
    where v_deleted > 0;
end;
$$ language plpgsql security definer set search_path = public, pg_temp;

-- =============================================================================
-- Currency Groups
-- =============================================================================

-- compass:except(entity_writes/sql_writer) expires=2027-05-18 approver=marco reason=publishes a DQ dataset into the tenant, like every other publish_from_dq function
create or replace function ores_refdata_publish_currency_groups_from_dq_fn(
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
    v_inserted bigint := 0;
    v_updated bigint := 0;
    v_skipped bigint := 0;
    v_deleted bigint := 0;
    v_dataset_name text;
    r record;
    v_exists boolean;
    v_new_version integer;
begin
    -- A publish is an upsert by design: it replaces the row it finds.
    -- Stating version 0 asserts the row does not exist, so the publish
    -- asks for the version replace the store grants a bulk writer.
    perform ores_utility_allow_version_replace_fn();
    select name into v_dataset_name
    from ores_dq_datasets_tbl
    where id = p_dataset_id
      and valid_to = ores_utility_infinity_timestamp_fn();

    if v_dataset_name is null then
        raise exception 'Dataset not found: %', p_dataset_id;
    end if;

    if p_mode not in ('upsert', 'insert_only', 'replace_all') then
        raise exception 'Invalid mode: %. Use upsert, insert_only, or replace_all', p_mode;
    end if;

    if p_mode = 'replace_all' then
        update ores_refdata_currency_groups_tbl
        set valid_to = current_timestamp
        where tenant_id = p_target_tenant_id
          and valid_to = ores_utility_infinity_timestamp_fn();

        get diagnostics v_deleted = row_count;
    end if;

    for r in
        select
            dq.code,
            dq.name,
            dq.description,
            dq.display_order
        from ores_dq_currency_groups_artefact_tbl dq
        where dq.dataset_id = p_dataset_id
          and dq.tenant_id = ores_utility_system_tenant_id_fn()
    loop
        select exists (
            select 1 from ores_refdata_currency_groups_tbl existing
            where existing.tenant_id = p_target_tenant_id
              and existing.code = r.code
              and existing.valid_to = ores_utility_infinity_timestamp_fn()
        ) into v_exists;

        if p_mode = 'insert_only' and v_exists then
            v_skipped := v_skipped + 1;
            continue;
        end if;

        insert into ores_refdata_currency_groups_tbl (
            tenant_id,
            code, version, name, description, display_order,
            modified_by, performed_by, change_reason_code, change_commentary
        ) values (
            p_target_tenant_id,
            r.code, 0, r.name, r.description, r.display_order,
            coalesce(ores_iam_current_service_fn(), current_user), current_user, 'system.external_data_import',
            'Imported from DQ dataset: ' || v_dataset_name
        )
        returning version into v_new_version;

        if v_new_version = 1 then
            v_inserted := v_inserted + 1;
        else
            v_updated := v_updated + 1;
        end if;
    end loop;

    return query
    select 'inserted'::text, v_inserted
    where v_inserted > 0
    union all select 'updated'::text, v_updated
    where v_updated > 0
    union all select 'skipped'::text, v_skipped
    where v_skipped > 0
    union all select 'deleted'::text, v_deleted
    where v_deleted > 0;
end;
$$ language plpgsql security definer set search_path = public, pg_temp;

-- =============================================================================
-- Payment Frequencies
-- =============================================================================

-- compass:except(entity_writes/sql_writer) expires=2027-05-18 approver=marco reason=predates the check
create or replace function ores_refdata_publish_payment_frequencies_from_dq_fn(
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
    v_inserted bigint := 0;
    v_updated bigint := 0;
    v_skipped bigint := 0;
    v_deleted bigint := 0;
    v_dataset_name text;
    r record;
    v_exists boolean;
    v_new_version integer;
begin
    -- A publish is an upsert by design: it replaces the row it finds.
    -- Stating version 0 asserts the row does not exist, so the publish
    -- asks for the version replace the store grants a bulk writer.
    perform ores_utility_allow_version_replace_fn();
    select name into v_dataset_name
    from ores_dq_datasets_tbl
    where id = p_dataset_id
      and valid_to = ores_utility_infinity_timestamp_fn();

    if v_dataset_name is null then
        raise exception 'Dataset not found: %', p_dataset_id;
    end if;

    if p_mode not in ('upsert', 'insert_only', 'replace_all') then
        raise exception 'Invalid mode: %. Use upsert, insert_only, or replace_all', p_mode;
    end if;

    if p_mode = 'replace_all' then
        update ores_refdata_payment_frequencies_tbl
        set valid_to = current_timestamp
        where tenant_id = p_target_tenant_id
          and valid_to = ores_utility_infinity_timestamp_fn();

        get diagnostics v_deleted = row_count;
    end if;

    for r in
        select
            dq.code,
            dq.name,
            dq.description,
            dq.period_unit,
            dq.period_multiplier,
            dq.display_order
        from ores_dq_payment_frequencies_artefact_tbl dq
        where dq.dataset_id = p_dataset_id
          and dq.tenant_id = ores_utility_system_tenant_id_fn()
    loop
        select exists (
            select 1 from ores_refdata_payment_frequencies_tbl existing
            where existing.tenant_id = p_target_tenant_id
              and existing.code = r.code
              and existing.valid_to = ores_utility_infinity_timestamp_fn()
        ) into v_exists;

        if p_mode = 'insert_only' and v_exists then
            v_skipped := v_skipped + 1;
            continue;
        end if;

        insert into ores_refdata_payment_frequencies_tbl (
            tenant_id,
            code, version, name, description, period_unit, period_multiplier, display_order,
            modified_by, performed_by, change_reason_code, change_commentary
        ) values (
            p_target_tenant_id,
            r.code, 0, r.name, r.description, r.period_unit, r.period_multiplier, r.display_order,
            coalesce(ores_iam_current_service_fn(), current_user), current_user, 'system.external_data_import',
            'Imported from DQ dataset: ' || v_dataset_name
        )
        returning version into v_new_version;

        if v_new_version = 1 then
            v_inserted := v_inserted + 1;
        else
            v_updated := v_updated + 1;
        end if;
    end loop;

    return query
    select 'inserted'::text, v_inserted
    where v_inserted > 0
    union all select 'updated'::text, v_updated
    where v_updated > 0
    union all select 'skipped'::text, v_skipped
    where v_skipped > 0
    union all select 'deleted'::text, v_deleted
    where v_deleted > 0;
end;
$$ language plpgsql security definer set search_path = public, pg_temp;

-- =============================================================================
-- Calendars
-- =============================================================================

-- compass:except(entity_writes/sql_writer) expires=2027-05-18 approver=marco reason=predates the check
create or replace function ores_refdata_publish_calendars_from_dq_fn(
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
    v_inserted bigint := 0;
    v_updated bigint := 0;
    v_skipped bigint := 0;
    v_deleted bigint := 0;
    v_dataset_name text;
    r record;
    v_exists boolean;
    v_new_version integer;
begin
    -- A publish is an upsert by design: it replaces the row it finds.
    -- Stating version 0 asserts the row does not exist, so the publish
    -- asks for the version replace the store grants a bulk writer.
    perform ores_utility_allow_version_replace_fn();
    select name into v_dataset_name
    from ores_dq_datasets_tbl
    where id = p_dataset_id
      and valid_to = ores_utility_infinity_timestamp_fn();

    if v_dataset_name is null then
        raise exception 'Dataset not found: %', p_dataset_id;
    end if;

    if p_mode not in ('upsert', 'insert_only', 'replace_all') then
        raise exception 'Invalid mode: %. Use upsert, insert_only, or replace_all', p_mode;
    end if;

    if p_mode = 'replace_all' then
        update ores_refdata_calendars_tbl
        set valid_to = current_timestamp
        where tenant_id = p_target_tenant_id
          and valid_to = ores_utility_infinity_timestamp_fn();

        get diagnostics v_deleted = row_count;
    end if;

    for r in
        select
            dq.code,
            dq.name,
            dq.calendar_type,
            dq.country_code,
            dq.image_id,
            dq.ore_name
        from ores_dq_calendars_artefact_tbl dq
        where dq.dataset_id = p_dataset_id
          and dq.tenant_id = ores_utility_system_tenant_id_fn()
    loop
        select exists (
            select 1 from ores_refdata_calendars_tbl existing
            where existing.tenant_id = p_target_tenant_id
              and existing.code = r.code
              and existing.valid_to = ores_utility_infinity_timestamp_fn()
        ) into v_exists;

        if p_mode = 'insert_only' and v_exists then
            v_skipped := v_skipped + 1;
            continue;
        end if;

        insert into ores_refdata_calendars_tbl (
            tenant_id,
            code, version, name, calendar_type, country_code, image_id, ore_name,
            modified_by, performed_by, change_reason_code, change_commentary
        ) values (
            p_target_tenant_id,
            r.code, 0, r.name, r.calendar_type, r.country_code, r.image_id, r.ore_name,
            coalesce(ores_iam_current_service_fn(), current_user), current_user, 'system.external_data_import',
            'Imported from DQ dataset: ' || v_dataset_name
        )
        returning version into v_new_version;

        if v_new_version = 1 then
            v_inserted := v_inserted + 1;
        else
            v_updated := v_updated + 1;
        end if;
    end loop;

    return query
    select 'inserted'::text, v_inserted
    where v_inserted > 0
    union all select 'updated'::text, v_updated
    where v_updated > 0
    union all select 'skipped'::text, v_skipped
    where v_skipped > 0
    union all select 'deleted'::text, v_deleted
    where v_deleted > 0;
end;
$$ language plpgsql security definer set search_path = public, pg_temp;

-- =============================================================================
-- Calendar events
-- =============================================================================

-- A calendar event's natural key is (calendar_code, event_date,
-- diary_entry_type). Its id belongs to the tenant: an event the tenant
-- already has keeps its id, and a new one gets a fresh id, so the
-- artefact's own id never reaches a tenant. replace_all closes only the
-- events the dataset does not carry, after the upsert, so it keeps the
-- ids of the events it carries.
-- compass:except(entity_writes/sql_writer) expires=2027-05-18 approver=marco reason=predates the check
create or replace function ores_refdata_publish_calendar_events_from_dq_fn(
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
    v_inserted bigint := 0;
    v_updated bigint := 0;
    v_skipped bigint := 0;
    v_deleted bigint := 0;
    v_dataset_name text;
    r record;
    v_existing_id uuid;
    v_new_version integer;
begin
    perform ores_utility_allow_version_replace_fn();
    select name into v_dataset_name
    from ores_dq_datasets_tbl
    where id = p_dataset_id
      and valid_to = ores_utility_infinity_timestamp_fn();

    if v_dataset_name is null then
        raise exception 'Dataset not found: %', p_dataset_id;
    end if;

    if p_mode not in ('upsert', 'insert_only', 'replace_all') then
        raise exception 'Invalid mode: %. Use upsert, insert_only, or replace_all', p_mode;
    end if;

    for r in
        select
            dq.calendar_code,
            dq.event_date,
            dq.diary_entry_type,
            dq.name,
            dq.description,
            dq.source
        from ores_dq_calendar_events_artefact_tbl dq
        where dq.dataset_id = p_dataset_id
          and dq.tenant_id = ores_utility_system_tenant_id_fn()
    loop
        select existing.id into v_existing_id
        from ores_refdata_calendar_events_tbl existing
        where existing.tenant_id = p_target_tenant_id
          and existing.calendar_code = r.calendar_code
          and existing.event_date = r.event_date
          and existing.diary_entry_type = r.diary_entry_type
          and existing.valid_to = ores_utility_infinity_timestamp_fn();

        if p_mode = 'insert_only' and v_existing_id is not null then
            v_skipped := v_skipped + 1;
            continue;
        end if;

        insert into ores_refdata_calendar_events_tbl (
            id, tenant_id, version,
            calendar_code, event_date, diary_entry_type, name, description, source,
            modified_by, performed_by, change_reason_code, change_commentary
        ) values (
            coalesce(v_existing_id, gen_random_uuid()), p_target_tenant_id, 0,
            r.calendar_code, r.event_date, r.diary_entry_type, r.name, r.description, r.source,
            coalesce(ores_iam_current_service_fn(), current_user), current_user, 'system.external_data_import',
            'Imported from DQ dataset: ' || v_dataset_name
        )
        returning version into v_new_version;

        if v_new_version = 1 then
            v_inserted := v_inserted + 1;
        else
            v_updated := v_updated + 1;
        end if;
    end loop;

    if p_mode = 'replace_all' then
        update ores_refdata_calendar_events_tbl e
        set valid_to = clock_timestamp()
        where e.tenant_id = p_target_tenant_id
          and e.valid_to = ores_utility_infinity_timestamp_fn()
          and not exists (
              select 1 from ores_dq_calendar_events_artefact_tbl dq
              where dq.dataset_id = p_dataset_id
                and dq.tenant_id = ores_utility_system_tenant_id_fn()
                and dq.calendar_code = e.calendar_code
                and dq.event_date = e.event_date
                and dq.diary_entry_type = e.diary_entry_type
          );

        get diagnostics v_deleted = row_count;
    end if;

    return query
    select 'inserted'::text, v_inserted
    where v_inserted > 0
    union all select 'updated'::text, v_updated
    where v_updated > 0
    union all select 'skipped'::text, v_skipped
    where v_skipped > 0
    union all select 'deleted'::text, v_deleted
    where v_deleted > 0;
end;
$$ language plpgsql security definer set search_path = public, pg_temp;

-- =============================================================================
-- Calendar exceptions
-- =============================================================================

-- An exception's natural key is (calendar_code, exception_date). Its id belongs
-- to the tenant, so the artefact's own id never reaches a tenant. The publish is
-- set-based because one dataset holds tens of thousands of days.
-- compass:except(entity_writes/sql_writer) expires=2027-05-18 approver=marco reason=publishes the QuantLib calendar holidays the DQ dataset stages into the tenant, like every other publish_from_dq function
create or replace function ores_refdata_publish_calendar_exceptions_from_dq_fn(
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
    v_inserted bigint := 0;
    v_updated bigint := 0;
    v_skipped bigint := 0;
    v_deleted bigint := 0;
    v_dataset_name text;
begin
    perform ores_utility_allow_version_replace_fn();
    select name into v_dataset_name
    from ores_dq_datasets_tbl
    where id = p_dataset_id
      and valid_to = ores_utility_infinity_timestamp_fn();

    if v_dataset_name is null then
        raise exception 'Dataset not found: %', p_dataset_id;
    end if;

    if p_mode not in ('upsert', 'insert_only', 'replace_all') then
        raise exception 'Invalid mode: %. Use upsert, insert_only, or replace_all', p_mode;
    end if;

    create temporary table exceptions_to_publish on commit drop as
    select dq.calendar_code, dq.exception_date, dq.is_business_day, dq.description,
           existing.id as existing_id,
           existing.is_business_day is not distinct from dq.is_business_day
           and existing.description is not distinct from dq.description as unchanged
    from ores_dq_calendar_exceptions_artefact_tbl dq
    left join ores_refdata_calendar_exceptions_tbl existing
      on existing.tenant_id = p_target_tenant_id
     and existing.calendar_code = dq.calendar_code
     and existing.exception_date = dq.exception_date
     and existing.valid_to = ores_utility_infinity_timestamp_fn()
    where dq.dataset_id = p_dataset_id
      and dq.tenant_id = ores_utility_system_tenant_id_fn();

    delete from exceptions_to_publish
    where existing_id is not null
      and (p_mode = 'insert_only' or unchanged);
    get diagnostics v_skipped = row_count;

    select count(*) filter (where existing_id is null),
           count(*) filter (where existing_id is not null)
    into v_inserted, v_updated
    from exceptions_to_publish;

    insert into ores_refdata_calendar_exceptions_tbl (
        id, tenant_id, version, calendar_code, exception_date, is_business_day, description,
        modified_by, performed_by, change_reason_code, change_commentary
    )
    select coalesce(p.existing_id, gen_random_uuid()), p_target_tenant_id, 0,
           p.calendar_code, p.exception_date, p.is_business_day, p.description,
           coalesce(ores_iam_current_service_fn(), current_user), current_user,
           'system.external_data_import', 'Imported from DQ dataset: ' || v_dataset_name
    from exceptions_to_publish p;

    if p_mode = 'replace_all' then
        update ores_refdata_calendar_exceptions_tbl e
        set valid_to = clock_timestamp()
        where e.tenant_id = p_target_tenant_id
          and e.valid_to = ores_utility_infinity_timestamp_fn()
          and not exists (
              select 1 from ores_dq_calendar_exceptions_artefact_tbl dq
              where dq.dataset_id = p_dataset_id
                and dq.tenant_id = ores_utility_system_tenant_id_fn()
                and dq.calendar_code = e.calendar_code
                and dq.exception_date = e.exception_date
          );

        get diagnostics v_deleted = row_count;
    end if;

    drop table exceptions_to_publish;

    return query
    select 'inserted'::text, v_inserted
    where v_inserted > 0
    union all select 'updated'::text, v_updated
    where v_updated > 0
    union all select 'skipped'::text, v_skipped
    where v_skipped > 0
    union all select 'deleted'::text, v_deleted
    where v_deleted > 0;
end;
$$ language plpgsql security definer set search_path = public, pg_temp;

-- =============================================================================
-- Tenor schedules
-- =============================================================================

-- Provisioning copies the tenor convention resolutions before any schedule
-- exists in the tenant, so it leaves their schedule_code and
-- schedule_step_count empty. Once the schedules are published, this
-- function sets those columns from the system tenant's rows, for every
-- resolution whose schedule the tenant now has. It does so in every mode,
-- insert_only included: the columns are derived from the schedules, and a
-- tenant has no other way to get them. replace_all closes only the
-- schedules the dataset does not carry, after the upsert, so no schedule a
-- resolution names is closed while the call runs.
-- compass:except(entity_writes/sql_writer) expires=2027-05-18 approver=marco reason=predates the check
create or replace function ores_refdata_publish_tenor_schedules_from_dq_fn(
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
    v_inserted bigint := 0;
    v_updated bigint := 0;
    v_skipped bigint := 0;
    v_deleted bigint := 0;
    v_resolutions bigint := 0;
    v_dataset_name text;
    r record;
    v_exists boolean;
    v_new_version integer;
begin
    perform ores_utility_allow_version_replace_fn();
    select name into v_dataset_name
    from ores_dq_datasets_tbl
    where id = p_dataset_id
      and valid_to = ores_utility_infinity_timestamp_fn();

    if v_dataset_name is null then
        raise exception 'Dataset not found: %', p_dataset_id;
    end if;

    if p_mode not in ('upsert', 'insert_only', 'replace_all') then
        raise exception 'Invalid mode: %. Use upsert, insert_only, or replace_all', p_mode;
    end if;

    for r in
        select
            dq.code,
            dq.name,
            dq.description,
            dq.display_order,
            dq.schedule_source,
            dq.calendar_code,
            dq.diary_entry_type
        from ores_dq_tenor_schedules_artefact_tbl dq
        where dq.dataset_id = p_dataset_id
          and dq.tenant_id = ores_utility_system_tenant_id_fn()
    loop
        select exists (
            select 1 from ores_refdata_tenor_schedules_tbl existing
            where existing.tenant_id = p_target_tenant_id
              and existing.code = r.code
              and existing.valid_to = ores_utility_infinity_timestamp_fn()
        ) into v_exists;

        if p_mode = 'insert_only' and v_exists then
            v_skipped := v_skipped + 1;
            continue;
        end if;

        insert into ores_refdata_tenor_schedules_tbl (
            tenant_id,
            code, version, name, description, display_order,
            schedule_source, calendar_code, diary_entry_type,
            modified_by, performed_by, change_reason_code, change_commentary
        ) values (
            p_target_tenant_id,
            r.code, 0, r.name, r.description, r.display_order,
            r.schedule_source, r.calendar_code, r.diary_entry_type,
            coalesce(ores_iam_current_service_fn(), current_user), current_user, 'system.external_data_import',
            'Imported from DQ dataset: ' || v_dataset_name
        )
        returning version into v_new_version;

        if v_new_version = 1 then
            v_inserted := v_inserted + 1;
        else
            v_updated := v_updated + 1;
        end if;
    end loop;

    if p_mode = 'replace_all' then
        update ores_refdata_tenor_schedules_tbl t
        set valid_to = clock_timestamp()
        where t.tenant_id = p_target_tenant_id
          and t.valid_to = ores_utility_infinity_timestamp_fn()
          and not exists (
              select 1 from ores_dq_tenor_schedules_artefact_tbl dq
              where dq.dataset_id = p_dataset_id
                and dq.tenant_id = ores_utility_system_tenant_id_fn()
                and dq.code = t.code
          );

        get diagnostics v_deleted = row_count;
    end if;

    insert into ores_refdata_tenor_convention_resolutions_tbl (
        convention_code, tenant_id, tenor_code, version,
        anchor_override, offset_unit, offset_multiplier,
        schedule_code, schedule_step_count,
        modified_by, performed_by, change_reason_code, change_commentary
    )
    select
        t.convention_code, t.tenant_id, t.tenor_code, 0,
        t.anchor_override, t.offset_unit, t.offset_multiplier,
        s.schedule_code, s.schedule_step_count,
        coalesce(ores_iam_current_service_fn(), current_user), current_user, 'system.external_data_import',
        'Schedule set from DQ dataset: ' || v_dataset_name
    from ores_refdata_tenor_convention_resolutions_tbl t
    join ores_refdata_tenor_convention_resolutions_tbl s
      on s.tenant_id = ores_utility_system_tenant_id_fn()
     and s.convention_code = t.convention_code
     and s.tenor_code = t.tenor_code
     and s.valid_to = ores_utility_infinity_timestamp_fn()
    where t.tenant_id = p_target_tenant_id
      and t.valid_to = ores_utility_infinity_timestamp_fn()
      and s.schedule_code is not null
      and (t.schedule_code is distinct from s.schedule_code
           or t.schedule_step_count is distinct from s.schedule_step_count)
      and exists (
          select 1 from ores_refdata_tenor_schedules_tbl ts
          where ts.tenant_id = p_target_tenant_id
            and ts.code = s.schedule_code
            and ts.valid_to = ores_utility_infinity_timestamp_fn()
      );

    get diagnostics v_resolutions = row_count;

    return query
    select 'inserted'::text, v_inserted
    where v_inserted > 0
    union all select 'updated'::text, v_updated + v_resolutions
    where v_updated + v_resolutions > 0
    union all select 'skipped'::text, v_skipped
    where v_skipped > 0
    union all select 'deleted'::text, v_deleted
    where v_deleted > 0;
end;
$$ language plpgsql security definer set search_path = public, pg_temp;

-- compass:except(entity_writes/sql_writer) expires=2027-05-18 approver=marco reason=predates the check
create or replace function ores_refdata_publish_currency_calendars_from_dq_fn(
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
    v_inserted bigint := 0;
    v_updated bigint := 0;
    v_skipped bigint := 0;
    v_deleted bigint := 0;
    v_dataset_name text;
    r record;
    v_exists boolean;
    v_new_version integer;
begin
    -- A publish is an upsert by design: it replaces the row it finds.
    -- Stating version 0 asserts the row does not exist, so the publish
    -- asks for the version replace the store grants a bulk writer.
    perform ores_utility_allow_version_replace_fn();
    select name into v_dataset_name
    from ores_dq_datasets_tbl
    where id = p_dataset_id
      and valid_to = ores_utility_infinity_timestamp_fn();

    if v_dataset_name is null then
        raise exception 'Dataset not found: %', p_dataset_id;
    end if;

    if p_mode not in ('upsert', 'insert_only', 'replace_all') then
        raise exception 'Invalid mode: %. Use upsert, insert_only, or replace_all', p_mode;
    end if;

    if p_mode = 'replace_all' then
        update ores_refdata_currency_calendars_tbl
        set valid_to = current_timestamp
        where tenant_id = p_target_tenant_id
          and valid_to = ores_utility_infinity_timestamp_fn();

        get diagnostics v_deleted = row_count;
    end if;

    for r in
        select
            dq.currency_iso_code,
            dq.calendar_code
        from ores_dq_currency_calendars_artefact_tbl dq
        where dq.dataset_id = p_dataset_id
          and dq.tenant_id = ores_utility_system_tenant_id_fn()
    loop
        select exists (
            select 1 from ores_refdata_currency_calendars_tbl existing
            where existing.tenant_id = p_target_tenant_id
              and existing.currency_iso_code = r.currency_iso_code
              and existing.calendar_code = r.calendar_code
              and existing.valid_to = ores_utility_infinity_timestamp_fn()
        ) into v_exists;

        if p_mode = 'insert_only' and v_exists then
            v_skipped := v_skipped + 1;
            continue;
        end if;

        insert into ores_refdata_currency_calendars_tbl (
            tenant_id,
            currency_iso_code, version, calendar_code,
            modified_by, performed_by, change_reason_code, change_commentary
        ) values (
            p_target_tenant_id,
            r.currency_iso_code, 0, r.calendar_code,
            coalesce(ores_iam_current_service_fn(), current_user), current_user, 'system.external_data_import',
            'Imported from DQ dataset: ' || v_dataset_name
        )
        returning version into v_new_version;

        if v_new_version = 1 then
            v_inserted := v_inserted + 1;
        else
            v_updated := v_updated + 1;
        end if;
    end loop;

    return query
    select 'inserted'::text, v_inserted
    where v_inserted > 0
    union all select 'updated'::text, v_updated
    where v_updated > 0
    union all select 'skipped'::text, v_skipped
    where v_skipped > 0
    union all select 'deleted'::text, v_deleted
    where v_deleted > 0;
end;
$$ language plpgsql security definer set search_path = public, pg_temp;

-- compass:except(entity_writes/sql_writer) expires=2027-05-18 approver=marco reason=predates the check
create or replace function ores_refdata_publish_currency_countries_from_dq_fn(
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
    v_inserted bigint := 0;
    v_updated bigint := 0;
    v_skipped bigint := 0;
    v_deleted bigint := 0;
    v_dataset_name text;
    r record;
    v_exists boolean;
    v_new_version integer;
begin
    -- A publish is an upsert by design: it replaces the row it finds.
    -- Stating version 0 asserts the row does not exist, so the publish
    -- asks for the version replace the store grants a bulk writer.
    perform ores_utility_allow_version_replace_fn();
    select name into v_dataset_name
    from ores_dq_datasets_tbl
    where id = p_dataset_id
      and valid_to = ores_utility_infinity_timestamp_fn();

    if v_dataset_name is null then
        raise exception 'Dataset not found: %', p_dataset_id;
    end if;

    if p_mode not in ('upsert', 'insert_only', 'replace_all') then
        raise exception 'Invalid mode: %. Use upsert, insert_only, or replace_all', p_mode;
    end if;

    if p_mode = 'replace_all' then
        update ores_refdata_currency_countries_tbl
        set valid_to = current_timestamp
        where tenant_id = p_target_tenant_id
          and valid_to = ores_utility_infinity_timestamp_fn();

        get diagnostics v_deleted = row_count;
    end if;

    for r in
        select
            dq.currency_iso_code,
            dq.country_alpha2_code
        from ores_dq_currency_countries_artefact_tbl dq
        where dq.dataset_id = p_dataset_id
          and dq.tenant_id = ores_utility_system_tenant_id_fn()
    loop
        select exists (
            select 1 from ores_refdata_currency_countries_tbl existing
            where existing.tenant_id = p_target_tenant_id
              and existing.currency_iso_code = r.currency_iso_code
              and existing.country_alpha2_code = r.country_alpha2_code
              and existing.valid_to = ores_utility_infinity_timestamp_fn()
        ) into v_exists;

        if p_mode = 'insert_only' and v_exists then
            v_skipped := v_skipped + 1;
            continue;
        end if;

        insert into ores_refdata_currency_countries_tbl (
            tenant_id,
            currency_iso_code, version, country_alpha2_code,
            modified_by, performed_by, change_reason_code, change_commentary
        ) values (
            p_target_tenant_id,
            r.currency_iso_code, 0, r.country_alpha2_code,
            coalesce(ores_iam_current_service_fn(), current_user), current_user, 'system.external_data_import',
            'Imported from DQ dataset: ' || v_dataset_name
        )
        returning version into v_new_version;

        if v_new_version = 1 then
            v_inserted := v_inserted + 1;
        else
            v_updated := v_updated + 1;
        end if;
    end loop;

    return query
    select 'inserted'::text, v_inserted
    where v_inserted > 0
    union all select 'updated'::text, v_updated
    where v_updated > 0
    union all select 'skipped'::text, v_skipped
    where v_skipped > 0
    union all select 'deleted'::text, v_deleted
    where v_deleted > 0;
end;
$$ language plpgsql security definer set search_path = public, pg_temp;

-- compass:except(entity_writes/sql_writer) expires=2027-05-18 approver=marco reason=publishes a DQ dataset into the tenant, like every other publish_from_dq function
create or replace function ores_refdata_publish_currency_currency_groups_from_dq_fn(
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
    v_inserted bigint := 0;
    v_updated bigint := 0;
    v_skipped bigint := 0;
    v_deleted bigint := 0;
    v_dataset_name text;
    r record;
    v_exists boolean;
    v_new_version integer;
begin
    -- A publish is an upsert by design: it replaces the row it finds.
    -- Stating version 0 asserts the row does not exist, so the publish
    -- asks for the version replace the store grants a bulk writer.
    perform ores_utility_allow_version_replace_fn();
    select name into v_dataset_name
    from ores_dq_datasets_tbl
    where id = p_dataset_id
      and valid_to = ores_utility_infinity_timestamp_fn();

    if v_dataset_name is null then
        raise exception 'Dataset not found: %', p_dataset_id;
    end if;

    if p_mode not in ('upsert', 'insert_only', 'replace_all') then
        raise exception 'Invalid mode: %. Use upsert, insert_only, or replace_all', p_mode;
    end if;

    if p_mode = 'replace_all' then
        update ores_refdata_currency_currency_groups_tbl
        set valid_to = current_timestamp
        where tenant_id = p_target_tenant_id
          and valid_to = ores_utility_infinity_timestamp_fn();

        get diagnostics v_deleted = row_count;
    end if;

    for r in
        select
            dq.currency_iso_code,
            dq.currency_group_code
        from ores_dq_currency_currency_groups_artefact_tbl dq
        where dq.dataset_id = p_dataset_id
          and dq.tenant_id = ores_utility_system_tenant_id_fn()
    loop
        select exists (
            select 1 from ores_refdata_currency_currency_groups_tbl existing
            where existing.tenant_id = p_target_tenant_id
              and existing.currency_iso_code = r.currency_iso_code
              and existing.currency_group_code = r.currency_group_code
              and existing.valid_to = ores_utility_infinity_timestamp_fn()
        ) into v_exists;

        if p_mode = 'insert_only' and v_exists then
            v_skipped := v_skipped + 1;
            continue;
        end if;

        insert into ores_refdata_currency_currency_groups_tbl (
            tenant_id,
            currency_iso_code, version, currency_group_code,
            modified_by, performed_by, change_reason_code, change_commentary
        ) values (
            p_target_tenant_id,
            r.currency_iso_code, 0, r.currency_group_code,
            coalesce(ores_iam_current_service_fn(), current_user), current_user, 'system.external_data_import',
            'Imported from DQ dataset: ' || v_dataset_name
        )
        returning version into v_new_version;

        if v_new_version = 1 then
            v_inserted := v_inserted + 1;
        else
            v_updated := v_updated + 1;
        end if;
    end loop;

    return query
    select 'inserted'::text, v_inserted
    where v_inserted > 0
    union all select 'updated'::text, v_updated
    where v_updated > 0
    union all select 'skipped'::text, v_skipped
    where v_skipped > 0
    union all select 'deleted'::text, v_deleted
    where v_deleted > 0;
end;
$$ language plpgsql security definer set search_path = public, pg_temp;

-- compass:except(entity_writes/sql_writer) expires=2027-05-18 approver=marco reason=predates the check
create or replace function ores_refdata_publish_currency_pair_convention_calendars_from_dq_fn(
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
    v_inserted bigint := 0;
    v_updated bigint := 0;
    v_skipped bigint := 0;
    v_deleted bigint := 0;
    v_dataset_name text;
    r record;
    v_exists boolean;
    v_new_version integer;
begin
    -- A publish is an upsert by design: it replaces the row it finds.
    -- Stating version 0 asserts the row does not exist, so the publish
    -- asks for the version replace the store grants a bulk writer.
    perform ores_utility_allow_version_replace_fn();
    select name into v_dataset_name
    from ores_dq_datasets_tbl
    where id = p_dataset_id
      and valid_to = ores_utility_infinity_timestamp_fn();

    if v_dataset_name is null then
        raise exception 'Dataset not found: %', p_dataset_id;
    end if;

    if p_mode not in ('upsert', 'insert_only', 'replace_all') then
        raise exception 'Invalid mode: %. Use upsert, insert_only, or replace_all', p_mode;
    end if;

    if p_mode = 'replace_all' then
        update ores_refdata_currency_pair_convention_calendars_tbl
        set valid_to = current_timestamp
        where tenant_id = p_target_tenant_id
          and valid_to = ores_utility_infinity_timestamp_fn();

        get diagnostics v_deleted = row_count;
    end if;

    for r in
        select
            dq.pair_code,
            dq.calendar_code
        from ores_dq_currency_pair_convention_calendars_artefact_tbl dq
        where dq.dataset_id = p_dataset_id
          and dq.tenant_id = ores_utility_system_tenant_id_fn()
    loop
        select exists (
            select 1 from ores_refdata_currency_pair_convention_calendars_tbl existing
            where existing.tenant_id = p_target_tenant_id
              and existing.pair_code = r.pair_code
              and existing.calendar_code = r.calendar_code
              and existing.valid_to = ores_utility_infinity_timestamp_fn()
        ) into v_exists;

        if p_mode = 'insert_only' and v_exists then
            v_skipped := v_skipped + 1;
            continue;
        end if;

        insert into ores_refdata_currency_pair_convention_calendars_tbl (
            tenant_id,
            pair_code, version, calendar_code,
            modified_by, performed_by, change_reason_code, change_commentary
        ) values (
            p_target_tenant_id,
            r.pair_code, 0, r.calendar_code,
            coalesce(ores_iam_current_service_fn(), current_user), current_user, 'system.external_data_import',
            'Imported from DQ dataset: ' || v_dataset_name
        )
        returning version into v_new_version;

        if v_new_version = 1 then
            v_inserted := v_inserted + 1;
        else
            v_updated := v_updated + 1;
        end if;
    end loop;

    return query
    select 'inserted'::text, v_inserted
    where v_inserted > 0
    union all select 'updated'::text, v_updated
    where v_updated > 0
    union all select 'skipped'::text, v_skipped
    where v_skipped > 0
    union all select 'deleted'::text, v_deleted
    where v_deleted > 0;
end;
$$ language plpgsql security definer set search_path = public, pg_temp;

-- =============================================================================
-- Instrument Conventions: refdata.v1.ops.publish_conventions_from_dq
-- =============================================================================

-- One dataset owns every convention kind: one artefact table per live
-- convention table, 23 of them. There is no per-kind publish body. The
-- function walks the kind list and dispatches by name transform,
-- ores_dq_<x>_conventions_artefact_tbl to ores_refdata_<x>_conventions_tbl,
-- so a new kind costs one array entry and one artefact table, not a function.
-- The copied column list is read from the live table itself, so there is no
-- second per-kind list to keep in step either.
--
-- The atomised kinds, the tenor basis swap, the two cross-currency swaps and
-- the commodity future, are not in the kind list: the live shape of each is the central
-- ores_refdata_conventions_tbl plus its part tables, which the
-- one-artefact-to-one-live-table transform cannot express. The function
-- delegates each to its own publisher,
-- ores_refdata_publish_tenor_basis_swap_conventions_from_dq_fn,
-- ores_refdata_publish_xccy_fix_float_conventions_from_dq_fn,
-- ores_refdata_publish_xccy_basis_conventions_from_dq_fn and
-- ores_refdata_publish_commodity_future_conventions_from_dq_fn, and
-- folds the counts they return into its own, so the dataset keeps one entry
-- point, one artefact type and one subject. The dataset is not split because an
-- atomised kind's identity row is staged in the same central artefact table
-- every other kind's identity uses, and a second dataset would duplicate that
-- staging.
--
-- Rows the target party already carries are skipped, so a republish converges
-- on the same set. Ids the engine does not ask for are inert: the engine
-- resolves a convention by id.
--
-- The oresmd_uri column is copied through as staged: a flat kind stages the
-- URI of the one index it names, and an atomised central row stages null
-- because the index an atomised kind names lives on a part. The live write
-- path leaves the column null for every kind, so the seed and the write path agree. See the
-- README under tools/ore_conventions/.
create or replace function ores_refdata_publish_conventions_from_dq_fn(
    p_dataset_id uuid,
    p_target_tenant_id uuid,
    p_mode text default 'upsert',
    p_params jsonb default '{}'::jsonb
)
returns table (action text, record_count bigint) as $$
declare
    v_dataset_name text;
    v_party_id uuid;
    v_kind text;
    v_artefact text;
    v_target text;
    v_has_party boolean;
    v_cols text;
    v_party_target text;
    v_party_expr text;
    v_party_cond text;
    v_commentary text;
    v_staged bigint;
    v_inserted bigint;
    r record;
    v_total_inserted bigint := 0;
    v_total_staged bigint := 0;
    v_atom_inserted bigint := 0;
    v_atom_skipped bigint := 0;
    v_atom_deleted bigint := 0;
    -- The stem of each live table published by copying its artefact table, in
    -- the order published. The calendar members of a swap or ibor index
    -- convention are tables of their own, one row per member calendar.
    v_kinds text[] := array[
        'average_ois_conventions', 'bma_basis_swap_conventions',
        'bond_yield_conventions', 'cds_conventions',
        'cms_spread_option_conventions', 'commodity_forward_conventions',
        'deposit_conventions', 'fra_conventions',
        'future_conventions', 'fx_option_conventions', 'ibor_index_conventions',
        'ibor_index_convention_fixing_calendars', 'inflation_swap_conventions',
        'intraday_power_load_conventions', 'ois_conventions',
        'overnight_index_conventions', 'swap_conventions',
        'swap_convention_fixed_calendars', 'swap_index_conventions',
        'tenor_basis_two_swap_conventions', 'zero_conventions',
        'zero_inflation_index_conventions'];
begin
    perform ores_utility_allow_version_replace_fn();

    select name into v_dataset_name
    from ores_dq_datasets_tbl
    where id = p_dataset_id
      and valid_to = ores_utility_infinity_timestamp_fn();

    if v_dataset_name is null then
        raise exception 'Dataset not found: %', p_dataset_id;
    end if;

    v_party_id := ores_refdata_publish_target_party_fn(p_target_tenant_id, p_params);
    if v_party_id is null then
        return query select 'skipped_no_party'::text, 0::bigint;
        return;
    end if;

    v_commentary := 'Imported from DQ dataset: ' || v_dataset_name;

    foreach v_kind in array v_kinds loop
        v_artefact := format('ores_dq_%s_artefact_tbl', v_kind);
        v_target := format('ores_refdata_%s_tbl', v_kind);

        select exists (
            select 1 from information_schema.columns c
            where c.table_schema = 'public'
              and c.table_name = v_target
              and c.column_name = 'party_id') into v_has_party;

        -- The live table's own data columns, in table order, less the columns
        -- this function stamps. A nullable column, such as oresmd_uri, is
        -- copied as a value rather than dropped.
        select string_agg(format('%I', c.column_name), ', ' order by c.ordinal_position)
               || ','
        into v_cols
        from information_schema.columns c
        where c.table_schema = 'public'
          and c.table_name = v_target
          and c.column_name not in ('tenant_id', 'version', 'party_id',
              'modified_by', 'performed_by', 'acting_agent', 'change_reason_code',
              'change_commentary', 'valid_from', 'valid_to');

        if v_has_party then
            v_party_target := 'party_id,';
            v_party_expr := format('%L::uuid,', v_party_id);
            v_party_cond := format(' and o.party_id = %L::uuid', v_party_id);
        else
            v_party_target := '';
            v_party_expr := '';
            v_party_cond := '';
        end if;

        execute format('select count(*) from %I where dataset_id = $1', v_artefact)
            into v_staged using p_dataset_id;
        v_total_staged := v_total_staged + v_staged;

        -- The publish's own parameters cannot stay bare identifiers in an
        -- EXECUTE string: format() interpolates them as literals instead.
        --
        -- The insert ends in an on conflict do nothing, so a convention whose
        -- identity is already live is a skip. The not exists guard below keeps
        -- a republish from staging the row again, and the version unique index
        -- is the statement's own guarantee when the guard does not see it.
        execute format(
            'insert into %1$I (tenant_id, %2$s version, %3$s modified_by, '
                'performed_by, change_reason_code, change_commentary) '
            'select %8$L::uuid, %4$s 0, %3$s '
                'coalesce(ores_iam_current_service_fn(), current_user), current_user, '
                '''system.external_data_import'', %5$L '
            'from %6$I a '
            'where a.dataset_id = %9$L::uuid '
              'and not exists (select 1 from %1$I o '
                  'where o.tenant_id = %8$L::uuid%7$s '
                    'and o.id = a.id '
                    'and o.valid_to = ores_utility_infinity_timestamp_fn()) '
            'on conflict do nothing',
            v_target, v_party_target, v_cols, v_party_expr, v_commentary,
            v_artefact, v_party_cond,
            p_target_tenant_id::text, p_dataset_id::text);

        get diagnostics v_inserted = row_count;
        v_total_inserted := v_total_inserted + v_inserted;
    end loop;

    -- The atomised kinds have no entry in the kind list above, because their
    -- live shape is not one artefact table to one live table. Each is published
    -- by its own function and its counts are folded into this function's.
    for r in
        select * from ores_refdata_publish_tenor_basis_swap_conventions_from_dq_fn(
            p_dataset_id, p_target_tenant_id, p_mode, p_params)
        union all
        select * from ores_refdata_publish_xccy_fix_float_conventions_from_dq_fn(
            p_dataset_id, p_target_tenant_id, p_mode, p_params)
        union all
        select * from ores_refdata_publish_xccy_basis_conventions_from_dq_fn(
            p_dataset_id, p_target_tenant_id, p_mode, p_params)
        union all
        select * from ores_refdata_publish_commodity_future_conventions_from_dq_fn(
            p_dataset_id, p_target_tenant_id, p_mode, p_params)
    loop
        if r.action = 'inserted' then
            v_atom_inserted := v_atom_inserted + r.record_count;
        elsif r.action = 'skipped' then
            v_atom_skipped := v_atom_skipped + r.record_count;
        elsif r.action = 'deleted' then
            v_atom_deleted := v_atom_deleted + r.record_count;
        end if;
    end loop;

    return query
    select 'inserted'::text, v_total_inserted + v_atom_inserted
    where v_total_inserted + v_atom_inserted > 0
    union all select 'skipped'::text, v_total_staged - v_total_inserted + v_atom_skipped
    where v_total_staged - v_total_inserted + v_atom_skipped > 0
    union all select 'deleted'::text, v_atom_deleted
    where v_atom_deleted > 0;
end;
$$ language plpgsql security definer set search_path = public, pg_temp;

-- =============================================================================
-- Atomised Instrument Conventions: the tenor basis swap composite
-- =============================================================================

-- The tenor basis swap kind is the first atomised convention: its live shape is
-- one central ores_refdata_conventions_tbl row plus exactly one row in one of
-- two mutually exclusive part tables, tenor_basis_swap_pay_receives or
-- tenor_basis_swap_long_shorts. The flat name transform cannot express that
-- shape, so this function owns the kind and the flat publisher delegates to it.
--
-- The staged central row names the convention by (kind, name), never by a uuid;
-- the publish supplies the uuid and the party, as the other party-scoped
-- publishers do. A part names its central row by the same (kind, name) pair.
--
-- A publish makes each staged convention's live part rows exactly the staged
-- ones: the staged part is written when absent, and a live part the staging
-- omits is closed. That second clause is what closes the other leg form when a
-- convention arrives in the other form, so a convention never holds both forms
-- at once. The mode has no effect: like the flat publisher, this one only
-- inserts what is absent.
--
-- Each part insert keeps its guard and ends in on conflict do nothing, as the
-- flat publisher's does: the unique index on the live part is the statement's
-- own guarantee, so a republish inserts nothing even when the guard misses a
-- row. A full run of the SQL tests showed a republish failing on that index now
-- and then, with the guard's inputs the same as on a run that passed.
-- compass:except(entity_writes/sql_writer) expires=2027-05-18 approver=marco reason=the publish-from-dq function of the atomised tenor basis swap convention: it writes the central convention row and its two part tables, as every publish-from-dq function in this baseline writes its own service's tables
create or replace function ores_refdata_publish_tenor_basis_swap_conventions_from_dq_fn(
    p_dataset_id uuid,
    p_target_tenant_id uuid,
    p_mode text default 'upsert',
    p_params jsonb default '{}'::jsonb
)
returns table (action text, record_count bigint) as $$
declare
    v_dataset_name text;
    v_party_id uuid;
    v_commentary text;
    v_staged_central bigint := 0;
    v_staged_part bigint := 0;
    v_inserted_central bigint := 0;
    v_inserted_part bigint := 0;
    v_deleted bigint := 0;
    v_batch bigint := 0;
    r record;
begin
    perform ores_utility_allow_version_replace_fn();

    select name into v_dataset_name
    from ores_dq_datasets_tbl
    where id = p_dataset_id
      and valid_to = ores_utility_infinity_timestamp_fn();

    if v_dataset_name is null then
        raise exception 'Dataset not found: %', p_dataset_id;
    end if;

    v_party_id := ores_refdata_publish_target_party_fn(p_target_tenant_id, p_params);
    if v_party_id is null then
        return query select 'skipped_no_party'::text, 0::bigint;
        return;
    end if;

    v_commentary := 'Imported from DQ dataset: ' || v_dataset_name;

    select count(*) into v_staged_central
    from ores_dq_conventions_artefact_tbl dq
    where dq.dataset_id = p_dataset_id
      and dq.kind_code = 'TENOR_BASIS_SWAP';

    select count(*) into v_staged_part
    from (
        select 1
        from ores_dq_tenor_basis_swap_pay_receives_artefact_tbl a
        where a.dataset_id = p_dataset_id
        union all
        select 1
        from ores_dq_tenor_basis_swap_long_shorts_artefact_tbl a
        where a.dataset_id = p_dataset_id
    ) parts;

    -- The central row is created only when the party holds no live row for the
    -- identity, so a republish leaves the row it already wrote as it is. The
    -- store's trigger stamps the version.
    insert into ores_refdata_conventions_tbl (
        tenant_id, id, version, party_id, kind_code, name, oresmd_uri,
        modified_by, performed_by, change_reason_code, change_commentary
    )
    select
        p_target_tenant_id, gen_random_uuid(), 0, v_party_id,
        dq.kind_code, dq.name, dq.oresmd_uri,
        coalesce(ores_iam_current_service_fn(), current_user), current_user,
        'system.external_data_import', v_commentary
    from ores_dq_conventions_artefact_tbl dq
    where dq.dataset_id = p_dataset_id
      and dq.kind_code = 'TENOR_BASIS_SWAP'
      and not exists (
          select 1 from ores_refdata_conventions_tbl o
          where o.tenant_id = p_target_tenant_id
            and o.party_id = v_party_id
            and o.kind_code = dq.kind_code
            and o.name = dq.name
            and o.valid_to = ores_utility_infinity_timestamp_fn());

    get diagnostics v_inserted_central = row_count;

    -- The paying and receiving part, written only for a convention that has no
    -- live row of that form.
    insert into ores_refdata_tenor_basis_swap_pay_receives_tbl (
        tenant_id, id, version, convention_id, party_id,
        pay_index, pay_frequency, receive_index, receive_frequency,
        spread_on_rec, include_spread, sub_periods_coupon_type,
        pay_is_averaged, rec_is_averaged,
        modified_by, performed_by, change_reason_code, change_commentary
    )
    select
        p_target_tenant_id, gen_random_uuid(), 0, c.id, v_party_id,
        a.pay_index, a.pay_frequency, a.receive_index, a.receive_frequency,
        a.spread_on_rec, a.include_spread, a.sub_periods_coupon_type,
        a.pay_is_averaged, a.rec_is_averaged,
        coalesce(ores_iam_current_service_fn(), current_user), current_user,
        'system.external_data_import', v_commentary
    from ores_dq_tenor_basis_swap_pay_receives_artefact_tbl a
    join ores_refdata_conventions_tbl c
      on c.tenant_id = p_target_tenant_id
     and c.party_id = v_party_id
     and c.kind_code = a.kind_code
     and c.name = a.convention_name
     and c.valid_to = ores_utility_infinity_timestamp_fn()
    where a.dataset_id = p_dataset_id
      and not exists (
          select 1 from ores_refdata_tenor_basis_swap_pay_receives_tbl o
          where o.tenant_id = p_target_tenant_id
            and o.convention_id = c.id
            and o.valid_to = ores_utility_infinity_timestamp_fn())
    on conflict do nothing;

    get diagnostics v_inserted_part = row_count;

    -- The long and short part, written only for a convention that has no live
    -- row of that form.
    insert into ores_refdata_tenor_basis_swap_long_shorts_tbl (
        tenant_id, id, version, convention_id, party_id,
        long_index, long_pay_tenor, short_index, short_pay_tenor,
        spread_on_short, include_spread, sub_periods_coupon_type,
        modified_by, performed_by, change_reason_code, change_commentary
    )
    select
        p_target_tenant_id, gen_random_uuid(), 0, c.id, v_party_id,
        a.long_index, a.long_pay_tenor, a.short_index, a.short_pay_tenor,
        a.spread_on_short, a.include_spread, a.sub_periods_coupon_type,
        coalesce(ores_iam_current_service_fn(), current_user), current_user,
        'system.external_data_import', v_commentary
    from ores_dq_tenor_basis_swap_long_shorts_artefact_tbl a
    join ores_refdata_conventions_tbl c
      on c.tenant_id = p_target_tenant_id
     and c.party_id = v_party_id
     and c.kind_code = a.kind_code
     and c.name = a.convention_name
     and c.valid_to = ores_utility_infinity_timestamp_fn()
    where a.dataset_id = p_dataset_id
      and not exists (
          select 1 from ores_refdata_tenor_basis_swap_long_shorts_tbl o
          where o.tenant_id = p_target_tenant_id
            and o.convention_id = c.id
            and o.valid_to = ores_utility_infinity_timestamp_fn())
    on conflict do nothing;

    get diagnostics v_batch = row_count;
    v_inserted_part := v_inserted_part + v_batch;

    -- A staged convention fills exactly one form. A live part of the other form
    -- is closed, so a convention that arrives in the other form does not keep
    -- both. The part table's delete rule closes the row and bumps the central
    -- version, the way any child write does. The delete is issued one row at a
    -- time because the rule replaces the statement, so ROW_COUNT reports
    -- nothing: the loop's own count is what the publish reports as deleted. The
    -- scope is the conventions this dataset stages: a convention the staging
    -- does not name is left alone.
    for r in
        select o.id
        from ores_refdata_tenor_basis_swap_pay_receives_tbl o
        join ores_refdata_conventions_tbl c on c.id = o.convention_id
        where c.tenant_id = p_target_tenant_id
          and c.party_id = v_party_id
          and c.kind_code = 'TENOR_BASIS_SWAP'
          and c.valid_to = ores_utility_infinity_timestamp_fn()
          and o.tenant_id = p_target_tenant_id
          and o.valid_to = ores_utility_infinity_timestamp_fn()
          and exists (
              select 1 from ores_dq_conventions_artefact_tbl dq
              where dq.dataset_id = p_dataset_id
                and dq.kind_code = 'TENOR_BASIS_SWAP'
                and dq.name = c.name)
          and not exists (
              select 1 from ores_dq_tenor_basis_swap_pay_receives_artefact_tbl a
              where a.dataset_id = p_dataset_id
                and a.kind_code = c.kind_code
                and a.convention_name = c.name)
    loop
        delete from ores_refdata_tenor_basis_swap_pay_receives_tbl
        where tenant_id = p_target_tenant_id
          and id = r.id
          and valid_to = ores_utility_infinity_timestamp_fn();
        v_deleted := v_deleted + 1;
    end loop;

    for r in
        select o.id
        from ores_refdata_tenor_basis_swap_long_shorts_tbl o
        join ores_refdata_conventions_tbl c on c.id = o.convention_id
        where c.tenant_id = p_target_tenant_id
          and c.party_id = v_party_id
          and c.kind_code = 'TENOR_BASIS_SWAP'
          and c.valid_to = ores_utility_infinity_timestamp_fn()
          and o.tenant_id = p_target_tenant_id
          and o.valid_to = ores_utility_infinity_timestamp_fn()
          and exists (
              select 1 from ores_dq_conventions_artefact_tbl dq
              where dq.dataset_id = p_dataset_id
                and dq.kind_code = 'TENOR_BASIS_SWAP'
                and dq.name = c.name)
          and not exists (
              select 1 from ores_dq_tenor_basis_swap_long_shorts_artefact_tbl a
              where a.dataset_id = p_dataset_id
                and a.kind_code = c.kind_code
                and a.convention_name = c.name)
    loop
        delete from ores_refdata_tenor_basis_swap_long_shorts_tbl
        where tenant_id = p_target_tenant_id
          and id = r.id
          and valid_to = ores_utility_infinity_timestamp_fn();
        v_deleted := v_deleted + 1;
    end loop;

    return query
    select 'inserted'::text, v_inserted_central + v_inserted_part
    where v_inserted_central + v_inserted_part > 0
    union all select 'skipped'::text,
        (v_staged_central - v_inserted_central) + (v_staged_part - v_inserted_part)
    where (v_staged_central - v_inserted_central) + (v_staged_part - v_inserted_part) > 0
    union all select 'deleted'::text, v_deleted
    where v_deleted > 0;
end;
$$ language plpgsql security definer set search_path = public, pg_temp;

-- =============================================================================
-- Atomised Instrument Conventions: the cross-currency fix-float composite
-- =============================================================================

-- The cross-currency fix-float kind's live shape is one central
-- ores_refdata_conventions_tbl row plus one row in each of three part tables:
-- the swap terms both legs share, the fixed leg and the floating leg. The flat
-- name transform cannot express that shape, so this function owns the kind and
-- the flat publisher delegates to it.
--
-- The staged central row names the convention by (kind, name), never by a uuid;
-- the publish supplies the uuid and the party. A part names its central row by
-- the same (kind, name) pair. Every convention fills all three parts, so unlike
-- the tenor basis swap there is no other form to close. A part is written only
-- when the convention has no live row of it, and the mode has no effect: like
-- the flat publisher, this one only inserts what is absent.
-- compass:except(entity_writes/sql_writer) expires=2027-05-18 approver=marco reason=the publish-from-dq function of the atomised cross-currency fix-float convention: it writes the central convention row and its three part tables, as the tenor basis swap's publisher does
create or replace function ores_refdata_publish_xccy_fix_float_conventions_from_dq_fn(
    p_dataset_id uuid,
    p_target_tenant_id uuid,
    p_mode text default 'upsert',
    p_params jsonb default '{}'::jsonb
)
returns table (action text, record_count bigint) as $$
declare
    v_dataset_name text;
    v_party_id uuid;
    v_commentary text;
    v_staged_central bigint := 0;
    v_staged_part bigint := 0;
    v_inserted_central bigint := 0;
    v_inserted_part bigint := 0;
    v_batch bigint := 0;
begin
    perform ores_utility_allow_version_replace_fn();

    select name into v_dataset_name
    from ores_dq_datasets_tbl
    where id = p_dataset_id
      and valid_to = ores_utility_infinity_timestamp_fn();

    if v_dataset_name is null then
        raise exception 'Dataset not found: %', p_dataset_id;
    end if;

    v_party_id := ores_refdata_publish_target_party_fn(p_target_tenant_id, p_params);
    if v_party_id is null then
        return query select 'skipped_no_party'::text, 0::bigint;
        return;
    end if;

    v_commentary := 'Imported from DQ dataset: ' || v_dataset_name;

    select count(*) into v_staged_central
    from ores_dq_conventions_artefact_tbl dq
    where dq.dataset_id = p_dataset_id
      and dq.kind_code = 'CROSS_CURRENCY_FIX_FLOAT';

    select count(*) into v_staged_part
    from (
        select 1
        from ores_dq_cross_currency_fix_float_swap_terms_artefact_tbl a
        where a.dataset_id = p_dataset_id
        union all
        select 1
        from ores_dq_cross_currency_fix_float_calendars_artefact_tbl a
        where a.dataset_id = p_dataset_id
        union all
        select 1
        from ores_dq_cross_currency_fix_float_fixed_legs_artefact_tbl a
        where a.dataset_id = p_dataset_id
        union all
        select 1
        from ores_dq_cross_currency_fix_float_float_legs_artefact_tbl a
        where a.dataset_id = p_dataset_id
    ) parts;

    -- The central row is created only when the party holds no live row for the
    -- identity, so a republish leaves the row it already wrote as it is. The
    -- store's trigger stamps the version.
    insert into ores_refdata_conventions_tbl (
        tenant_id, id, version, party_id, kind_code, name, oresmd_uri,
        modified_by, performed_by, change_reason_code, change_commentary
    )
    select
        p_target_tenant_id, gen_random_uuid(), 0, v_party_id,
        dq.kind_code, dq.name, dq.oresmd_uri,
        coalesce(ores_iam_current_service_fn(), current_user), current_user,
        'system.external_data_import', v_commentary
    from ores_dq_conventions_artefact_tbl dq
    where dq.dataset_id = p_dataset_id
      and dq.kind_code = 'CROSS_CURRENCY_FIX_FLOAT'
      and not exists (
          select 1 from ores_refdata_conventions_tbl o
          where o.tenant_id = p_target_tenant_id
            and o.party_id = v_party_id
            and o.kind_code = dq.kind_code
            and o.name = dq.name
            and o.valid_to = ores_utility_infinity_timestamp_fn());

    get diagnostics v_inserted_central = row_count;

    -- The swap terms both legs share.
    insert into ores_refdata_cross_currency_fix_float_swap_terms_tbl (
        tenant_id, id, version, convention_id, party_id,
        settlement_days, settlement_convention, eom, is_resettable,
        modified_by, performed_by, change_reason_code, change_commentary
    )
    select
        p_target_tenant_id, gen_random_uuid(), 0, c.id, v_party_id,
        a.settlement_days, a.settlement_convention, a.eom, a.is_resettable,
        coalesce(ores_iam_current_service_fn(), current_user), current_user,
        'system.external_data_import', v_commentary
    from ores_dq_cross_currency_fix_float_swap_terms_artefact_tbl a
    join ores_refdata_conventions_tbl c
      on c.tenant_id = p_target_tenant_id
     and c.party_id = v_party_id
     and c.kind_code = a.kind_code
     and c.name = a.convention_name
     and c.valid_to = ores_utility_infinity_timestamp_fn()
    where a.dataset_id = p_dataset_id
      and not exists (
          select 1 from ores_refdata_cross_currency_fix_float_swap_terms_tbl o
          where o.tenant_id = p_target_tenant_id
            and o.convention_id = c.id
            and o.valid_to = ores_utility_infinity_timestamp_fn())
    on conflict do nothing;

    get diagnostics v_batch = row_count;
    v_inserted_part := v_inserted_part + v_batch;

    -- The settlement calendar, one row per member of a joint calendar.
    insert into ores_refdata_cross_currency_fix_float_calendars_tbl (
        tenant_id, id, version, convention_id, party_id, calendar_code,
        modified_by, performed_by, change_reason_code, change_commentary
    )
    select
        p_target_tenant_id, gen_random_uuid(), 0, c.id, v_party_id, a.calendar_code,
        coalesce(ores_iam_current_service_fn(), current_user), current_user,
        'system.external_data_import', v_commentary
    from ores_dq_cross_currency_fix_float_calendars_artefact_tbl a
    join ores_refdata_conventions_tbl c
      on c.tenant_id = p_target_tenant_id
     and c.party_id = v_party_id
     and c.kind_code = a.kind_code
     and c.name = a.convention_name
     and c.valid_to = ores_utility_infinity_timestamp_fn()
    where a.dataset_id = p_dataset_id
      and not exists (
          select 1 from ores_refdata_cross_currency_fix_float_calendars_tbl o
          where o.tenant_id = p_target_tenant_id
            and o.convention_id = c.id
            and o.calendar_code = a.calendar_code
            and o.valid_to = ores_utility_infinity_timestamp_fn())
    on conflict do nothing;

    get diagnostics v_batch = row_count;
    v_inserted_part := v_inserted_part + v_batch;

    -- The fixed leg.
    insert into ores_refdata_cross_currency_fix_float_fixed_legs_tbl (
        tenant_id, id, version, convention_id, party_id,
        fixed_currency, fixed_frequency, fixed_convention, fixed_day_count_fraction,
        modified_by, performed_by, change_reason_code, change_commentary
    )
    select
        p_target_tenant_id, gen_random_uuid(), 0, c.id, v_party_id,
        a.fixed_currency, a.fixed_frequency, a.fixed_convention, a.fixed_day_count_fraction,
        coalesce(ores_iam_current_service_fn(), current_user), current_user,
        'system.external_data_import', v_commentary
    from ores_dq_cross_currency_fix_float_fixed_legs_artefact_tbl a
    join ores_refdata_conventions_tbl c
      on c.tenant_id = p_target_tenant_id
     and c.party_id = v_party_id
     and c.kind_code = a.kind_code
     and c.name = a.convention_name
     and c.valid_to = ores_utility_infinity_timestamp_fn()
    where a.dataset_id = p_dataset_id
      and not exists (
          select 1 from ores_refdata_cross_currency_fix_float_fixed_legs_tbl o
          where o.tenant_id = p_target_tenant_id
            and o.convention_id = c.id
            and o.valid_to = ores_utility_infinity_timestamp_fn())
    on conflict do nothing;

    get diagnostics v_batch = row_count;
    v_inserted_part := v_inserted_part + v_batch;

    -- The floating leg.
    insert into ores_refdata_cross_currency_fix_float_float_legs_tbl (
        tenant_id, id, version, convention_id, party_id,
        index, float_index_is_resettable, include_spread, lookback, fixing_days, rate_cutoff, is_averaged, observation_shift,
        modified_by, performed_by, change_reason_code, change_commentary
    )
    select
        p_target_tenant_id, gen_random_uuid(), 0, c.id, v_party_id,
        a.index, a.float_index_is_resettable, a.include_spread, a.lookback, a.fixing_days, a.rate_cutoff, a.is_averaged, a.observation_shift,
        coalesce(ores_iam_current_service_fn(), current_user), current_user,
        'system.external_data_import', v_commentary
    from ores_dq_cross_currency_fix_float_float_legs_artefact_tbl a
    join ores_refdata_conventions_tbl c
      on c.tenant_id = p_target_tenant_id
     and c.party_id = v_party_id
     and c.kind_code = a.kind_code
     and c.name = a.convention_name
     and c.valid_to = ores_utility_infinity_timestamp_fn()
    where a.dataset_id = p_dataset_id
      and not exists (
          select 1 from ores_refdata_cross_currency_fix_float_float_legs_tbl o
          where o.tenant_id = p_target_tenant_id
            and o.convention_id = c.id
            and o.valid_to = ores_utility_infinity_timestamp_fn())
    on conflict do nothing;

    get diagnostics v_batch = row_count;
    v_inserted_part := v_inserted_part + v_batch;

    return query
    select 'inserted'::text, v_inserted_central + v_inserted_part
    where v_inserted_central + v_inserted_part > 0
    union all select 'skipped'::text,
        (v_staged_central - v_inserted_central) + (v_staged_part - v_inserted_part)
    where (v_staged_central - v_inserted_central) + (v_staged_part - v_inserted_part) > 0;
end;
$$ language plpgsql security definer set search_path = public, pg_temp;

-- =============================================================================
-- Atomised Instrument Conventions: the cross-currency basis composite
-- =============================================================================

-- The cross-currency basis kind's live shape is one central
-- ores_refdata_conventions_tbl row plus one row in each of three part tables:
-- the swap terms both legs share, the flat leg and the spread leg. The flat
-- name transform cannot express that shape, so this function owns the kind and
-- the flat publisher delegates to it.
--
-- The staged central row names the convention by (kind, name), never by a uuid;
-- the publish supplies the uuid and the party. A part names its central row by
-- the same (kind, name) pair. Every convention fills all three parts, so unlike
-- the tenor basis swap there is no other form to close. A part is written only
-- when the convention has no live row of it, and the mode has no effect: like
-- the flat publisher, this one only inserts what is absent.
-- compass:except(entity_writes/sql_writer) expires=2027-05-18 approver=marco reason=the publish-from-dq function of the atomised cross-currency basis convention: it writes the central convention row and its three part tables, as the fix-float convention's publisher does
create or replace function ores_refdata_publish_xccy_basis_conventions_from_dq_fn(
    p_dataset_id uuid,
    p_target_tenant_id uuid,
    p_mode text default 'upsert',
    p_params jsonb default '{}'::jsonb
)
returns table (action text, record_count bigint) as $$
declare
    v_dataset_name text;
    v_party_id uuid;
    v_commentary text;
    v_staged_central bigint := 0;
    v_staged_part bigint := 0;
    v_inserted_central bigint := 0;
    v_inserted_part bigint := 0;
    v_batch bigint := 0;
begin
    perform ores_utility_allow_version_replace_fn();

    select name into v_dataset_name
    from ores_dq_datasets_tbl
    where id = p_dataset_id
      and valid_to = ores_utility_infinity_timestamp_fn();

    if v_dataset_name is null then
        raise exception 'Dataset not found: %', p_dataset_id;
    end if;

    v_party_id := ores_refdata_publish_target_party_fn(p_target_tenant_id, p_params);
    if v_party_id is null then
        return query select 'skipped_no_party'::text, 0::bigint;
        return;
    end if;

    v_commentary := 'Imported from DQ dataset: ' || v_dataset_name;

    select count(*) into v_staged_central
    from ores_dq_conventions_artefact_tbl dq
    where dq.dataset_id = p_dataset_id
      and dq.kind_code = 'CROSS_CURRENCY_BASIS';

    select count(*) into v_staged_part
    from (
        select 1
        from ores_dq_cross_currency_basis_swap_terms_artefact_tbl a
        where a.dataset_id = p_dataset_id
        union all
        select 1
        from ores_dq_cross_currency_basis_calendars_artefact_tbl a
        where a.dataset_id = p_dataset_id
        union all
        select 1
        from ores_dq_cross_currency_basis_flat_legs_artefact_tbl a
        where a.dataset_id = p_dataset_id
        union all
        select 1
        from ores_dq_cross_currency_basis_spread_legs_artefact_tbl a
        where a.dataset_id = p_dataset_id
    ) parts;

    -- The central row is created only when the party holds no live row for the
    -- identity, so a republish leaves the row it already wrote as it is. The
    -- store's trigger stamps the version.
    insert into ores_refdata_conventions_tbl (
        tenant_id, id, version, party_id, kind_code, name, oresmd_uri,
        modified_by, performed_by, change_reason_code, change_commentary
    )
    select
        p_target_tenant_id, gen_random_uuid(), 0, v_party_id,
        dq.kind_code, dq.name, dq.oresmd_uri,
        coalesce(ores_iam_current_service_fn(), current_user), current_user,
        'system.external_data_import', v_commentary
    from ores_dq_conventions_artefact_tbl dq
    where dq.dataset_id = p_dataset_id
      and dq.kind_code = 'CROSS_CURRENCY_BASIS'
      and not exists (
          select 1 from ores_refdata_conventions_tbl o
          where o.tenant_id = p_target_tenant_id
            and o.party_id = v_party_id
            and o.kind_code = dq.kind_code
            and o.name = dq.name
            and o.valid_to = ores_utility_infinity_timestamp_fn());

    get diagnostics v_inserted_central = row_count;

    -- The swap terms both legs share.
    insert into ores_refdata_cross_currency_basis_swap_terms_tbl (
        tenant_id, id, version, convention_id, party_id,
        settlement_days, roll_convention, eom, is_resettable,
        modified_by, performed_by, change_reason_code, change_commentary
    )
    select
        p_target_tenant_id, gen_random_uuid(), 0, c.id, v_party_id,
        a.settlement_days, a.roll_convention, a.eom, a.is_resettable,
        coalesce(ores_iam_current_service_fn(), current_user), current_user,
        'system.external_data_import', v_commentary
    from ores_dq_cross_currency_basis_swap_terms_artefact_tbl a
    join ores_refdata_conventions_tbl c
      on c.tenant_id = p_target_tenant_id
     and c.party_id = v_party_id
     and c.kind_code = a.kind_code
     and c.name = a.convention_name
     and c.valid_to = ores_utility_infinity_timestamp_fn()
    where a.dataset_id = p_dataset_id
      and not exists (
          select 1 from ores_refdata_cross_currency_basis_swap_terms_tbl o
          where o.tenant_id = p_target_tenant_id
            and o.convention_id = c.id
            and o.valid_to = ores_utility_infinity_timestamp_fn())
    on conflict do nothing;

    get diagnostics v_batch = row_count;
    v_inserted_part := v_inserted_part + v_batch;

    -- The settlement calendar, one row per member of a joint calendar.
    insert into ores_refdata_cross_currency_basis_calendars_tbl (
        tenant_id, id, version, convention_id, party_id, calendar_code,
        modified_by, performed_by, change_reason_code, change_commentary
    )
    select
        p_target_tenant_id, gen_random_uuid(), 0, c.id, v_party_id, a.calendar_code,
        coalesce(ores_iam_current_service_fn(), current_user), current_user,
        'system.external_data_import', v_commentary
    from ores_dq_cross_currency_basis_calendars_artefact_tbl a
    join ores_refdata_conventions_tbl c
      on c.tenant_id = p_target_tenant_id
     and c.party_id = v_party_id
     and c.kind_code = a.kind_code
     and c.name = a.convention_name
     and c.valid_to = ores_utility_infinity_timestamp_fn()
    where a.dataset_id = p_dataset_id
      and not exists (
          select 1 from ores_refdata_cross_currency_basis_calendars_tbl o
          where o.tenant_id = p_target_tenant_id
            and o.convention_id = c.id
            and o.calendar_code = a.calendar_code
            and o.valid_to = ores_utility_infinity_timestamp_fn())
    on conflict do nothing;

    get diagnostics v_batch = row_count;
    v_inserted_part := v_inserted_part + v_batch;

    -- The flat leg.
    insert into ores_refdata_cross_currency_basis_flat_legs_tbl (
        tenant_id, id, version, convention_id, party_id,
        flat_index, flat_index_is_resettable, flat_tenor, flat_payment_lag, flat_include_spread, flat_lookback, flat_fixing_days, flat_rate_cutoff, flat_is_averaged, flat_observation_shift,
        modified_by, performed_by, change_reason_code, change_commentary
    )
    select
        p_target_tenant_id, gen_random_uuid(), 0, c.id, v_party_id,
        a.flat_index, a.flat_index_is_resettable, a.flat_tenor, a.flat_payment_lag, a.flat_include_spread, a.flat_lookback, a.flat_fixing_days, a.flat_rate_cutoff, a.flat_is_averaged, a.flat_observation_shift,
        coalesce(ores_iam_current_service_fn(), current_user), current_user,
        'system.external_data_import', v_commentary
    from ores_dq_cross_currency_basis_flat_legs_artefact_tbl a
    join ores_refdata_conventions_tbl c
      on c.tenant_id = p_target_tenant_id
     and c.party_id = v_party_id
     and c.kind_code = a.kind_code
     and c.name = a.convention_name
     and c.valid_to = ores_utility_infinity_timestamp_fn()
    where a.dataset_id = p_dataset_id
      and not exists (
          select 1 from ores_refdata_cross_currency_basis_flat_legs_tbl o
          where o.tenant_id = p_target_tenant_id
            and o.convention_id = c.id
            and o.valid_to = ores_utility_infinity_timestamp_fn())
    on conflict do nothing;

    get diagnostics v_batch = row_count;
    v_inserted_part := v_inserted_part + v_batch;

    -- The spread leg.
    insert into ores_refdata_cross_currency_basis_spread_legs_tbl (
        tenant_id, id, version, convention_id, party_id,
        spread_index, spread_tenor, spread_payment_lag, spread_include_spread, spread_lookback, spread_fixing_days, spread_rate_cutoff, spread_is_averaged, spread_observation_shift,
        modified_by, performed_by, change_reason_code, change_commentary
    )
    select
        p_target_tenant_id, gen_random_uuid(), 0, c.id, v_party_id,
        a.spread_index, a.spread_tenor, a.spread_payment_lag, a.spread_include_spread, a.spread_lookback, a.spread_fixing_days, a.spread_rate_cutoff, a.spread_is_averaged, a.spread_observation_shift,
        coalesce(ores_iam_current_service_fn(), current_user), current_user,
        'system.external_data_import', v_commentary
    from ores_dq_cross_currency_basis_spread_legs_artefact_tbl a
    join ores_refdata_conventions_tbl c
      on c.tenant_id = p_target_tenant_id
     and c.party_id = v_party_id
     and c.kind_code = a.kind_code
     and c.name = a.convention_name
     and c.valid_to = ores_utility_infinity_timestamp_fn()
    where a.dataset_id = p_dataset_id
      and not exists (
          select 1 from ores_refdata_cross_currency_basis_spread_legs_tbl o
          where o.tenant_id = p_target_tenant_id
            and o.convention_id = c.id
            and o.valid_to = ores_utility_infinity_timestamp_fn())
    on conflict do nothing;

    get diagnostics v_batch = row_count;
    v_inserted_part := v_inserted_part + v_batch;

    return query
    select 'inserted'::text, v_inserted_central + v_inserted_part
    where v_inserted_central + v_inserted_part > 0
    union all select 'skipped'::text,
        (v_staged_central - v_inserted_central) + (v_staged_part - v_inserted_part)
    where (v_staged_central - v_inserted_central) + (v_staged_part - v_inserted_part) > 0;
end;
$$ language plpgsql security definer set search_path = public, pg_temp;

-- =============================================================================
-- Atomised Instrument Conventions: the commodity future composite
-- =============================================================================

-- The commodity future kind's live shape is one central
-- ores_refdata_conventions_tbl row, its contract terms, and up to one row in
-- each of four optional part tables: the expiry anchor, the option expiry, the
-- off-peak power index and the averaging data. The flat name transform cannot
-- express that shape, so this function owns the kind and the flat publisher
-- delegates to it.
--
-- The staged central row names the convention by (kind, name), never by a uuid;
-- the publish supplies the uuid and the party. A part names its central row by
-- the same (kind, name) pair. A convention stages only the parts it states, and
-- the optional parts are not alternatives, so there is no other form to close. A part is written only
-- when the convention has no live row of it, and the mode has no effect: like
-- the flat publisher, this one only inserts what is absent.
-- compass:except(entity_writes/sql_writer) expires=2027-05-18 approver=marco reason=the publish-from-dq function of the atomised commodity future convention: it writes the central convention row, its contract terms and its four optional part tables, as the cross-currency basis convention's publisher does
create or replace function ores_refdata_publish_commodity_future_conventions_from_dq_fn(
    p_dataset_id uuid,
    p_target_tenant_id uuid,
    p_mode text default 'upsert',
    p_params jsonb default '{}'::jsonb
)
returns table (action text, record_count bigint) as $$
declare
    v_dataset_name text;
    v_party_id uuid;
    v_commentary text;
    v_staged_central bigint := 0;
    v_staged_part bigint := 0;
    v_inserted_central bigint := 0;
    v_inserted_part bigint := 0;
    v_batch bigint := 0;
begin
    perform ores_utility_allow_version_replace_fn();

    select name into v_dataset_name
    from ores_dq_datasets_tbl
    where id = p_dataset_id
      and valid_to = ores_utility_infinity_timestamp_fn();

    if v_dataset_name is null then
        raise exception 'Dataset not found: %', p_dataset_id;
    end if;

    v_party_id := ores_refdata_publish_target_party_fn(p_target_tenant_id, p_params);
    if v_party_id is null then
        return query select 'skipped_no_party'::text, 0::bigint;
        return;
    end if;

    v_commentary := 'Imported from DQ dataset: ' || v_dataset_name;

    select count(*) into v_staged_central
    from ores_dq_conventions_artefact_tbl dq
    where dq.dataset_id = p_dataset_id
      and dq.kind_code = 'COMMODITY_FUTURE';

    select count(*) into v_staged_part
    from (
        select 1
        from ores_dq_commodity_future_contract_terms_artefact_tbl a
        where a.dataset_id = p_dataset_id
        union all
        select 1
        from ores_dq_commodity_future_expiry_anchors_artefact_tbl a
        where a.dataset_id = p_dataset_id
        union all
        select 1
        from ores_dq_commodity_future_option_expiries_artefact_tbl a
        where a.dataset_id = p_dataset_id
        union all
        select 1
        from ores_dq_commodity_future_off_peak_indexes_artefact_tbl a
        where a.dataset_id = p_dataset_id
        union all
        select 1
        from ores_dq_commodity_future_averaging_terms_artefact_tbl a
        where a.dataset_id = p_dataset_id
    ) parts;

    -- The central row is created only when the party holds no live row for the
    -- identity, so a republish leaves the row it already wrote as it is. The
    -- store's trigger stamps the version.
    insert into ores_refdata_conventions_tbl (
        tenant_id, id, version, party_id, kind_code, name, oresmd_uri,
        modified_by, performed_by, change_reason_code, change_commentary
    )
    select
        p_target_tenant_id, gen_random_uuid(), 0, v_party_id,
        dq.kind_code, dq.name, dq.oresmd_uri,
        coalesce(ores_iam_current_service_fn(), current_user), current_user,
        'system.external_data_import', v_commentary
    from ores_dq_conventions_artefact_tbl dq
    where dq.dataset_id = p_dataset_id
      and dq.kind_code = 'COMMODITY_FUTURE'
      and not exists (
          select 1 from ores_refdata_conventions_tbl o
          where o.tenant_id = p_target_tenant_id
            and o.party_id = v_party_id
            and o.kind_code = dq.kind_code
            and o.name = dq.name
            and o.valid_to = ores_utility_infinity_timestamp_fn());

    get diagnostics v_inserted_central = row_count;

    -- The contract terms every convention fills.
    insert into ores_refdata_commodity_future_contract_terms_tbl (
        tenant_id, id, version, convention_id, party_id,
        contract_frequency, calendar, expiry_calendar, expiry_month_lag, one_contract_month, offset_days, business_day_convention, adjust_before_offset, is_averaging, valid_contract_months, hours_per_day, index_name, savings_time, delivery_location, balance_of_the_month, balance_of_the_month_pricing_calendar, prohibited_expiries, future_continuation_mappings,
        modified_by, performed_by, change_reason_code, change_commentary
    )
    select
        p_target_tenant_id, gen_random_uuid(), 0, c.id, v_party_id,
        a.contract_frequency, a.calendar, a.expiry_calendar, a.expiry_month_lag, a.one_contract_month, a.offset_days, a.business_day_convention, a.adjust_before_offset, a.is_averaging, a.valid_contract_months, a.hours_per_day, a.index_name, a.savings_time, a.delivery_location, a.balance_of_the_month, a.balance_of_the_month_pricing_calendar, a.prohibited_expiries, a.future_continuation_mappings,
        coalesce(ores_iam_current_service_fn(), current_user), current_user,
        'system.external_data_import', v_commentary
    from ores_dq_commodity_future_contract_terms_artefact_tbl a
    join ores_refdata_conventions_tbl c
      on c.tenant_id = p_target_tenant_id
     and c.party_id = v_party_id
     and c.kind_code = a.kind_code
     and c.name = a.convention_name
     and c.valid_to = ores_utility_infinity_timestamp_fn()
    where a.dataset_id = p_dataset_id
      and not exists (
          select 1 from ores_refdata_commodity_future_contract_terms_tbl o
          where o.tenant_id = p_target_tenant_id
            and o.convention_id = c.id
            and o.valid_to = ores_utility_infinity_timestamp_fn())
    on conflict do nothing;

    get diagnostics v_batch = row_count;
    v_inserted_part := v_inserted_part + v_batch;

    -- The expiry anchor, when the convention states one.
    insert into ores_refdata_commodity_future_expiry_anchors_tbl (
        tenant_id, id, version, convention_id, party_id,
        anchor_day_of_month, anchor_calendar_days_before, anchor_business_days_after, anchor_nth_nth, anchor_nth_weekday, anchor_last_weekday, anchor_weekly_day_of_the_week,
        modified_by, performed_by, change_reason_code, change_commentary
    )
    select
        p_target_tenant_id, gen_random_uuid(), 0, c.id, v_party_id,
        a.anchor_day_of_month, a.anchor_calendar_days_before, a.anchor_business_days_after, a.anchor_nth_nth, a.anchor_nth_weekday, a.anchor_last_weekday, a.anchor_weekly_day_of_the_week,
        coalesce(ores_iam_current_service_fn(), current_user), current_user,
        'system.external_data_import', v_commentary
    from ores_dq_commodity_future_expiry_anchors_artefact_tbl a
    join ores_refdata_conventions_tbl c
      on c.tenant_id = p_target_tenant_id
     and c.party_id = v_party_id
     and c.kind_code = a.kind_code
     and c.name = a.convention_name
     and c.valid_to = ores_utility_infinity_timestamp_fn()
    where a.dataset_id = p_dataset_id
      and not exists (
          select 1 from ores_refdata_commodity_future_expiry_anchors_tbl o
          where o.tenant_id = p_target_tenant_id
            and o.convention_id = c.id
            and o.valid_to = ores_utility_infinity_timestamp_fn())
    on conflict do nothing;

    get diagnostics v_batch = row_count;
    v_inserted_part := v_inserted_part + v_batch;

    -- The option expiry, when the convention states options.
    insert into ores_refdata_commodity_future_option_expiries_tbl (
        tenant_id, id, version, convention_id, party_id,
        option_expiry_month_lag, option_contract_frequency, option_expiry_offset, option_calendar_days_before, option_min_business_days_before, option_expiry_day, option_nth_nth, option_nth_weekday, option_expiry_last_weekday_of_month, option_expiry_weekly_day_of_the_week, option_business_day_convention, option_underlying_future_convention, option_continuation_mappings,
        modified_by, performed_by, change_reason_code, change_commentary
    )
    select
        p_target_tenant_id, gen_random_uuid(), 0, c.id, v_party_id,
        a.option_expiry_month_lag, a.option_contract_frequency, a.option_expiry_offset, a.option_calendar_days_before, a.option_min_business_days_before, a.option_expiry_day, a.option_nth_nth, a.option_nth_weekday, a.option_expiry_last_weekday_of_month, a.option_expiry_weekly_day_of_the_week, a.option_business_day_convention, a.option_underlying_future_convention, a.option_continuation_mappings,
        coalesce(ores_iam_current_service_fn(), current_user), current_user,
        'system.external_data_import', v_commentary
    from ores_dq_commodity_future_option_expiries_artefact_tbl a
    join ores_refdata_conventions_tbl c
      on c.tenant_id = p_target_tenant_id
     and c.party_id = v_party_id
     and c.kind_code = a.kind_code
     and c.name = a.convention_name
     and c.valid_to = ores_utility_infinity_timestamp_fn()
    where a.dataset_id = p_dataset_id
      and not exists (
          select 1 from ores_refdata_commodity_future_option_expiries_tbl o
          where o.tenant_id = p_target_tenant_id
            and o.convention_id = c.id
            and o.valid_to = ores_utility_infinity_timestamp_fn())
    on conflict do nothing;

    get diagnostics v_batch = row_count;
    v_inserted_part := v_inserted_part + v_batch;

    -- The off-peak power index, when the convention is a power future.
    insert into ores_refdata_commodity_future_off_peak_indexes_tbl (
        tenant_id, id, version, convention_id, party_id,
        off_peak_index, peak_index, off_peak_hours, peak_calendar,
        modified_by, performed_by, change_reason_code, change_commentary
    )
    select
        p_target_tenant_id, gen_random_uuid(), 0, c.id, v_party_id,
        a.off_peak_index, a.peak_index, a.off_peak_hours, a.peak_calendar,
        coalesce(ores_iam_current_service_fn(), current_user), current_user,
        'system.external_data_import', v_commentary
    from ores_dq_commodity_future_off_peak_indexes_artefact_tbl a
    join ores_refdata_conventions_tbl c
      on c.tenant_id = p_target_tenant_id
     and c.party_id = v_party_id
     and c.kind_code = a.kind_code
     and c.name = a.convention_name
     and c.valid_to = ores_utility_infinity_timestamp_fn()
    where a.dataset_id = p_dataset_id
      and not exists (
          select 1 from ores_refdata_commodity_future_off_peak_indexes_tbl o
          where o.tenant_id = p_target_tenant_id
            and o.convention_id = c.id
            and o.valid_to = ores_utility_infinity_timestamp_fn())
    on conflict do nothing;

    get diagnostics v_batch = row_count;
    v_inserted_part := v_inserted_part + v_batch;

    -- The averaging data, when the future averages.
    insert into ores_refdata_commodity_future_averaging_terms_tbl (
        tenant_id, id, version, convention_id, party_id,
        averaging_commodity_name, averaging_period, averaging_pricing_calendar, averaging_conventions, averaging_use_business_days, averaging_delivery_roll_days, averaging_future_month_offset, averaging_daily_expiry_offset,
        modified_by, performed_by, change_reason_code, change_commentary
    )
    select
        p_target_tenant_id, gen_random_uuid(), 0, c.id, v_party_id,
        a.averaging_commodity_name, a.averaging_period, a.averaging_pricing_calendar, a.averaging_conventions, a.averaging_use_business_days, a.averaging_delivery_roll_days, a.averaging_future_month_offset, a.averaging_daily_expiry_offset,
        coalesce(ores_iam_current_service_fn(), current_user), current_user,
        'system.external_data_import', v_commentary
    from ores_dq_commodity_future_averaging_terms_artefact_tbl a
    join ores_refdata_conventions_tbl c
      on c.tenant_id = p_target_tenant_id
     and c.party_id = v_party_id
     and c.kind_code = a.kind_code
     and c.name = a.convention_name
     and c.valid_to = ores_utility_infinity_timestamp_fn()
    where a.dataset_id = p_dataset_id
      and not exists (
          select 1 from ores_refdata_commodity_future_averaging_terms_tbl o
          where o.tenant_id = p_target_tenant_id
            and o.convention_id = c.id
            and o.valid_to = ores_utility_infinity_timestamp_fn())
    on conflict do nothing;

    get diagnostics v_batch = row_count;
    v_inserted_part := v_inserted_part + v_batch;

    return query
    select 'inserted'::text, v_inserted_central + v_inserted_part
    where v_inserted_central + v_inserted_part > 0
    union all select 'skipped'::text,
        (v_staged_central - v_inserted_central) + (v_staged_part - v_inserted_part)
    where (v_staged_central - v_inserted_central) + (v_staged_part - v_inserted_part) > 0;
end;
$$ language plpgsql security definer set search_path = public, pg_temp;

/**
 * Publishes the contacts of a party from a DQ dataset.
 *
 * A dataset of contacts is scoped to the party a publish names, so it stages
 * no party. Each staged contact is written for the target party. A contact
 * whose type the party already holds is skipped, and so is a contact that
 * would be a second primary one. A publish only inserts.
 */
-- compass:except(entity_writes/sql_writer) expires=2027-05-18 approver=marco reason=publishes a DQ dataset into the party a publish names, like every other publish_from_dq function
create or replace function ores_refdata_publish_party_contact_informations_from_dq_fn(
    p_dataset_id uuid,
    p_target_tenant_id uuid,
    p_mode text default 'upsert',
    p_params jsonb default '{}'::jsonb
)
returns table (action text, record_count bigint) as $$
declare
    v_dataset_name text;
    v_party_id uuid;
    v_staged bigint;
    v_inserted bigint;
begin
    select name into v_dataset_name
    from ores_dq_datasets_tbl
    where id = p_dataset_id
      and valid_to = ores_utility_infinity_timestamp_fn();

    if v_dataset_name is null then
        raise exception 'Dataset not found: %', p_dataset_id;
    end if;

    v_party_id := ores_refdata_publish_target_party_fn(p_target_tenant_id, p_params);
    if v_party_id is null then
        return query select 'skipped_no_party'::text, 0::bigint;
        return;
    end if;

    select count(*) into v_staged
    from ores_dq_party_contact_informations_artefact_tbl
    where dataset_id = p_dataset_id;

    insert into ores_refdata_party_contact_informations_tbl (
        tenant_id, id, version, party_id, contact_type,
        street_line_1, street_line_2, city, state, country_code, postal_code,
        phone, email, web_page, is_primary,
        modified_by, performed_by, change_reason_code, change_commentary
    )
    select
        p_target_tenant_id, gen_random_uuid(), 0, v_party_id, a.contact_type,
        a.street_line_1, a.street_line_2, a.city, a.state, a.country_code,
        a.postal_code, a.phone, a.email, a.web_page, a.is_primary,
        coalesce(ores_iam_current_service_fn(), current_user), current_user,
        'system.external_data_import', 'Imported from DQ dataset: ' || v_dataset_name
    from ores_dq_party_contact_informations_artefact_tbl a
    where a.dataset_id = p_dataset_id
      and not exists (
        select 1 from ores_refdata_party_contact_informations_tbl o
        where o.tenant_id = p_target_tenant_id
          and o.party_id = v_party_id
          and o.contact_type = a.contact_type
          and o.valid_to = ores_utility_infinity_timestamp_fn())
      and (not a.is_primary or not exists (
        select 1 from ores_refdata_party_contact_informations_tbl o
        where o.tenant_id = p_target_tenant_id
          and o.party_id = v_party_id
          and o.is_primary
          and o.valid_to = ores_utility_infinity_timestamp_fn()));

    get diagnostics v_inserted = row_count;

    return query
    select 'inserted'::text, v_inserted
    where v_inserted > 0
    union all select 'skipped'::text, v_staged - v_inserted
    where v_staged - v_inserted > 0;
end;
$$ language plpgsql security definer set search_path = public, pg_temp;

/**
 * Publishes the countries a party works in from a DQ dataset.
 *
 * A dataset of countries is scoped to the party a publish names, so it stages
 * the country only. A country the tenant does not hold, and one the party
 * already works in, are skipped. A publish only inserts.
 */
-- compass:except(entity_writes/sql_writer) expires=2027-05-18 approver=marco reason=publishes a DQ dataset into the party a publish names, like every other publish_from_dq function
create or replace function ores_refdata_publish_party_countries_from_dq_fn(
    p_dataset_id uuid,
    p_target_tenant_id uuid,
    p_mode text default 'upsert',
    p_params jsonb default '{}'::jsonb
)
returns table (action text, record_count bigint) as $$
declare
    v_dataset_name text;
    v_party_id uuid;
    v_staged bigint;
    v_inserted bigint;
begin
    select name into v_dataset_name
    from ores_dq_datasets_tbl
    where id = p_dataset_id
      and valid_to = ores_utility_infinity_timestamp_fn();

    if v_dataset_name is null then
        raise exception 'Dataset not found: %', p_dataset_id;
    end if;

    v_party_id := ores_refdata_publish_target_party_fn(p_target_tenant_id, p_params);
    if v_party_id is null then
        return query select 'skipped_no_party'::text, 0::bigint;
        return;
    end if;

    select count(*) into v_staged
    from ores_dq_party_countries_artefact_tbl
    where dataset_id = p_dataset_id;

    insert into ores_refdata_party_countries_tbl (
        tenant_id, party_id, version, country_alpha2_code,
        modified_by, performed_by, change_reason_code, change_commentary
    )
    select distinct
        p_target_tenant_id, v_party_id, 0, a.country_alpha2_code,
        coalesce(ores_iam_current_service_fn(), current_user), current_user,
        'system.external_data_import', 'Imported from DQ dataset: ' || v_dataset_name
    from ores_dq_party_countries_artefact_tbl a
    join ores_refdata_countries_tbl c
      on c.tenant_id = p_target_tenant_id
     and c.alpha2_code = a.country_alpha2_code
     and c.valid_to = ores_utility_infinity_timestamp_fn()
    where a.dataset_id = p_dataset_id
      and not exists (
        select 1 from ores_refdata_party_countries_tbl o
        where o.tenant_id = p_target_tenant_id
          and o.party_id = v_party_id
          and o.country_alpha2_code = a.country_alpha2_code
          and o.valid_to = ores_utility_infinity_timestamp_fn());

    get diagnostics v_inserted = row_count;

    return query
    select 'inserted'::text, v_inserted
    where v_inserted > 0
    union all select 'skipped'::text, v_staged - v_inserted
    where v_staged - v_inserted > 0;
end;
$$ language plpgsql security definer set search_path = public, pg_temp;

/**
 * Publishes the currencies a party works in from a DQ dataset.
 *
 * A dataset of currencies is scoped to the party a publish names, so it stages
 * the currency only. A currency the tenant does not hold, and one the party
 * already works in, are skipped. A publish only inserts.
 */
-- compass:except(entity_writes/sql_writer) expires=2027-05-18 approver=marco reason=publishes a DQ dataset into the party a publish names, like every other publish_from_dq function
create or replace function ores_refdata_publish_party_currencies_from_dq_fn(
    p_dataset_id uuid,
    p_target_tenant_id uuid,
    p_mode text default 'upsert',
    p_params jsonb default '{}'::jsonb
)
returns table (action text, record_count bigint) as $$
declare
    v_dataset_name text;
    v_party_id uuid;
    v_staged bigint;
    v_inserted bigint;
begin
    select name into v_dataset_name
    from ores_dq_datasets_tbl
    where id = p_dataset_id
      and valid_to = ores_utility_infinity_timestamp_fn();

    if v_dataset_name is null then
        raise exception 'Dataset not found: %', p_dataset_id;
    end if;

    v_party_id := ores_refdata_publish_target_party_fn(p_target_tenant_id, p_params);
    if v_party_id is null then
        return query select 'skipped_no_party'::text, 0::bigint;
        return;
    end if;

    select count(*) into v_staged
    from ores_dq_party_currencies_artefact_tbl
    where dataset_id = p_dataset_id;

    insert into ores_refdata_party_currencies_tbl (
        tenant_id, party_id, version, currency_iso_code,
        modified_by, performed_by, change_reason_code, change_commentary
    )
    select distinct
        p_target_tenant_id, v_party_id, 0, a.currency_iso_code,
        coalesce(ores_iam_current_service_fn(), current_user), current_user,
        'system.external_data_import', 'Imported from DQ dataset: ' || v_dataset_name
    from ores_dq_party_currencies_artefact_tbl a
    join ores_refdata_currencies_tbl c
      on c.tenant_id = p_target_tenant_id
     and c.iso_code = a.currency_iso_code
     and c.valid_to = ores_utility_infinity_timestamp_fn()
    where a.dataset_id = p_dataset_id
      and not exists (
        select 1 from ores_refdata_party_currencies_tbl o
        where o.tenant_id = p_target_tenant_id
          and o.party_id = v_party_id
          and o.currency_iso_code = a.currency_iso_code
          and o.valid_to = ores_utility_infinity_timestamp_fn());

    get diagnostics v_inserted = row_count;

    return query
    select 'inserted'::text, v_inserted
    where v_inserted > 0
    union all select 'skipped'::text, v_staged - v_inserted
    where v_staged - v_inserted > 0;
end;
$$ language plpgsql security definer set search_path = public, pg_temp;

/**
 * Publishes the counterparties a party may trade with from a DQ dataset.
 *
 * A dataset of counterparties is scoped to the party a publish names, so it
 * stages the counterparty only, by LEI, because a counterparty id differs from
 * tenant to tenant. A LEI that no counterparty of the tenant holds, and a
 * counterparty the party can already see, are skipped. A publish only inserts.
 */
-- compass:except(entity_writes/sql_writer) expires=2027-05-18 approver=marco reason=publishes a DQ dataset into the party a publish names, like every other publish_from_dq function
create or replace function ores_refdata_publish_party_counterparties_from_dq_fn(
    p_dataset_id uuid,
    p_target_tenant_id uuid,
    p_mode text default 'upsert',
    p_params jsonb default '{}'::jsonb
)
returns table (action text, record_count bigint) as $$
declare
    v_dataset_name text;
    v_party_id uuid;
    v_staged bigint;
    v_inserted bigint;
begin
    select name into v_dataset_name
    from ores_dq_datasets_tbl
    where id = p_dataset_id
      and valid_to = ores_utility_infinity_timestamp_fn();

    if v_dataset_name is null then
        raise exception 'Dataset not found: %', p_dataset_id;
    end if;

    v_party_id := ores_refdata_publish_target_party_fn(p_target_tenant_id, p_params);
    if v_party_id is null then
        return query select 'skipped_no_party'::text, 0::bigint;
        return;
    end if;

    select count(*) into v_staged
    from ores_dq_party_counterparties_artefact_tbl
    where dataset_id = p_dataset_id;

    insert into ores_refdata_party_counterparties_tbl (
        tenant_id, party_id, version, counterparty_id,
        modified_by, performed_by, change_reason_code, change_commentary
    )
    select distinct
        p_target_tenant_id, v_party_id, 0, ci.counterparty_id,
        coalesce(ores_iam_current_service_fn(), current_user), current_user,
        'system.external_data_import', 'Imported from DQ dataset: ' || v_dataset_name
    from ores_dq_party_counterparties_artefact_tbl a
    join ores_refdata_counterparty_identifiers_tbl ci
      on ci.tenant_id = p_target_tenant_id
     and ci.id_scheme = 'LEI'
     and ci.id_value = a.counterparty_lei
     and ci.valid_to = ores_utility_infinity_timestamp_fn()
    where a.dataset_id = p_dataset_id
      and not exists (
        select 1 from ores_refdata_party_counterparties_tbl o
        where o.tenant_id = p_target_tenant_id
          and o.party_id = v_party_id
          and o.counterparty_id = ci.counterparty_id
          and o.valid_to = ores_utility_infinity_timestamp_fn());

    get diagnostics v_inserted = row_count;

    return query
    select 'inserted'::text, v_inserted
    where v_inserted > 0
    union all select 'skipped'::text, v_staged - v_inserted
    where v_staged - v_inserted > 0;
end;
$$ language plpgsql security definer set search_path = public, pg_temp;

-- =============================================================================
-- Curve configuration: refdata.v1.ops.publish_curve_configuration_from_dq
-- =============================================================================

-- A curve configuration document is a header and the rows of the further tables
-- that reference it, directly or through a curve definition. The shared document
-- publish copies each staged table into its live table in the order the document
-- store writes them, re-keying every uuid for the party, so a definition still
-- points at its configuration and a curve at its definition.
--
-- The curves the document defines are also named by the trades that discount on
-- them, and a name is a market series. The curves' own definer is this document,
-- so it publishes their series: the party's curves exist in the market as soon as
-- the party's configuration does, and the validator that refuses a trade naming a
-- curve the market does not hold has something to validate against.
create or replace function ores_refdata_publish_curve_configuration_from_dq_fn(
    p_dataset_id uuid,
    p_target_tenant_id uuid,
    p_mode text default 'upsert',
    p_params jsonb default '{}'::jsonb
)
returns table (action text, record_count bigint) as $$
declare
    v_party_id uuid;
    v_curves jsonb;
begin
    v_party_id := ores_refdata_publish_target_party_fn(p_target_tenant_id, p_params);
    if v_party_id is null then
        return query select 'skipped_no_party'::text, 0::bigint;
        return;
    end if;

    return query
    select * from ores_dq_publish_configuration_document_fn(
        p_dataset_id, p_target_tenant_id, v_party_id,
        'curve_configuration', 'ores.refdata', 'ores_refdata_',
        array['curve_configurations', 'curve_configuration_sections', 'curve_global_reports',
              'curve_definitions', 'yield_curve_configs', 'equity_curve_configs',
              'default_curve_configs', 'default_curve_configurations', 'inflation_curve_configs',
              'default_curve_market_terms', 'default_curve_cds_terms', 'default_curve_benchmarks',
              'default_curve_transition_matrices', 'default_curve_yield_reinterpretations',
              'inflation_seasonalities', 'inflation_seasonality_factors',
              'curve_security_configs',
              'intraday_power_curve_configs', 'fx_volatility_configs', 'fx_volatility_smiles',
              'base_correlation_configs',
              'curve_correlation_configs', 'curve_report_configurations', 'cds_volatility_configs',
              'cds_volatility_terms', 'curve_volatility_configs',
              'inflation_cap_floor_volatility_configs', 'swaption_volatility_configs',
              'swaption_volatility_smiles',
              'cap_floor_volatility_configs', 'curve_parametric_smiles',
              'curve_parametric_smile_parameters', 'equity_volatility_configs',
              'commodity_volatility_configs', 'bond_future_volatility_configs',
              'curve_bootstrap_configs', 'curve_segments', 'curve_segment_curves',
              'curve_segment_conventions', 'curve_segment_pillar_rules',
              'curve_segment_projections', 'curve_segment_tenor_basis_curves',
              'curve_segment_cross_currency_terms', 'curve_segment_references',
              'curve_segment_weighted_averages', 'curve_segment_discount_ratios',
              'curve_segment_extrapolations', 'curve_segment_ibor_fallbacks',
              'curve_quotes']);

    -- The curves the publish just stored, read from the live tables so the ids
    -- the series are keyed by are the party's own. Only the yield curves state a
    -- currency and a day counter, which are two of a discount curve's three
    -- coordinates.
    select coalesce(jsonb_agg(jsonb_build_object(
               'currency', y.currency,
               'curve_id', d.curve_id,
               'day_counter', y.day_counter)), '[]'::jsonb)
    into v_curves
    from ores_refdata_curve_definitions_tbl d
    join ores_refdata_yield_curve_configs_tbl y
      on y.curve_definition_id = d.id
     and y.tenant_id = d.tenant_id
     and y.valid_to = ores_utility_infinity_timestamp_fn()
    where d.tenant_id = p_target_tenant_id
      and d.party_id = v_party_id
      and d.valid_to = ores_utility_infinity_timestamp_fn()
      and y.day_counter is not null;

    if jsonb_array_length(v_curves) > 0 then
        perform ores_marketdata_publish_curve_series_fn(p_target_tenant_id, v_party_id, v_curves);
    end if;
end;
$$ language plpgsql security definer set search_path = public, pg_temp;

comment on function ores_refdata_publish_curve_configuration_from_dq_fn(uuid, uuid, text, jsonb) is
'Publishes the curve configuration document a dataset stages for the target party,
 with its reporting configuration. Idempotent per row. A publish only inserts, so the
 mode has no effect.';

-- =============================================================================
-- FX volatility surface blueprints: refdata.v1.ops.publish_fx_vol_surface_blueprints_from_dq
-- =============================================================================

-- The system's surface recipes. They belong to the system tenant's system party, and
-- provisioning copies them to every party, so the publish refuses any other tenant. Each
-- blueprint is written after the two series it names, then its pillars, then their
-- sources, because each row names the one before it. The staged series ids are nil: the
-- series are found by their URI, so a series the derived feed created first is the one
-- the sources name. A row that is already live is left as it is, so a rerun changes
-- nothing and never resets a series the calibration has claimed. The publish therefore
-- never updates a blueprint: a change to a staged blueprint reaches a database only when
-- it is recreated, and a party's copy only when it is provisioned again.
-- compass:except(entity_writes/sql_writer) expires=2027-05-18 approver=marco reason=publishes the FX volatility surface blueprints the DQ dataset stages into the tenant, like every other publish_from_dq function
create or replace function ores_refdata_publish_fx_vol_surface_blueprints_from_dq_fn(
    p_dataset_id uuid,
    p_target_tenant_id uuid,
    p_mode text default 'upsert',
    p_params jsonb default '{}'::jsonb
)
returns table (action text, record_count bigint) as $$
declare
    v_dataset_name text;
    v_party_id uuid;
    v_actor text := coalesce(ores_iam_current_service_fn(), current_user);
    v_commentary text;
    v_series record;
    b record;
    v_inserted bigint := 0;
    v_skipped bigint := 0;
    v_rows bigint;
begin
    select name into v_dataset_name
    from ores_dq_datasets_tbl
    where id = p_dataset_id
      and valid_to = ores_utility_infinity_timestamp_fn();
    if v_dataset_name is null then
        raise exception 'Dataset not found: %', p_dataset_id;
    end if;

    if p_target_tenant_id <> ores_utility_system_tenant_id_fn() then
        raise exception 'The surface blueprints of % belong to the system tenant, not to tenant %',
            v_dataset_name, p_target_tenant_id;
    end if;

    select s.id into v_party_id from ores_refdata_read_system_party_fn(p_target_tenant_id) s;
    if v_party_id is null then
        raise exception 'The system tenant has no system party to hold the blueprints of %',
            v_dataset_name;
    end if;

    v_commentary := 'Imported from DQ dataset: ' || v_dataset_name;

    for b in
        select dq.*
        from ores_dq_fx_vol_surface_blueprints_artefact_tbl dq
        where dq.dataset_id = p_dataset_id
        order by dq.name
    loop
        select * into v_series
        from ores_marketdata_publish_surface_series_fn(
            p_target_tenant_id, v_party_id, b.base_currency_code, b.quote_currency_code, b.name);

        if exists (
            select 1 from ores_refdata_fx_vol_surface_blueprints_tbl x
            where x.tenant_id = p_target_tenant_id and x.id = b.id
              and x.valid_to = ores_utility_infinity_timestamp_fn()
        ) then
            v_skipped := v_skipped + 1;
        else
            insert into ores_refdata_fx_vol_surface_blueprints_tbl (
                id, tenant_id, version, output_series_id, party_id, name,
                base_currency_code, quote_currency_code, fx_option_convention_id,
                smile_model, expiry_interpolation, output_expiries, output_strikes,
                modified_by, performed_by, change_reason_code, change_commentary
            )
            values (
                b.id, p_target_tenant_id, 0, v_series.surface_series_id, v_party_id, b.name,
                b.base_currency_code, b.quote_currency_code, b.fx_option_convention_id,
                b.smile_model, b.expiry_interpolation, b.output_expiries, b.output_strikes,
                v_actor, current_user, 'system.external_data_import', v_commentary
            );
            v_inserted := v_inserted + 1;
        end if;

        insert into ores_refdata_fx_vol_surface_pillars_tbl (
            id, tenant_id, version, party_id, blueprint_id, expiry_code, strike_label,
            modified_by, performed_by, change_reason_code, change_commentary
        )
        select p.id, p_target_tenant_id, 0, v_party_id, p.blueprint_id, p.expiry_code,
               p.strike_label, v_actor, current_user, 'system.external_data_import', v_commentary
        from ores_dq_fx_vol_surface_pillars_artefact_tbl p
        where p.dataset_id = p_dataset_id
          and p.blueprint_id = b.id
          and not exists (
              select 1 from ores_refdata_fx_vol_surface_pillars_tbl x
              where x.tenant_id = p_target_tenant_id and x.id = p.id
                and x.valid_to = ores_utility_infinity_timestamp_fn());
        get diagnostics v_rows = row_count;
        v_inserted := v_inserted + v_rows;

        insert into ores_refdata_fx_vol_surface_pillar_sources_tbl (
            id, tenant_id, version, party_id, pillar_id, market_series_id, contributor_code,
            weight, modified_by, performed_by, change_reason_code, change_commentary
        )
        select s.id, p_target_tenant_id, 0, v_party_id, s.pillar_id, v_series.quotes_series_id,
               s.contributor_code, s.weight, v_actor, current_user,
               'system.external_data_import', v_commentary
        from ores_dq_fx_vol_surface_pillar_sources_artefact_tbl s
        join ores_dq_fx_vol_surface_pillars_artefact_tbl p
          on p.dataset_id = s.dataset_id and p.id = s.pillar_id
        where s.dataset_id = p_dataset_id
          and p.blueprint_id = b.id
          and not exists (
              select 1 from ores_refdata_fx_vol_surface_pillar_sources_tbl x
              where x.tenant_id = p_target_tenant_id and x.id = s.id
                and x.valid_to = ores_utility_infinity_timestamp_fn());
        get diagnostics v_rows = row_count;
        v_inserted := v_inserted + v_rows;
    end loop;

    return query
    select 'inserted'::text, v_inserted where v_inserted > 0
    union all select 'skipped'::text, v_skipped where v_skipped > 0;
end;
$$ language plpgsql security definer set search_path = public, pg_temp;

comment on function ores_refdata_publish_fx_vol_surface_blueprints_from_dq_fn(uuid, uuid, text, jsonb) is
'Publishes the system''s FX volatility surface blueprints, with their pillars, pillar
 sources and the series they name, into the system tenant''s system party. Idempotent
 per row. A publish only inserts, so the mode has no effect.';

-- =============================================================================
-- FX forward blueprints: refdata.v1.ops.publish_fx_forward_blueprints_from_dq
-- =============================================================================

-- The system's forward recipes. They belong to the system tenant's system party, and
-- provisioning copies them to every party, so the publish refuses any other tenant. A
-- row that is already live is left as it is, so a rerun changes nothing. The publish
-- therefore never updates a blueprint: a change to a staged blueprint reaches a database
-- only when it is recreated, and a party's copy only when it is provisioned again.
-- compass:except(entity_writes/sql_writer) expires=2027-05-18 approver=marco reason=publishes the FX forward blueprints the DQ dataset stages into the tenant, like every other publish_from_dq function
create or replace function ores_refdata_publish_fx_forward_blueprints_from_dq_fn(
    p_dataset_id uuid,
    p_target_tenant_id uuid,
    p_mode text default 'upsert',
    p_params jsonb default '{}'::jsonb
)
returns table (action text, record_count bigint) as $$
declare
    v_dataset_name text;
    v_party_id uuid;
    v_actor text := coalesce(ores_iam_current_service_fn(), current_user);
    v_staged bigint;
    v_inserted bigint := 0;
begin
    select name into v_dataset_name
    from ores_dq_datasets_tbl
    where id = p_dataset_id
      and valid_to = ores_utility_infinity_timestamp_fn();
    if v_dataset_name is null then
        raise exception 'Dataset not found: %', p_dataset_id;
    end if;

    if p_target_tenant_id <> ores_utility_system_tenant_id_fn() then
        raise exception 'The forward blueprints of % belong to the system tenant, not to tenant %',
            v_dataset_name, p_target_tenant_id;
    end if;

    select s.id into v_party_id from ores_refdata_read_system_party_fn(p_target_tenant_id) s;
    if v_party_id is null then
        raise exception 'The system tenant has no system party to hold the blueprints of %',
            v_dataset_name;
    end if;

    select count(*) into v_staged
    from ores_dq_fx_forward_blueprints_artefact_tbl dq
    where dq.dataset_id = p_dataset_id;

    insert into ores_refdata_fx_forward_blueprints_tbl (
        id, tenant_id, version, party_id, base_currency_code, quote_currency_code, name,
        method, modified_by, performed_by, change_reason_code, change_commentary
    )
    select dq.id, p_target_tenant_id, 0, v_party_id, dq.base_currency_code,
           dq.quote_currency_code, dq.name, dq.method, v_actor, current_user,
           'system.external_data_import', 'Imported from DQ dataset: ' || v_dataset_name
    from ores_dq_fx_forward_blueprints_artefact_tbl dq
    where dq.dataset_id = p_dataset_id
      and not exists (
          select 1 from ores_refdata_fx_forward_blueprints_tbl x
          where x.tenant_id = p_target_tenant_id and x.id = dq.id
            and x.valid_to = ores_utility_infinity_timestamp_fn());
    get diagnostics v_inserted = row_count;

    return query
    select 'inserted'::text, v_inserted where v_inserted > 0
    union all select 'skipped'::text, v_staged - v_inserted where v_staged > v_inserted;
end;
$$ language plpgsql security definer set search_path = public, pg_temp;

comment on function ores_refdata_publish_fx_forward_blueprints_from_dq_fn(uuid, uuid, text, jsonb) is
'Publishes the system''s FX forward blueprints into the system tenant''s system party.
 Idempotent per row. A publish only inserts, so the mode has no effect.';

-- =============================================================================
-- Commodities
-- =============================================================================

-- compass:except(entity_writes/sql_writer) expires=2027-05-18 approver=marco reason=a DQ publish function, written in SQL like every sibling
create or replace function ores_refdata_publish_legal_entities_from_dq_fn(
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
    v_inserted bigint := 0;
    v_updated bigint := 0;
    v_skipped bigint := 0;
    v_deleted bigint := 0;
    v_dataset_name text;
    r record;
    v_exists boolean;
    v_new_version integer;
begin
    -- A publish is an upsert by design: it replaces the row it finds.
    perform ores_utility_allow_version_replace_fn();
    select name into v_dataset_name
    from ores_dq_datasets_tbl
    where id = p_dataset_id
      and valid_to = ores_utility_infinity_timestamp_fn();

    if v_dataset_name is null then
        raise exception 'Dataset not found: %', p_dataset_id;
    end if;

    if p_mode not in ('upsert', 'insert_only', 'replace_all') then
        raise exception 'Invalid mode: %. Use upsert, insert_only, or replace_all', p_mode;
    end if;

    if p_mode = 'replace_all' then
        update ores_refdata_legal_entities_tbl
        set valid_to = current_timestamp
        where tenant_id = p_target_tenant_id
          and valid_to = ores_utility_infinity_timestamp_fn();

        get diagnostics v_deleted = row_count;
    end if;

    for r in
        select
            dq.lei,
            dq.entity_legal_name as legal_name,
            dq.entity_legal_jurisdiction as jurisdiction,
            dq.entity_entity_status as entity_status,
            dq.entity_entity_category as entity_category,
            0 as display_order
        from ores_dq_lei_entities_artefact_tbl dq
        where dq.dataset_id = p_dataset_id
          and dq.tenant_id = ores_utility_system_tenant_id_fn()
    loop
        select exists (
            select 1 from ores_refdata_legal_entities_tbl existing
            where existing.tenant_id = p_target_tenant_id
              and existing.lei = r.lei
              and existing.valid_to = ores_utility_infinity_timestamp_fn()
        ) into v_exists;

        if p_mode = 'insert_only' and v_exists then
            v_skipped := v_skipped + 1;
            continue;
        end if;

        insert into ores_refdata_legal_entities_tbl (
            tenant_id,
            lei, version, legal_name, jurisdiction, entity_status, entity_category, display_order,
            modified_by, performed_by, change_reason_code, change_commentary
        ) values (
            p_target_tenant_id,
            r.lei, 0, r.legal_name, r.jurisdiction, r.entity_status, r.entity_category,
            r.display_order,
            coalesce(ores_iam_current_service_fn(), current_user), current_user, 'system.external_data_import',
            'Imported from DQ dataset: ' || v_dataset_name
        )
        returning version into v_new_version;

        if v_new_version = 1 then
            v_inserted := v_inserted + 1;
        else
            v_updated := v_updated + 1;
        end if;
    end loop;

    return query
    select 'inserted'::text, v_inserted
    where v_inserted > 0
    union all select 'updated'::text, v_updated
    where v_updated > 0
    union all select 'skipped'::text, v_skipped
    where v_skipped > 0
    union all select 'deleted'::text, v_deleted
    where v_deleted > 0;
end;
$$ language plpgsql security definer set search_path = public, pg_temp;

-- compass:except(entity_writes/sql_writer) expires=2027-05-18 approver=marco reason=predates the check
create or replace function ores_refdata_publish_commodities_from_dq_fn(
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
    v_inserted bigint := 0;
    v_updated bigint := 0;
    v_skipped bigint := 0;
    v_deleted bigint := 0;
    v_dataset_name text;
    r record;
    v_exists boolean;
    v_new_version integer;
begin
    -- A publish is an upsert by design: it replaces the row it finds.
    -- Stating version 0 asserts the row does not exist, so the publish
    -- asks for the version replace the store grants a bulk writer.
    perform ores_utility_allow_version_replace_fn();
    select name into v_dataset_name
    from ores_dq_datasets_tbl
    where id = p_dataset_id
      and valid_to = ores_utility_infinity_timestamp_fn();

    if v_dataset_name is null then
        raise exception 'Dataset not found: %', p_dataset_id;
    end if;

    if p_mode not in ('upsert', 'insert_only', 'replace_all') then
        raise exception 'Invalid mode: %. Use upsert, insert_only, or replace_all', p_mode;
    end if;

    if p_mode = 'replace_all' then
        update ores_refdata_commodities_tbl
        set valid_to = current_timestamp
        where tenant_id = p_target_tenant_id
          and valid_to = ores_utility_infinity_timestamp_fn();

        get diagnostics v_deleted = row_count;
    end if;

    for r in
        select
            dq.code,
            dq.name,
            dq.description,
            dq.unit_code,
            dq.quotation_currency_code,
            dq.display_order
        from ores_dq_commodities_artefact_tbl dq
        where dq.dataset_id = p_dataset_id
          and dq.tenant_id = ores_utility_system_tenant_id_fn()
    loop
        select exists (
            select 1 from ores_refdata_commodities_tbl existing
            where existing.tenant_id = p_target_tenant_id
              and existing.code = r.code
              and existing.valid_to = ores_utility_infinity_timestamp_fn()
        ) into v_exists;

        if p_mode = 'insert_only' and v_exists then
            v_skipped := v_skipped + 1;
            continue;
        end if;

        insert into ores_refdata_commodities_tbl (
            tenant_id,
            code, version, name, description, unit_code, quotation_currency_code, display_order,
            modified_by, performed_by, change_reason_code, change_commentary
        ) values (
            p_target_tenant_id,
            r.code, 0, r.name, r.description, r.unit_code, r.quotation_currency_code,
            r.display_order,
            coalesce(ores_iam_current_service_fn(), current_user), current_user, 'system.external_data_import',
            'Imported from DQ dataset: ' || v_dataset_name
        )
        returning version into v_new_version;

        if v_new_version = 1 then
            v_inserted := v_inserted + 1;
        else
            v_updated := v_updated + 1;
        end if;
    end loop;

    return query
    select 'inserted'::text, v_inserted
    where v_inserted > 0
    union all select 'updated'::text, v_updated
    where v_updated > 0
    union all select 'skipped'::text, v_skipped
    where v_skipped > 0
    union all select 'deleted'::text, v_deleted
    where v_deleted > 0;
end;
$$ language plpgsql security definer set search_path = public, pg_temp;

-- compass:except(entity_writes/sql_writer) expires=2027-05-18 approver=marco reason=a DQ publish function, written in SQL like every sibling
create or replace function ores_refdata_publish_equity_underlyings_from_dq_fn(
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
    v_inserted bigint := 0;
    v_updated bigint := 0;
    v_skipped bigint := 0;
    v_deleted bigint := 0;
    v_dataset_name text;
    r record;
    v_exists boolean;
    v_new_version integer;
begin
    -- A publish is an upsert by design: it replaces the row it finds.
    -- Stating version 0 asserts the row does not exist, so the publish
    -- asks for the version replace the store grants a bulk writer.
    perform ores_utility_allow_version_replace_fn();
    select name into v_dataset_name
    from ores_dq_datasets_tbl
    where id = p_dataset_id
      and valid_to = ores_utility_infinity_timestamp_fn();

    if v_dataset_name is null then
        raise exception 'Dataset not found: %', p_dataset_id;
    end if;

    if p_mode not in ('upsert', 'insert_only', 'replace_all') then
        raise exception 'Invalid mode: %. Use upsert, insert_only, or replace_all', p_mode;
    end if;

    if p_mode = 'replace_all' then
        update ores_refdata_equity_underlyings_tbl
        set valid_to = current_timestamp
        where tenant_id = p_target_tenant_id
          and valid_to = ores_utility_infinity_timestamp_fn();

        get diagnostics v_deleted = row_count;
    end if;

    for r in
        select
            dq.code,
            dq.name,
            dq.description,
            dq.instrument_type,
            dq.resolves_to,
            dq.currency_code,
            dq.display_order
        from ores_dq_equity_underlyings_artefact_tbl dq
        where dq.dataset_id = p_dataset_id
          and dq.tenant_id = ores_utility_system_tenant_id_fn()
    loop
        select exists (
            select 1 from ores_refdata_equity_underlyings_tbl existing
            where existing.tenant_id = p_target_tenant_id
              and existing.code = r.code
              and existing.valid_to = ores_utility_infinity_timestamp_fn()
        ) into v_exists;

        if p_mode = 'insert_only' and v_exists then
            v_skipped := v_skipped + 1;
            continue;
        end if;

        insert into ores_refdata_equity_underlyings_tbl (
            tenant_id,
            code, version, name, description, instrument_type, resolves_to, currency_code,
            display_order,
            modified_by, performed_by, change_reason_code, change_commentary
        ) values (
            p_target_tenant_id,
            r.code, 0, r.name, r.description, r.instrument_type, r.resolves_to, r.currency_code,
            r.display_order,
            coalesce(ores_iam_current_service_fn(), current_user), current_user, 'system.external_data_import',
            'Imported from DQ dataset: ' || v_dataset_name
        )
        returning version into v_new_version;

        if v_new_version = 1 then
            v_inserted := v_inserted + 1;
        else
            v_updated := v_updated + 1;
        end if;
    end loop;

    return query
    select 'inserted'::text, v_inserted
    where v_inserted > 0
    union all select 'updated'::text, v_updated
    where v_updated > 0
    union all select 'skipped'::text, v_skipped
    where v_skipped > 0
    union all select 'deleted'::text, v_deleted
    where v_deleted > 0;
end;
$$ language plpgsql security definer set search_path = public, pg_temp;
