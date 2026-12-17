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
 * Synthetic Publish-from-DQ Functions
 *
 * SECURITY DEFINER functions called by the synthetic service NATS handler for the
 * synthetic.v1.<entity>.publish-from-dq subjects. Each function reads DQ artefact
 * tables (system tenant) and writes only to ores_synthetic_* tables.
 *
 * All functions use SECURITY DEFINER set search_path = public, pg_temp so they
 * execute with the definer's privileges without needing cross-service DML grants.
 */

-- =============================================================================
-- Synthetic Feeds: synthetic.v1.ops.publish_feeds_from_dq
--
-- A synthetic feeds dataset (e.g. "Bloomberg") is one DQ dataset covering
-- every asset class it contains, published atomically by this single
-- function -- not N independently-publishable per-asset-class datasets that
-- merely share a naming convention (the FX/IR functions this replaces each
-- independently resolved their own container and collection folder, so a
-- party could end up with FX published but IR not, and the Market Simulator
-- tree showed two top-level nodes for one dataset instead of one). One
-- container (market_data_generation_config) and one collection folder are
-- resolved once, shared by every asset class's loop below; a future third
-- asset class is a third loop added here against its own artefact table,
-- under the same shared container/folder, not a new independently-
-- publishable dataset. Each asset class's chain (asset_class +
-- instrument_type folder, generation-config rows, and children) is only
-- created/populated if this dataset actually has artefact rows for it, so an
-- IR-only (or FX-only) dataset never gets an empty sibling folder for the
-- asset class it lacks.
--
-- Each feed row may name the simulated market data provider it stands for;
-- its source name then starts synthetic.<provider code>. The collection
-- names a provider when every feed row names the same one.
-- =============================================================================

-- compass:except(entity_writes/sql_writer) expires=2027-05-18 approver=marco reason=predates the check
create or replace function ores_synthetic_publish_feeds_from_dq_fn(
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
    v_party_id uuid;
    v_config_id uuid;
    v_config_name text;
    v_provider_code text;
    v_root_folder_id uuid;
    v_collection_folder_id uuid;
    v_fx_asset_class_folder_id uuid;
    v_fx_folder_id uuid;
    v_ir_asset_class_folder_id uuid;
    v_ir_folder_id uuid;
    v_vol_folder_id uuid;
    v_ir_vol_folder_id uuid;
    v_fx_config_id uuid;
    v_ir_config_id uuid;
    v_dataset_name text;
    v_inserted bigint := 0;
    v_updated bigint := 0;
    v_skipped bigint := 0;
    v_deleted bigint := 0;
    v_deleted_fx bigint := 0;
    v_deleted_ir bigint := 0;
    r record;
    gr record;
    er record;
    v_exists boolean;
    v_new_version integer;
    v_calibration_id uuid;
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

    -- The generators belong to the system tenant and its system party. A tenant's own
    -- setup never writes them: the system bundle installs them and every tenant reads them.
    if p_target_tenant_id <> ores_utility_system_tenant_id_fn() then
        raise exception 'Synthetic feeds are published into the system tenant only, not into %', p_target_tenant_id;
    end if;
    select id into v_party_id from ores_refdata_read_system_party_fn(p_target_tenant_id) limit 1;
    if v_party_id is null then
        raise exception 'The system tenant has no system party to hold the feeds of %', v_dataset_name;
    end if;

    if p_mode = 'replace_all' then
        -- Void each asset class only if THIS dataset actually carries artefact
        -- rows for it, mirroring the `if exists (...)` gates on the population
        -- loops below. Without that symmetry, publishing a single-asset-class
        -- dataset in replace_all mode would void the party's other asset class
        -- and then skip repopulating it (that loop being gated), silently
        -- destroying configs with nothing left to restore them. Harmless while
        -- every dataset carries both FX and IR, but the point of the
        -- one-dataset-one-unit design is that a future asset class is just
        -- another gated loop.
        if exists (
            select 1 from ores_dq_fx_spot_generation_configs_artefact_tbl a
            where a.dataset_id = p_dataset_id
        ) then
            -- Capture the fx-config ids being replaced before voiding them, so
            -- the GMM components that reference them can be voided too --
            -- otherwise they're orphaned (still valid_to = infinity) pointing
            -- at a now-closed fx_spot_config_id, since the re-inserted rows
            -- below get fresh ids.
            create temp table replaced_fx_configs (id uuid) on commit drop;

            insert into replaced_fx_configs (id)
            select id from ores_synthetic_fx_spot_generation_configs_tbl
            where tenant_id = p_target_tenant_id
              and party_id = v_party_id
              and valid_to = ores_utility_infinity_timestamp_fn();

            update ores_synthetic_fx_spot_generation_configs_tbl
            set valid_to = clock_timestamp()
            where id in (select id from replaced_fx_configs);

            get diagnostics v_deleted_fx = row_count;

            update ores_synthetic_gmm_components_tbl
            set valid_to = clock_timestamp()
            where fx_spot_config_id in (select id from replaced_fx_configs)
              and valid_to = ores_utility_infinity_timestamp_fn();
        end if;

        if exists (
            select 1 from ores_dq_ir_curve_generation_configs_artefact_tbl a
            where a.dataset_id = p_dataset_id
        ) then
            create temp table replaced_ir_configs (id uuid) on commit drop;

            insert into replaced_ir_configs (id)
            select id from ores_synthetic_ir_curve_generation_configs_tbl
            where tenant_id = p_target_tenant_id
              and party_id = v_party_id
              and valid_to = ores_utility_infinity_timestamp_fn();

            update ores_synthetic_ir_curve_generation_configs_tbl
            set valid_to = clock_timestamp()
            where id in (select id from replaced_ir_configs);

            get diagnostics v_deleted_ir = row_count;

            update ores_synthetic_ir_curve_template_entries_tbl
            set valid_to = clock_timestamp()
            where ir_curve_config_id in (select id from replaced_ir_configs)
              and valid_to = ores_utility_infinity_timestamp_fn();
        end if;

        v_deleted := v_deleted_fx + v_deleted_ir;
    end if;

    -- Resolve (or create) the ONE container for this dataset, shared by every asset
    -- class this dataset contains. Keyed by dataset_id: the system holds several feeds
    -- datasets (e.g. "2016 ORE Samples" alongside "Bloomberg") side by side, each
    -- published from its own dataset, and each must get its own container --
    -- not be silently merged into whichever one happened to publish first.
    select id into v_config_id
    from ores_synthetic_market_data_generation_configs_tbl
    where tenant_id = p_target_tenant_id
      and party_id = v_party_id
      and dataset_id = p_dataset_id
      and valid_to = ores_utility_infinity_timestamp_fn();

    -- The container's name is the dataset's own human-readable name (e.g.
    -- "Synthetic Feeds: 2016 ORE Samples"), trimmed to its label after the
    -- last ": " when present ("2016 ORE Samples") -- not any one pair/curve's
    -- artefact name, which would be a single arbitrary row. Used both for the
    -- new container's name (below) and to namespace each row's source_name.
    v_config_name := coalesce(nullif(split_part(v_dataset_name, ': ', 2), ''), v_dataset_name);

    -- The collection stands for a provider when every feed row of the
    -- dataset names the same one.
    select min(p.provider_code) into v_provider_code
    from (
        select provider_code from ores_dq_fx_spot_generation_configs_artefact_tbl
        where dataset_id = p_dataset_id
        union all
        select provider_code from ores_dq_ir_curve_generation_configs_artefact_tbl
        where dataset_id = p_dataset_id
        union all
        select provider_code from ores_dq_fx_vol_surface_feeds_artefact_tbl
        where dataset_id = p_dataset_id
        union all
        select provider_code from ores_dq_swaption_vol_surface_feeds_artefact_tbl
        where dataset_id = p_dataset_id
        union all
        select provider_code from ores_dq_cap_floor_vol_surface_feeds_artefact_tbl
        where dataset_id = p_dataset_id
    ) p
    having count(*) = count(p.provider_code)
       and count(distinct p.provider_code) = 1;

    if v_config_id is null and v_provider_code is null then
        raise exception 'Dataset % cannot be published: its feeds must all name the same provider.', v_dataset_name;
    end if;

    if v_config_id is null then
        v_config_id := gen_random_uuid();
        -- The container belongs to the system party. The system holds one container for
        -- each feeds dataset.
        insert into ores_synthetic_market_data_generation_configs_tbl (
            tenant_id, id, version, party_id, name, description, enabled,
            dataset_id, provider_code, modified_by, performed_by, change_reason_code, change_commentary
        ) values (
            p_target_tenant_id, v_config_id, 0, v_party_id,
            v_config_name,
            'Published from DQ dataset: ' || v_dataset_name,
            true, p_dataset_id, v_provider_code,
            coalesce(ores_iam_current_service_fn(), current_user), current_user,
            'system.external_data_import', 'Published from DQ dataset: ' || v_dataset_name
        );
    else
        -- Reusing an existing container: its name may have been renamed by
        -- the user since creation, so use the live value, not the dataset's.
        select name into v_config_name
        from ores_synthetic_market_data_generation_configs_tbl
        where tenant_id = p_target_tenant_id and id = v_config_id
          and valid_to = ores_utility_infinity_timestamp_fn();
    end if;

    if v_config_id is null then
        return query select 'skipped_no_config'::text, 0::bigint;
        return;
    end if;

    -- Resolve (or create) the folder chain this dataset's feeds live under:
    -- root ("Synthetic") > collection (linked to v_config_id via
    -- collection_id, one per dataset) > asset class > instrument type. The
    -- asset-class/instrument-type pair below each branches on whether this
    -- dataset actually carries rows for that asset class, so every asset
    -- class this dataset contains shares the same root and collection folder.
    -- Real, queryable rows (not a parsed source_name string) so any caller --
    -- Qt, ores.shell, or a wt workflow -- can resolve "everything under this
    -- folder" via the generated hierarchy function.
    select id into v_root_folder_id
    from ores_synthetic_folders_tbl
    where tenant_id = p_target_tenant_id and party_id = v_party_id
      and parent_id is null and kind = 'root'
      and valid_to = ores_utility_infinity_timestamp_fn();

    if v_root_folder_id is null then
        v_root_folder_id := gen_random_uuid();
        insert into ores_synthetic_folders_tbl (
            tenant_id, id, version, party_id, parent_id, name, kind, collection_id,
            modified_by, performed_by, change_reason_code, change_commentary
        ) values (
            p_target_tenant_id, v_root_folder_id, 0, v_party_id, null, 'Synthetic', 'root', null,
            coalesce(ores_iam_current_service_fn(), current_user), current_user,
            'system.external_data_import', 'Root folder for synthetic feeds'
        );
    end if;

    select id into v_collection_folder_id
    from ores_synthetic_folders_tbl
    where tenant_id = p_target_tenant_id and party_id = v_party_id
      and kind = 'collection' and collection_id = v_config_id
      and valid_to = ores_utility_infinity_timestamp_fn();

    if v_collection_folder_id is null then
        v_collection_folder_id := gen_random_uuid();
        insert into ores_synthetic_folders_tbl (
            tenant_id, id, version, party_id, parent_id, name, kind, collection_id,
            modified_by, performed_by, change_reason_code, change_commentary
        ) values (
            p_target_tenant_id, v_collection_folder_id, 0, v_party_id, v_root_folder_id,
            v_config_name, 'collection', v_config_id,
            coalesce(ores_iam_current_service_fn(), current_user), current_user,
            'system.external_data_import', 'Collection folder for ' || v_config_name
        );
    else
        -- Keep the folder's display name in sync if the collection was renamed.
        update ores_synthetic_folders_tbl
        set name = v_config_name
        where tenant_id = p_target_tenant_id and id = v_collection_folder_id
          and valid_to = ores_utility_infinity_timestamp_fn()
          and name <> v_config_name;
    end if;

    -- =========================================================================
    -- FX asset class: only resolved/populated if this dataset has FX rows.
    -- =========================================================================

    if exists (
        select 1 from ores_dq_fx_spot_generation_configs_artefact_tbl a
        where a.dataset_id = p_dataset_id
    ) then
        select id into v_fx_asset_class_folder_id
        from ores_synthetic_folders_tbl
        where tenant_id = p_target_tenant_id and party_id = v_party_id
          and kind = 'asset_class' and parent_id = v_collection_folder_id and name = 'FX'
          and valid_to = ores_utility_infinity_timestamp_fn();

        if v_fx_asset_class_folder_id is null then
            v_fx_asset_class_folder_id := gen_random_uuid();
            insert into ores_synthetic_folders_tbl (
                tenant_id, id, version, party_id, parent_id, name, kind, collection_id,
                modified_by, performed_by, change_reason_code, change_commentary
            ) values (
                p_target_tenant_id, v_fx_asset_class_folder_id, 0, v_party_id, v_collection_folder_id,
                'FX', 'asset_class', null,
                coalesce(ores_iam_current_service_fn(), current_user), current_user,
                'system.external_data_import', 'Asset class folder'
            );
        end if;

        select id into v_fx_folder_id
        from ores_synthetic_folders_tbl
        where tenant_id = p_target_tenant_id and party_id = v_party_id
          and kind = 'instrument_type' and parent_id = v_fx_asset_class_folder_id and name = 'FX Rates'
          and valid_to = ores_utility_infinity_timestamp_fn();

        if v_fx_folder_id is null then
            v_fx_folder_id := gen_random_uuid();
            insert into ores_synthetic_folders_tbl (
                tenant_id, id, version, party_id, parent_id, name, kind, collection_id,
                modified_by, performed_by, change_reason_code, change_commentary
            ) values (
                p_target_tenant_id, v_fx_folder_id, 0, v_party_id, v_fx_asset_class_folder_id,
                'FX Rates', 'instrument_type', null,
                coalesce(ores_iam_current_service_fn(), current_user), current_user,
                'system.external_data_import', 'Instrument type folder'
            );
        end if;

        for r in
            select
                a.base_currency_code,
                a.quote_currency_code,
                a.gmm_initial_price,
                a.ticks_per_hour,
                a.process_type,
                a.enabled,
                a.auto_start,
                a.price_source,
                a.provider_code,
                a.arrival_mode,
                a.branching_ratio,
                a.decay,
                a.sensitivity,
                a.variance_model,
                a.garch_alpha,
                a.garch_gamma,
                a.garch_beta,
                a.garch_long_run_persistence,
                a.garch_long_run_reaction,
                a.garch_window_days
            from ores_dq_fx_spot_generation_configs_artefact_tbl a
            where a.dataset_id = p_dataset_id
            order by a.base_currency_code, a.quote_currency_code
        loop
            select exists (
                select 1 from ores_synthetic_fx_spot_generation_configs_tbl existing
                where existing.tenant_id = p_target_tenant_id
                  and existing.party_id = v_party_id
                  and existing.config_id = v_config_id
                  and existing.base_currency_code = r.base_currency_code
                  and existing.quote_currency_code = r.quote_currency_code
                  and existing.valid_to = ores_utility_infinity_timestamp_fn()
            ) into v_exists;

            if p_mode = 'insert_only' and v_exists then
                v_skipped := v_skipped + 1;
                continue;
            end if;

            -- A GJR-GARCH feed runs the pair's approved variance calibration. The first feed of a
            -- pair installs the artefact's authored shape as that calibration, approved, so a
            -- fresh installation runs a reviewed shape; a later approval re-points the feeds.
            v_calibration_id := null;
            if r.variance_model = 'gjr_garch' then
                select c.id into v_calibration_id
                from ores_synthetic_variance_calibrations_tbl c
                where c.tenant_id = p_target_tenant_id
                  and c.party_id = v_party_id
                  and c.base_currency_code = r.base_currency_code
                  and c.quote_currency_code = r.quote_currency_code
                  and c.state = 'approved'
                  and c.valid_to = ores_utility_infinity_timestamp_fn();
                if v_calibration_id is null then
                    v_calibration_id := gen_random_uuid();
                    insert into ores_synthetic_variance_calibrations_tbl (
                        tenant_id, id, version, party_id, base_currency_code, quote_currency_code,
                        input_id, method, method_version, alpha, gamma, beta, persistence,
                        long_run_persistence, long_run_reaction,
                        long_run_variance, starting_variance_ratio, starting_level_ratio,
                        log_likelihood,
                        returns_used, starts, starts_agreed, state, state_reason,
                        modified_by, performed_by, change_reason_code, change_commentary
                    ) values (
                        p_target_tenant_id, v_calibration_id, 0, v_party_id,
                        r.base_currency_code, r.quote_currency_code,
                        null, 'authored', 1, r.garch_alpha, r.garch_gamma, r.garch_beta,
                        r.garch_alpha + 0.5 * r.garch_gamma + r.garch_beta,
                        r.garch_long_run_persistence, r.garch_long_run_reaction,
                        null, 1.0,
                        case when r.garch_long_run_persistence is null then null else 1.0 end,
                        null, 0, 0, false, 'approved',
                        'The authored shape installed with the system feeds; its persistence '
                            'takes p_minus as one half, the value of a symmetric mixture',
                        coalesce(ores_iam_current_service_fn(), current_user), current_user,
                        'system.external_data_import', 'Published from DQ dataset: ' || v_dataset_name
                    );
                end if;
            end if;

            insert into ores_synthetic_fx_spot_generation_configs_tbl (
                tenant_id, id, version, party_id, config_id, folder_id,
                base_currency_code, quote_currency_code,
                source_name, oresmd_uri, price_source, gmm_initial_price, ticks_per_hour, process_type,
                enabled, auto_start,
                asset_class_code,
                arrival_mode, branching_ratio, decay, sensitivity,
                variance_model, variance_calibration_id,
                modified_by, performed_by, change_reason_code, change_commentary
            )
            select
                p_target_tenant_id,
                coalesce(existing.id, gen_random_uuid()),
                coalesce(existing.version, 0),
                v_party_id, v_config_id, v_fx_folder_id,
                r.base_currency_code, r.quote_currency_code,
                -- The source name by the naming scheme, under the feed's provider,
                -- or the collection when the feed names none.
                ores_synthetic_fx_spot_name_fn(
                    coalesce(r.provider_code, lower(replace(v_config_name, ' ', ''))),
                    r.base_currency_code, r.quote_currency_code),
                -- oresmd_uri is the quote URI of the spot rate, in the pair's
                -- natural base/quote order; the underlying market data is named
                -- the same way.
                'oresmd://fx/' || r.base_currency_code ||
                    '?type=quote&instrument=fx_spot&quote=rate&ccy=' || r.quote_currency_code,
                -- A fixed feed starts from gmm_initial_price; a fixing feed keeps it
                -- as the level it falls back to when no item has a fixing.
                r.price_source,
                r.gmm_initial_price,
                r.ticks_per_hour, r.process_type,
                coalesce(r.enabled, true),
                coalesce(r.auto_start, false),
                'fx',
                r.arrival_mode, r.branching_ratio, r.decay, r.sensitivity,
                r.variance_model, v_calibration_id,
                coalesce(ores_iam_current_service_fn(), current_user), current_user,
                'system.external_data_import', 'Published from DQ dataset: ' || v_dataset_name
            from (select 1) as _dummy
            left join ores_synthetic_fx_spot_generation_configs_tbl existing
                on existing.tenant_id = p_target_tenant_id
               and existing.party_id = v_party_id
               and existing.config_id = v_config_id
               and existing.base_currency_code = r.base_currency_code
               and existing.quote_currency_code = r.quote_currency_code
               and existing.valid_to = ores_utility_infinity_timestamp_fn()
            returning id, version into v_fx_config_id, v_new_version;

            if v_new_version = 1 then
                v_inserted := v_inserted + 1;
            else
                v_updated := v_updated + 1;
            end if;

            -- Ensure every FX config has at least one GMM component; without
            -- one the mixture has nothing to sample from. Components are
            -- sourced from the dataset's own GMM component artefact rows,
            -- keyed by currency pair, so each dataset carries its own
            -- calibrated mixture. Falls back to a single unrehearsed
            -- placeholder component if the dataset has none.
            if exists (
                select 1 from ores_dq_gmm_components_artefact_tbl g
                where g.dataset_id = p_dataset_id
                  and g.base_currency_code = r.base_currency_code
                  and g.quote_currency_code = r.quote_currency_code
            ) then
                -- The mixture is a complete set per (pair, dataset), not a
                -- sparse list of independently-upserted indices: void any
                -- existing component whose index is no longer part of this
                -- dataset's mixture.
                update ores_synthetic_gmm_components_tbl existing
                set valid_to = clock_timestamp()
                where existing.tenant_id = p_target_tenant_id
                  and existing.fx_spot_config_id = v_fx_config_id
                  and existing.valid_to = ores_utility_infinity_timestamp_fn()
                  and existing.component_index not in (
                      select g.component_index
                      from ores_dq_gmm_components_artefact_tbl g
                      where g.dataset_id = p_dataset_id
                        and g.base_currency_code = r.base_currency_code
                        and g.quote_currency_code = r.quote_currency_code
                  );

                for gr in
                    select g.component_index, g.description, g.mean, g.stdev, g.weight
                    from ores_dq_gmm_components_artefact_tbl g
                    where g.dataset_id = p_dataset_id
                      and g.base_currency_code = r.base_currency_code
                      and g.quote_currency_code = r.quote_currency_code
                    order by g.component_index
                loop
                    select exists (
                        select 1 from ores_synthetic_gmm_components_tbl existing
                        where existing.tenant_id = p_target_tenant_id
                          and existing.fx_spot_config_id = v_fx_config_id
                          and existing.component_index = gr.component_index
                          and existing.valid_to = ores_utility_infinity_timestamp_fn()
                    ) into v_exists;

                    if not (p_mode = 'insert_only' and v_exists) then
                        insert into ores_synthetic_gmm_components_tbl (
                            tenant_id, id, version, party_id, fx_spot_config_id, component_index,
                            description, mean, stdev, weight,
                            modified_by, performed_by, change_reason_code, change_commentary
                        )
                        select
                            p_target_tenant_id,
                            coalesce(existing_gmm.id, gen_random_uuid()),
                            coalesce(existing_gmm.version, 0),
                            v_party_id, v_fx_config_id, gr.component_index,
                            gr.description, gr.mean, gr.stdev, gr.weight,
                            coalesce(ores_iam_current_service_fn(), current_user), current_user,
                            'system.external_data_import', 'Published from DQ dataset: ' || v_dataset_name
                        from (select 1) as _dummy2
                        left join ores_synthetic_gmm_components_tbl existing_gmm
                            on existing_gmm.tenant_id = p_target_tenant_id
                           and existing_gmm.fx_spot_config_id = v_fx_config_id
                           and existing_gmm.component_index = gr.component_index
                           and existing_gmm.valid_to = ores_utility_infinity_timestamp_fn();
                    end if;
                end loop;
            else
                -- Same voiding rule as the branch above: this fallback publishes
                -- exactly one component (index 0), so any other pre-existing
                -- index (e.g. left over from a previously-published multi-
                -- component mixture for this fx_spot_config_id) must be voided
                -- too, not just left orphaned.
                update ores_synthetic_gmm_components_tbl existing
                set valid_to = clock_timestamp()
                where existing.tenant_id = p_target_tenant_id
                  and existing.fx_spot_config_id = v_fx_config_id
                  and existing.valid_to = ores_utility_infinity_timestamp_fn()
                  and existing.component_index <> 0;

                select exists (
                    select 1 from ores_synthetic_gmm_components_tbl existing
                    where existing.tenant_id = p_target_tenant_id
                      and existing.fx_spot_config_id = v_fx_config_id
                      and existing.component_index = 0
                      and existing.valid_to = ores_utility_infinity_timestamp_fn()
                ) into v_exists;

                if not (p_mode = 'insert_only' and v_exists) then
                    insert into ores_synthetic_gmm_components_tbl (
                        tenant_id, id, version, party_id, fx_spot_config_id, component_index,
                        description, mean, stdev, weight,
                        modified_by, performed_by, change_reason_code, change_commentary
                    )
                    select
                        p_target_tenant_id,
                        coalesce(existing_gmm.id, gen_random_uuid()),
                        coalesce(existing_gmm.version, 0),
                        v_party_id, v_fx_config_id, 0,
                        'Default single-component GMM (placeholder, pending calibration)',
                        0.0, 0.0005, 1.0,
                        coalesce(ores_iam_current_service_fn(), current_user), current_user,
                        'system.external_data_import', 'Published from DQ dataset: ' || v_dataset_name
                    from (select 1) as _dummy2
                    left join ores_synthetic_gmm_components_tbl existing_gmm
                        on existing_gmm.tenant_id = p_target_tenant_id
                       and existing_gmm.fx_spot_config_id = v_fx_config_id
                       and existing_gmm.component_index = 0
                       and existing_gmm.valid_to = ores_utility_infinity_timestamp_fn();
                end if;
            end if;

            -- The fixings a config may start from are a complete set per (pair, dataset),
            -- as its components are: an item this dataset no longer ranks is voided.
            update ores_synthetic_fx_spot_fixing_items_tbl existing
            set valid_to = clock_timestamp()
            where existing.tenant_id = p_target_tenant_id
              and existing.fx_spot_config_id = v_fx_config_id
              and existing.valid_to = ores_utility_infinity_timestamp_fn()
              and existing.rank not in (
                  select f.rank
                  from ores_dq_fx_spot_fixing_items_artefact_tbl f
                  where f.dataset_id = p_dataset_id
                    and f.base_currency_code = r.base_currency_code
                    and f.quote_currency_code = r.quote_currency_code
              );

            for gr in
                select f.rank, f.item, coalesce(f.provider_code, '') as provider_code,
                       f.policy, f.window_days
                from ores_dq_fx_spot_fixing_items_artefact_tbl f
                where f.dataset_id = p_dataset_id
                  and f.base_currency_code = r.base_currency_code
                  and f.quote_currency_code = r.quote_currency_code
                order by f.rank
            loop
                select exists (
                    select 1 from ores_synthetic_fx_spot_fixing_items_tbl existing
                    where existing.tenant_id = p_target_tenant_id
                      and existing.fx_spot_config_id = v_fx_config_id
                      and existing.rank = gr.rank
                      and existing.valid_to = ores_utility_infinity_timestamp_fn()
                ) into v_exists;

                if not (p_mode = 'insert_only' and v_exists) then
                    insert into ores_synthetic_fx_spot_fixing_items_tbl (
                        tenant_id, id, version, party_id, fx_spot_config_id, rank,
                        item, provider_code, policy, window_days,
                        modified_by, performed_by, change_reason_code, change_commentary
                    )
                    select
                        p_target_tenant_id,
                        coalesce(existing_item.id, gen_random_uuid()),
                        coalesce(existing_item.version, 0),
                        v_party_id, v_fx_config_id, gr.rank,
                        gr.item, gr.provider_code, gr.policy, gr.window_days,
                        coalesce(ores_iam_current_service_fn(), current_user), current_user,
                        'system.external_data_import', 'Published from DQ dataset: ' || v_dataset_name
                    from (select 1) as _dummy3
                    left join ores_synthetic_fx_spot_fixing_items_tbl existing_item
                        on existing_item.tenant_id = p_target_tenant_id
                       and existing_item.fx_spot_config_id = v_fx_config_id
                       and existing_item.rank = gr.rank
                       and existing_item.valid_to = ores_utility_infinity_timestamp_fn();
                end if;
            end loop;
        end loop;
    end if;

    -- =========================================================================
    -- IR asset class: only resolved/populated if this dataset has IR rows.
    -- =========================================================================

    if exists (
        select 1 from ores_dq_ir_curve_generation_configs_artefact_tbl a
        where a.dataset_id = p_dataset_id
    ) then
        select id into v_ir_asset_class_folder_id
        from ores_synthetic_folders_tbl
        where tenant_id = p_target_tenant_id and party_id = v_party_id
          and kind = 'asset_class' and parent_id = v_collection_folder_id and name = 'Rates'
          and valid_to = ores_utility_infinity_timestamp_fn();

        if v_ir_asset_class_folder_id is null then
            v_ir_asset_class_folder_id := gen_random_uuid();
            insert into ores_synthetic_folders_tbl (
                tenant_id, id, version, party_id, parent_id, name, kind, collection_id,
                modified_by, performed_by, change_reason_code, change_commentary
            ) values (
                p_target_tenant_id, v_ir_asset_class_folder_id, 0, v_party_id, v_collection_folder_id,
                'Rates', 'asset_class', null,
                coalesce(ores_iam_current_service_fn(), current_user), current_user,
                'system.external_data_import', 'Asset class folder'
            );
        end if;

        select id into v_ir_folder_id
        from ores_synthetic_folders_tbl
        where tenant_id = p_target_tenant_id and party_id = v_party_id
          and kind = 'instrument_type' and parent_id = v_ir_asset_class_folder_id and name = 'IR Curves'
          and valid_to = ores_utility_infinity_timestamp_fn();

        if v_ir_folder_id is null then
            v_ir_folder_id := gen_random_uuid();
            insert into ores_synthetic_folders_tbl (
                tenant_id, id, version, party_id, parent_id, name, kind, collection_id,
                modified_by, performed_by, change_reason_code, change_commentary
            ) values (
                p_target_tenant_id, v_ir_folder_id, 0, v_party_id, v_ir_asset_class_folder_id,
                'IR Curves', 'instrument_type', null,
                coalesce(ores_iam_current_service_fn(), current_user), current_user,
                'system.external_data_import', 'Instrument type folder'
            );
        end if;

        for r in
            select
                a.currency_code,
                a.index_family,
                a.tenor,
                a.process_type,
                a.kappa,
                a.theta,
                a.sigma,
                a.initial_rate,
                a.shift,
                a.variance_reversion,
                a.volatility_of_variance,
                a.variance_correlation,
                a.ticks_per_hour,
                a.fixed_leg_payment_frequency_code,
                a.enabled,
                a.auto_start,
                a.description,
                a.price_source,
                a.rate_source,
                a.derived_spread_basis_points,
                a.derived_spread_source,
                a.xccy_basis_basis_points,
                a.xccy_basis_source,
                a.provider_code
            from ores_dq_ir_curve_generation_configs_artefact_tbl a
            where a.dataset_id = p_dataset_id
            order by a.currency_code, a.index_family
        loop
            select exists (
                select 1 from ores_synthetic_ir_curve_generation_configs_tbl existing
                where existing.tenant_id = p_target_tenant_id
                  and existing.party_id = v_party_id
                  and existing.config_id = v_config_id
                  and existing.currency_code = r.currency_code
                  and existing.index_family = r.index_family
                  and existing.tenor = r.tenor
                  and existing.valid_to = ores_utility_infinity_timestamp_fn()
            ) into v_exists;

            if p_mode = 'insert_only' and v_exists then
                v_skipped := v_skipped + 1;
                continue;
            end if;

            insert into ores_synthetic_ir_curve_generation_configs_tbl (
                tenant_id, id, version, party_id, config_id, folder_id,
                currency_code, index_family, tenor, role, process_type,
                ticks_per_hour, enabled,
                auto_start, description,
                fixed_leg_payment_frequency_code, source_name,
                price_source, rate_source,
                derived_spread_basis_points, derived_spread_source,
                xccy_basis_basis_points, xccy_basis_source,
                asset_class_code,
                modified_by, performed_by, change_reason_code, change_commentary
            )
            select
                p_target_tenant_id,
                coalesce(existing.id, gen_random_uuid()),
                coalesce(existing.version, 0),
                v_party_id, v_config_id, v_ir_folder_id,
                                r.currency_code, r.index_family, r.tenor,
                -- A term curve projects forward rates and discounts off the overnight
                -- curve; an overnight or meeting-dated curve discounts off itself. The
                -- insert trigger has checked the tenor against the family's catalogue
                -- row, so a tenor that is not the family's dated tenor is a term tenor.
                -- The role is what a consumer reads to decide whether a curve may
                -- discount, so a term feed is never taken for a discount curve.
                case when r.tenor <> ''
                      and not exists (
                          select 1 from ores_synthetic_ir_curve_index_families_tbl f
                          where f.tenant_id = ores_utility_system_tenant_id_fn()
                            and f.code = r.index_family
                            and f.dated_tenor = r.tenor
                            and f.valid_to = ores_utility_infinity_timestamp_fn())
                     then 'projection'
                     else 'self_discounting' end,
                r.process_type,
                r.ticks_per_hour,
                coalesce(r.enabled, true),
                coalesce(r.auto_start, false),
                r.description,
                r.fixed_leg_payment_frequency_code,
                -- The source name by the naming scheme, as a spot's is.
                ores_synthetic_yield_curve_name_fn(
                    coalesce(r.provider_code, lower(replace(v_config_name, ' ', ''))),
                    r.index_family, r.currency_code, r.tenor),
                r.price_source,
                r.rate_source,
                r.derived_spread_basis_points,
                r.derived_spread_source,
                r.xccy_basis_basis_points,
                r.xccy_basis_source,
                'interest_rates',
                coalesce(ores_iam_current_service_fn(), current_user), current_user,
                'system.external_data_import', 'Published from DQ dataset: ' || v_dataset_name
            from (select 1) as _dummy
            left join ores_synthetic_ir_curve_generation_configs_tbl existing
                on existing.tenant_id = p_target_tenant_id
               and existing.party_id = v_party_id
               and existing.config_id = v_config_id
               and existing.currency_code = r.currency_code
               and existing.index_family = r.index_family
               and existing.tenor = r.tenor
               and existing.valid_to = ores_utility_infinity_timestamp_fn()
            returning id, version into v_ir_config_id, v_new_version;

            if v_new_version = 1 then
                v_inserted := v_inserted + 1;
            else
                v_updated := v_updated + 1;
            end if;

            -- Process parameters are a complete set per (curve, process type):
            -- materialise the artefact's flat columns onto the row-based
            -- store. The artefact snapshot predates the row-based
            -- architecture, so it is fixed-shape (the four 1-factor
            -- parameters, the shift a square-root process reads and the three
            -- parameters of the unspanned variance factor; a type with no
            -- definition for one drops it in the join, so such a value is
            -- not written); multi-parameter models like
            -- TWO_FACTOR_GAUSSIAN are created directly against the live table, not via a DQ
            -- artefact, and a mis-targeted artefact fails loudly in the
            -- mapping layer (missing required parameters).
            update ores_synthetic_config_process_parameter_values_tbl existing
            set valid_to = clock_timestamp()
            where existing.tenant_id = p_target_tenant_id
              and existing.config_id = v_ir_config_id
              and existing.valid_to = ores_utility_infinity_timestamp_fn()
              and existing.parameter_definition_id not in (
                  select d.id
                  from (values ('kappa'), ('theta'), ('sigma'), ('initial_rate'), ('shift'),
                               ('variance_reversion'), ('volatility_of_variance'),
                               ('variance_correlation')) as p(parameter_name)
                  join ores_synthetic_process_parameter_definitions_tbl d
                    on d.tenant_id = ores_utility_system_tenant_id_fn()
                   and d.process_type_code = r.process_type
                   and d.parameter_name = p.parameter_name
                   and d.valid_to = ores_utility_infinity_timestamp_fn()
              );

            insert into ores_synthetic_config_process_parameter_values_tbl (
                tenant_id, id, version, config_id, parameter_definition_id, parameter_value,
                modified_by, performed_by, change_reason_code, change_commentary
            )
            select
                p_target_tenant_id,
                coalesce(existing_p.id, gen_random_uuid()),
                coalesce(existing_p.version, 0),
                v_ir_config_id, d.id, p.parameter_value,
                coalesce(ores_iam_current_service_fn(), current_user), current_user,
                'system.external_data_import', 'Published from DQ dataset: ' || v_dataset_name
            from (values
                ('kappa', r.kappa),
                ('theta', r.theta),
                ('sigma', r.sigma),
                ('initial_rate', r.initial_rate),
                ('shift', r.shift),
                ('variance_reversion', r.variance_reversion),
                ('volatility_of_variance', r.volatility_of_variance),
                ('variance_correlation', r.variance_correlation)
            ) as p(parameter_name, parameter_value)
            join ores_synthetic_process_parameter_definitions_tbl d
                on d.tenant_id = ores_utility_system_tenant_id_fn()
               and d.process_type_code = r.process_type
               and d.parameter_name = p.parameter_name
               and d.valid_to = ores_utility_infinity_timestamp_fn()
            left join ores_synthetic_config_process_parameter_values_tbl existing_p
                on existing_p.tenant_id = p_target_tenant_id
               and existing_p.config_id = v_ir_config_id
               and existing_p.parameter_definition_id = d.id
               and existing_p.valid_to = ores_utility_infinity_timestamp_fn();

            -- Curve Template entries are a complete set per (curve, dataset),
            -- not a sparse independently-upserted list: void any existing entry
            -- whose sequence_index is no longer part of this dataset's template,
            -- same rule as FX's GMM component sync above.
            update ores_synthetic_ir_curve_template_entries_tbl existing
            set valid_to = clock_timestamp()
            where existing.tenant_id = p_target_tenant_id
              and existing.ir_curve_config_id = v_ir_config_id
              and existing.valid_to = ores_utility_infinity_timestamp_fn()
              and existing.sequence_index not in (
                  select e.sequence_index
                  from ores_dq_ir_curve_template_entries_artefact_tbl e
                  where e.dataset_id = p_dataset_id
                    and e.currency_code = r.currency_code
                    and e.index_family = r.index_family
                    and e.tenor = r.tenor
              );

            for er in
                select e.sequence_index, e.start_tenor_code, e.end_tenor_code, e.instrument_code
                from ores_dq_ir_curve_template_entries_artefact_tbl e
                where e.dataset_id = p_dataset_id
                  and e.currency_code = r.currency_code
                  and e.index_family = r.index_family
                  and e.tenor = r.tenor
                order by e.sequence_index
            loop
                select exists (
                    select 1 from ores_synthetic_ir_curve_template_entries_tbl existing
                    where existing.tenant_id = p_target_tenant_id
                      and existing.ir_curve_config_id = v_ir_config_id
                      and existing.sequence_index = er.sequence_index
                      and existing.valid_to = ores_utility_infinity_timestamp_fn()
                ) into v_exists;

                if not (p_mode = 'insert_only' and v_exists) then
                    insert into ores_synthetic_ir_curve_template_entries_tbl (
                        tenant_id, id, version, party_id, ir_curve_config_id, sequence_index,
                        start_tenor_code, end_tenor_code, instrument_code,
                        modified_by, performed_by, change_reason_code, change_commentary
                    )
                    select
                        p_target_tenant_id,
                        coalesce(existing_e.id, gen_random_uuid()),
                        coalesce(existing_e.version, 0),
                        v_party_id, v_ir_config_id, er.sequence_index,
                        er.start_tenor_code, er.end_tenor_code, er.instrument_code,
                        coalesce(ores_iam_current_service_fn(), current_user), current_user,
                        'system.external_data_import', 'Published from DQ dataset: ' || v_dataset_name
                    from (select 1) as _dummy2
                    left join ores_synthetic_ir_curve_template_entries_tbl existing_e
                        on existing_e.tenant_id = p_target_tenant_id
                       and existing_e.ir_curve_config_id = v_ir_config_id
                       and existing_e.sequence_index = er.sequence_index
                       and existing_e.valid_to = ores_utility_infinity_timestamp_fn();
                end if;
            end loop;
        end loop;
    end if;

    -- =========================================================================
    -- FX volatility surfaces: only resolved/populated if this dataset has
    -- surface rows. Each published row takes its artefact row's id, which the
    -- generator makes stable, so a second publish writes new versions of the
    -- same rows rather than new ones, and a feed's expiries and contributor
    -- links name it by that id.
    -- =========================================================================

    if exists (
        select 1 from ores_dq_fx_vol_surface_feeds_artefact_tbl a
        where a.dataset_id = p_dataset_id
    ) then
        if v_fx_asset_class_folder_id is null then
            select id into v_fx_asset_class_folder_id
            from ores_synthetic_folders_tbl
            where tenant_id = p_target_tenant_id and party_id = v_party_id
              and kind = 'asset_class' and parent_id = v_collection_folder_id and name = 'FX'
              and valid_to = ores_utility_infinity_timestamp_fn();
        end if;
        if v_fx_asset_class_folder_id is null then
            v_fx_asset_class_folder_id := gen_random_uuid();
            insert into ores_synthetic_folders_tbl (
                tenant_id, id, version, party_id, parent_id, name, kind, collection_id,
                modified_by, performed_by, change_reason_code, change_commentary
            ) values (
                p_target_tenant_id, v_fx_asset_class_folder_id, 0, v_party_id, v_collection_folder_id,
                'FX', 'asset_class', null,
                coalesce(ores_iam_current_service_fn(), current_user), current_user,
                'system.external_data_import', 'Asset class folder'
            );
        end if;

        select id into v_vol_folder_id
        from ores_synthetic_folders_tbl
        where tenant_id = p_target_tenant_id and party_id = v_party_id
          and kind = 'instrument_type' and parent_id = v_fx_asset_class_folder_id
          and name = 'FX Volatility'
          and valid_to = ores_utility_infinity_timestamp_fn();
        if v_vol_folder_id is null then
            v_vol_folder_id := gen_random_uuid();
            insert into ores_synthetic_folders_tbl (
                tenant_id, id, version, party_id, parent_id, name, kind, collection_id,
                modified_by, performed_by, change_reason_code, change_commentary
            ) values (
                p_target_tenant_id, v_vol_folder_id, 0, v_party_id, v_fx_asset_class_folder_id,
                'FX Volatility', 'instrument_type', null,
                coalesce(ores_iam_current_service_fn(), current_user), current_user,
                'system.external_data_import', 'Instrument type folder'
            );
        end if;

        for r in
            select * from ores_dq_vol_contributors_artefact_tbl a
            where a.dataset_id = p_dataset_id order by a.provider_code, a.surface_kind
        loop
            select exists (
                select 1 from ores_synthetic_vol_contributors_tbl existing
                where existing.tenant_id = p_target_tenant_id and existing.id = r.id
                  and existing.valid_to = ores_utility_infinity_timestamp_fn()
            ) into v_exists;
            if p_mode = 'insert_only' and v_exists then
                v_skipped := v_skipped + 1;
                continue;
            end if;
            insert into ores_synthetic_vol_contributors_tbl (
                tenant_id, id, version, party_id, provider_code, surface_kind, noise,
                wing_widening, expiry_widening, quote_step, missing_probability, stale_probability,
                outlier_probability, outlier_size, bias,
                modified_by, performed_by, change_reason_code, change_commentary
            )
            select
                p_target_tenant_id, r.id, coalesce(existing.version, 0), v_party_id,
                r.provider_code, r.surface_kind, r.noise, r.wing_widening, r.expiry_widening,
                r.quote_step,
                r.missing_probability, r.stale_probability, r.outlier_probability,
                r.outlier_size, r.bias,
                coalesce(ores_iam_current_service_fn(), current_user), current_user,
                'system.external_data_import', 'Published from DQ dataset: ' || v_dataset_name
            from (select 1) as _contributor
            left join ores_synthetic_vol_contributors_tbl existing
                on existing.tenant_id = p_target_tenant_id and existing.id = r.id
               and existing.valid_to = ores_utility_infinity_timestamp_fn()
            returning version into v_new_version;
            if v_new_version = 1 then
                v_inserted := v_inserted + 1;
            else
                v_updated := v_updated + 1;
            end if;
        end loop;

        for r in
            select * from ores_dq_fx_vol_surface_feeds_artefact_tbl a
            where a.dataset_id = p_dataset_id
            order by a.base_currency_code, a.quote_currency_code
        loop
            select exists (
                select 1 from ores_synthetic_fx_vol_surface_feeds_tbl existing
                where existing.tenant_id = p_target_tenant_id and existing.id = r.id
                  and existing.valid_to = ores_utility_infinity_timestamp_fn()
            ) into v_exists;
            if p_mode = 'insert_only' and v_exists then
                v_skipped := v_skipped + 1;
                continue;
            end if;
            insert into ores_synthetic_fx_vol_surface_feeds_tbl (
                tenant_id, id, version, party_id, config_id, folder_id,
                base_currency_code, quote_currency_code, source_name,
                ticks_per_hour, enabled, auto_start, asset_class_code,
                arrival_mode, branching_ratio, decay, sensitivity,
                skew_reversion, skew_volatility, curvature_reversion, curvature_volatility,
                spot_skew_correlation, segment_correlation,
                start_skew, start_curvature, spot_oresmd_uri, spot_provider_code,
                base_curve_name, quote_curve_name,
                modified_by, performed_by, change_reason_code, change_commentary
            )
            select
                p_target_tenant_id, r.id, coalesce(existing.version, 0), v_party_id,
                v_config_id, v_vol_folder_id,
                r.base_currency_code, r.quote_currency_code,
                ores_synthetic_fx_vol_surface_name_fn(
                    coalesce(r.provider_code, lower(replace(v_config_name, ' ', ''))),
                    r.base_currency_code, r.quote_currency_code),
                r.ticks_per_hour, r.enabled, r.auto_start, 'fx',
                r.arrival_mode, r.branching_ratio, r.decay, r.sensitivity,
                r.skew_reversion, r.skew_volatility, r.curvature_reversion, r.curvature_volatility,
                r.spot_skew_correlation, r.segment_correlation,
                r.start_skew, r.start_curvature,
                -- The surface's edges: the spot it reads, by URI and provider, and its two
                -- discounting curves, by name. The dataset states them, because a latent
                -- surface's collection is not the vendor whose spot and curves it reads.
                r.spot_oresmd_uri, r.spot_provider_code, r.base_curve_name, r.quote_curve_name,
                coalesce(ores_iam_current_service_fn(), current_user), current_user,
                'system.external_data_import', 'Published from DQ dataset: ' || v_dataset_name
            from (select 1) as _feed
            left join ores_synthetic_fx_vol_surface_feeds_tbl existing
                on existing.tenant_id = p_target_tenant_id and existing.id = r.id
               and existing.valid_to = ores_utility_infinity_timestamp_fn()
            returning version into v_new_version;
            if v_new_version = 1 then
                v_inserted := v_inserted + 1;
            else
                v_updated := v_updated + 1;
            end if;
        end loop;

        for r in
            select * from ores_dq_fx_vol_surface_feed_expiries_artefact_tbl a
            where a.dataset_id = p_dataset_id order by a.feed_id, a.tenor
        loop
            insert into ores_synthetic_fx_vol_surface_feed_expiries_tbl (
                tenant_id, id, version, party_id, feed_id, tenor, atm_vol,
                variance_reversion, variance_volatility,
                modified_by, performed_by, change_reason_code, change_commentary
            )
            select
                p_target_tenant_id, r.id, coalesce(existing.version, 0), v_party_id,
                r.feed_id, r.tenor, r.atm_vol, r.variance_reversion, r.variance_volatility,
                coalesce(ores_iam_current_service_fn(), current_user), current_user,
                'system.external_data_import', 'Published from DQ dataset: ' || v_dataset_name
            from (select 1) as _expiry
            left join ores_synthetic_fx_vol_surface_feed_expiries_tbl existing
                on existing.tenant_id = p_target_tenant_id and existing.id = r.id
               and existing.valid_to = ores_utility_infinity_timestamp_fn()
            where not (p_mode = 'insert_only' and existing.id is not null)
            returning version into v_new_version;
            if not found then
                v_skipped := v_skipped + 1;
            elsif v_new_version = 1 then
                v_inserted := v_inserted + 1;
            else
                v_updated := v_updated + 1;
            end if;
        end loop;

        -- A view is a feed of its vendor's collection: each lands in its contributor's
        -- provider's collection, named in the vendor's namespace by the scheme. A new view names
        -- no folder, so the placement trigger files it under the collection's FX volatility
        -- folder; a republished view keeps the folder it has.
        for r in
            select a.*, c.provider_code, s.base_currency_code, s.quote_currency_code,
                   vendor.id as vendor_config_id
            from ores_dq_fx_vol_views_artefact_tbl a
            join ores_synthetic_vol_contributors_tbl c
              on c.tenant_id = p_target_tenant_id and c.id = a.contributor_id
             and c.valid_to = ores_utility_infinity_timestamp_fn()
            join ores_synthetic_fx_vol_surface_feeds_tbl s
              on s.tenant_id = p_target_tenant_id and s.id = a.feed_id
             and s.valid_to = ores_utility_infinity_timestamp_fn()
            left join ores_synthetic_market_data_generation_configs_tbl vendor
              on vendor.tenant_id = p_target_tenant_id and vendor.provider_code = c.provider_code
             and vendor.valid_to = ores_utility_infinity_timestamp_fn()
            where a.dataset_id = p_dataset_id order by a.feed_id, a.contributor_id
        loop
            if r.vendor_config_id is null then
                raise exception 'The view of contributor % has no collection of its provider % to live in.',
                    r.contributor_id, r.provider_code;
            end if;
            insert into ores_synthetic_fx_vol_views_tbl (
                tenant_id, id, version, party_id, feed_id, contributor_id,
                config_id, folder_id, source_name, enabled, auto_start,
                modified_by, performed_by, change_reason_code, change_commentary
            )
            select
                p_target_tenant_id, r.id, coalesce(existing.version, 0), v_party_id,
                r.feed_id, r.contributor_id, r.vendor_config_id,
                existing.folder_id,
                ores_synthetic_fx_option_view_name_fn(
                    r.provider_code, r.base_currency_code, r.quote_currency_code),
                true, true,
                coalesce(ores_iam_current_service_fn(), current_user), current_user,
                'system.external_data_import', 'Published from DQ dataset: ' || v_dataset_name
            from (select 1) as _link
            left join ores_synthetic_fx_vol_views_tbl existing
                on existing.tenant_id = p_target_tenant_id and existing.id = r.id
               and existing.valid_to = ores_utility_infinity_timestamp_fn()
            where not (p_mode = 'insert_only' and existing.id is not null)
            returning version into v_new_version;
            if not found then
                v_skipped := v_skipped + 1;
            elsif v_new_version = 1 then
                v_inserted := v_inserted + 1;
            else
                v_updated := v_updated + 1;
            end if;
        end loop;
    end if;

    -- =========================================================================
    -- Swaption volatility surfaces: one row per currency, each swap tenor a
    -- latent surface of its own, and the views that quote it. A view's
    -- contributor is the vendor's noise profile its FX views share, which the
    -- dataset publishes above or an earlier publish wrote.
    -- =========================================================================

    if exists (
        select 1 from ores_dq_swaption_vol_surface_feeds_artefact_tbl a
        where a.dataset_id = p_dataset_id
    ) then
        if v_ir_asset_class_folder_id is null then
            select id into v_ir_asset_class_folder_id
            from ores_synthetic_folders_tbl
            where tenant_id = p_target_tenant_id and party_id = v_party_id
              and kind = 'asset_class' and parent_id = v_collection_folder_id and name = 'Rates'
              and valid_to = ores_utility_infinity_timestamp_fn();
        end if;
        if v_ir_asset_class_folder_id is null then
            v_ir_asset_class_folder_id := gen_random_uuid();
            insert into ores_synthetic_folders_tbl (
                tenant_id, id, version, party_id, parent_id, name, kind, collection_id,
                modified_by, performed_by, change_reason_code, change_commentary
            ) values (
                p_target_tenant_id, v_ir_asset_class_folder_id, 0, v_party_id, v_collection_folder_id,
                'Rates', 'asset_class', null,
                coalesce(ores_iam_current_service_fn(), current_user), current_user,
                'system.external_data_import', 'Asset class folder'
            );
        end if;

        select id into v_ir_vol_folder_id
        from ores_synthetic_folders_tbl
        where tenant_id = p_target_tenant_id and party_id = v_party_id
          and kind = 'instrument_type' and parent_id = v_ir_asset_class_folder_id
          and name = 'IR Volatility'
          and valid_to = ores_utility_infinity_timestamp_fn();
        if v_ir_vol_folder_id is null then
            v_ir_vol_folder_id := gen_random_uuid();
            insert into ores_synthetic_folders_tbl (
                tenant_id, id, version, party_id, parent_id, name, kind, collection_id,
                modified_by, performed_by, change_reason_code, change_commentary
            ) values (
                p_target_tenant_id, v_ir_vol_folder_id, 0, v_party_id, v_ir_asset_class_folder_id,
                'IR Volatility', 'instrument_type', null,
                coalesce(ores_iam_current_service_fn(), current_user), current_user,
                'system.external_data_import', 'Instrument type folder'
            );
        end if;

        for r in
            select * from ores_dq_swaption_vol_surface_feeds_artefact_tbl a
            where a.dataset_id = p_dataset_id order by a.currency_code
        loop
            insert into ores_synthetic_swaption_vol_surface_feeds_tbl (
                tenant_id, id, version, party_id, config_id, folder_id,
                currency_code, source_name, ticks_per_hour, enabled, auto_start, asset_class_code,
                arrival_mode, branching_ratio, decay, sensitivity,
                skew_reversion, skew_volatility, curvature_reversion, curvature_volatility,
                rate_skew_correlation, segment_correlation,
                variance_reversion, variance_volatility,
                expiries, terms, curve_name,
                modified_by, performed_by, change_reason_code, change_commentary
            )
            select
                p_target_tenant_id, r.id, coalesce(existing.version, 0), v_party_id,
                v_config_id, v_ir_vol_folder_id,
                r.currency_code,
                ores_synthetic_swaption_vol_surface_name_fn(
                    coalesce(r.provider_code, lower(replace(v_config_name, ' ', ''))),
                    r.currency_code),
                r.ticks_per_hour, r.enabled, r.auto_start, 'interest_rates',
                r.arrival_mode, r.branching_ratio, r.decay, r.sensitivity,
                r.skew_reversion, r.skew_volatility, r.curvature_reversion, r.curvature_volatility,
                r.rate_skew_correlation, r.segment_correlation,
                r.variance_reversion, r.variance_volatility,
                r.expiries, r.terms, r.curve_name,
                coalesce(ores_iam_current_service_fn(), current_user), current_user,
                'system.external_data_import', 'Published from DQ dataset: ' || v_dataset_name
            from (select 1) as _feed
            left join ores_synthetic_swaption_vol_surface_feeds_tbl existing
                on existing.tenant_id = p_target_tenant_id and existing.id = r.id
               and existing.valid_to = ores_utility_infinity_timestamp_fn()
            where not (p_mode = 'insert_only' and existing.id is not null)
            returning version into v_new_version;
            if not found then
                v_skipped := v_skipped + 1;
            elsif v_new_version = 1 then
                v_inserted := v_inserted + 1;
            else
                v_updated := v_updated + 1;
            end if;
        end loop;

        for r in
            select a.*, c.provider_code, s.currency_code, vendor.id as vendor_config_id
            from ores_dq_swaption_vol_views_artefact_tbl a
            join ores_synthetic_vol_contributors_tbl c
              on c.tenant_id = p_target_tenant_id and c.id = a.contributor_id
             and c.valid_to = ores_utility_infinity_timestamp_fn()
            join ores_synthetic_swaption_vol_surface_feeds_tbl s
              on s.tenant_id = p_target_tenant_id and s.id = a.feed_id
             and s.valid_to = ores_utility_infinity_timestamp_fn()
            left join ores_synthetic_market_data_generation_configs_tbl vendor
              on vendor.tenant_id = p_target_tenant_id and vendor.provider_code = c.provider_code
             and vendor.valid_to = ores_utility_infinity_timestamp_fn()
            where a.dataset_id = p_dataset_id order by a.feed_id, a.contributor_id
        loop
            if r.vendor_config_id is null then
                raise exception 'The swaption view of contributor % has no collection of its provider % to live in.',
                    r.contributor_id, r.provider_code;
            end if;
            insert into ores_synthetic_swaption_vol_views_tbl (
                tenant_id, id, version, party_id, feed_id, contributor_id,
                config_id, folder_id, source_name, enabled, auto_start,
                modified_by, performed_by, change_reason_code, change_commentary
            )
            select
                p_target_tenant_id, r.id, coalesce(existing.version, 0), v_party_id,
                r.feed_id, r.contributor_id, r.vendor_config_id,
                existing.folder_id,
                ores_synthetic_swaption_view_name_fn(r.provider_code, r.currency_code),
                true, true,
                coalesce(ores_iam_current_service_fn(), current_user), current_user,
                'system.external_data_import', 'Published from DQ dataset: ' || v_dataset_name
            from (select 1) as _link
            left join ores_synthetic_swaption_vol_views_tbl existing
                on existing.tenant_id = p_target_tenant_id and existing.id = r.id
               and existing.valid_to = ores_utility_infinity_timestamp_fn()
            where not (p_mode = 'insert_only' and existing.id is not null)
            returning version into v_new_version;
            if not found then
                v_skipped := v_skipped + 1;
            elsif v_new_version = 1 then
                v_inserted := v_inserted + 1;
            else
                v_updated := v_updated + 1;
            end if;
        end loop;
    end if;

    -- =========================================================================
    -- Cap and floor volatility surfaces: one row per index, sharing the state of
    -- the swaption surface of its curve, and the views that quote it. A view's
    -- contributor is the vendor's cap and floor noise profile, which the dataset
    -- publishes above or an earlier publish wrote.
    -- =========================================================================

    if exists (
        select 1 from ores_dq_cap_floor_vol_surface_feeds_artefact_tbl a
        where a.dataset_id = p_dataset_id
    ) then
        if v_ir_asset_class_folder_id is null then
            select id into v_ir_asset_class_folder_id
            from ores_synthetic_folders_tbl
            where tenant_id = p_target_tenant_id and party_id = v_party_id
              and kind = 'asset_class' and parent_id = v_collection_folder_id and name = 'Rates'
              and valid_to = ores_utility_infinity_timestamp_fn();
        end if;
        if v_ir_asset_class_folder_id is null then
            v_ir_asset_class_folder_id := gen_random_uuid();
            insert into ores_synthetic_folders_tbl (
                tenant_id, id, version, party_id, parent_id, name, kind, collection_id,
                modified_by, performed_by, change_reason_code, change_commentary
            ) values (
                p_target_tenant_id, v_ir_asset_class_folder_id, 0, v_party_id, v_collection_folder_id,
                'Rates', 'asset_class', null,
                coalesce(ores_iam_current_service_fn(), current_user), current_user,
                'system.external_data_import', 'Asset class folder'
            );
        end if;

        if v_ir_vol_folder_id is null then
            select id into v_ir_vol_folder_id
            from ores_synthetic_folders_tbl
            where tenant_id = p_target_tenant_id and party_id = v_party_id
              and kind = 'instrument_type' and parent_id = v_ir_asset_class_folder_id
              and name = 'IR Volatility'
              and valid_to = ores_utility_infinity_timestamp_fn();
        end if;
        if v_ir_vol_folder_id is null then
            v_ir_vol_folder_id := gen_random_uuid();
            insert into ores_synthetic_folders_tbl (
                tenant_id, id, version, party_id, parent_id, name, kind, collection_id,
                modified_by, performed_by, change_reason_code, change_commentary
            ) values (
                p_target_tenant_id, v_ir_vol_folder_id, 0, v_party_id, v_ir_asset_class_folder_id,
                'IR Volatility', 'instrument_type', null,
                coalesce(ores_iam_current_service_fn(), current_user), current_user,
                'system.external_data_import', 'Instrument type folder'
            );
        end if;

        for r in
            select * from ores_dq_cap_floor_vol_surface_feeds_artefact_tbl a
            where a.dataset_id = p_dataset_id order by a.index_name
        loop
            insert into ores_synthetic_cap_floor_vol_surface_feeds_tbl (
                tenant_id, id, version, party_id, config_id, folder_id,
                index_name, currency_code, source_name, ticks_per_hour, enabled, auto_start,
                asset_class_code, arrival_mode, branching_ratio, decay, sensitivity,
                index_tenor, rate_computation_period, maturities, strikes, curve_name,
                index_curve_name, modified_by, performed_by, change_reason_code, change_commentary
            )
            select
                p_target_tenant_id, r.id, coalesce(existing.version, 0), v_party_id,
                v_config_id, v_ir_vol_folder_id,
                r.index_name, r.currency_code,
                ores_synthetic_cap_floor_vol_surface_name_fn(
                    coalesce(r.provider_code, lower(replace(v_config_name, ' ', ''))),
                    r.index_name),
                r.ticks_per_hour, r.enabled, r.auto_start,
                'interest_rates', r.arrival_mode, r.branching_ratio, r.decay, r.sensitivity,
                r.index_tenor, r.rate_computation_period, r.maturities, r.strikes, r.curve_name,
                r.index_curve_name,
                coalesce(ores_iam_current_service_fn(), current_user), current_user,
                'system.external_data_import', 'Published from DQ dataset: ' || v_dataset_name
            from (select 1) as _feed
            left join ores_synthetic_cap_floor_vol_surface_feeds_tbl existing
                on existing.tenant_id = p_target_tenant_id and existing.id = r.id
               and existing.valid_to = ores_utility_infinity_timestamp_fn()
            where not (p_mode = 'insert_only' and existing.id is not null)
            returning version into v_new_version;
            if not found then
                v_skipped := v_skipped + 1;
            elsif v_new_version = 1 then
                v_inserted := v_inserted + 1;
            else
                v_updated := v_updated + 1;
            end if;
        end loop;

        for r in
            select a.*, c.provider_code, s.index_name, vendor.id as vendor_config_id
            from ores_dq_cap_floor_vol_views_artefact_tbl a
            join ores_synthetic_vol_contributors_tbl c
              on c.tenant_id = p_target_tenant_id and c.id = a.contributor_id
             and c.valid_to = ores_utility_infinity_timestamp_fn()
            join ores_synthetic_cap_floor_vol_surface_feeds_tbl s
              on s.tenant_id = p_target_tenant_id and s.id = a.feed_id
             and s.valid_to = ores_utility_infinity_timestamp_fn()
            left join ores_synthetic_market_data_generation_configs_tbl vendor
              on vendor.tenant_id = p_target_tenant_id and vendor.provider_code = c.provider_code
             and vendor.valid_to = ores_utility_infinity_timestamp_fn()
            where a.dataset_id = p_dataset_id order by a.feed_id, a.contributor_id
        loop
            if r.vendor_config_id is null then
                raise exception 'The cap and floor view of contributor % has no collection of its provider % to live in.',
                    r.contributor_id, r.provider_code;
            end if;
            insert into ores_synthetic_cap_floor_vol_views_tbl (
                tenant_id, id, version, party_id, feed_id, contributor_id,
                config_id, folder_id, source_name, enabled, auto_start,
                modified_by, performed_by, change_reason_code, change_commentary
            )
            select
                p_target_tenant_id, r.id, coalesce(existing.version, 0), v_party_id,
                r.feed_id, r.contributor_id, r.vendor_config_id,
                existing.folder_id,
                ores_synthetic_cap_floor_view_name_fn(r.provider_code, r.index_name),
                true, true,
                coalesce(ores_iam_current_service_fn(), current_user), current_user,
                'system.external_data_import', 'Published from DQ dataset: ' || v_dataset_name
            from (select 1) as _link
            left join ores_synthetic_cap_floor_vol_views_tbl existing
                on existing.tenant_id = p_target_tenant_id and existing.id = r.id
               and existing.valid_to = ores_utility_infinity_timestamp_fn()
            where not (p_mode = 'insert_only' and existing.id is not null)
            returning version into v_new_version;
            if not found then
                v_skipped := v_skipped + 1;
            elsif v_new_version = 1 then
                v_inserted := v_inserted + 1;
            else
                v_updated := v_updated + 1;
            end if;
        end loop;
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
-- Market Data Providers
-- =============================================================================

/**
 * Publishes the simulated market data providers from DQ into the provider
 * catalogue. The providers are the installation's, so the dataset is a member
 * of the system_core bundle and the only target this function accepts is the
 * system tenant: a tenant's own setup never writes the catalogue.
 */
-- compass:except(entity_writes/sql_writer) expires=2027-05-18 approver=marco reason=publishes the provider catalogue the dq dataset stages into the system tenant in one idempotent pass, the synthetic publish-from-dq pattern beside it
create or replace function ores_synthetic_publish_market_data_providers_from_dq_fn(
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

    if p_target_tenant_id is distinct from ores_utility_system_tenant_id_fn() then
        raise exception 'The market data providers are the installation''s: publish them into the system tenant, not %', p_target_tenant_id;
    end if;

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
        update ores_synthetic_market_data_providers_tbl
        set valid_to = clock_timestamp()
        where tenant_id = p_target_tenant_id
          and valid_to = ores_utility_infinity_timestamp_fn();

        get diagnostics v_deleted = row_count;
    end if;

    for r in
        select dq.code, dq.name, dq.kind, dq.description, dq.display_order
        from ores_dq_market_data_providers_artefact_tbl dq
        where dq.dataset_id = p_dataset_id
          and dq.tenant_id = ores_utility_system_tenant_id_fn()
        order by dq.display_order, dq.code
    loop
        select exists (
            select 1 from ores_synthetic_market_data_providers_tbl existing
            where existing.tenant_id = p_target_tenant_id
              and existing.code = r.code
              and existing.valid_to = ores_utility_infinity_timestamp_fn()
        ) into v_exists;

        if p_mode = 'insert_only' and v_exists then
            v_skipped := v_skipped + 1;
            continue;
        end if;

        insert into ores_synthetic_market_data_providers_tbl (
            tenant_id, code, version, name, kind, description, display_order,
            modified_by, performed_by, change_reason_code, change_commentary
        ) values (
            p_target_tenant_id, r.code, 0, r.name, r.kind, r.description, r.display_order,
            coalesce(ores_iam_current_service_fn(), current_user), current_user,
            'system.external_data_import', 'Imported from DQ dataset: ' || v_dataset_name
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
