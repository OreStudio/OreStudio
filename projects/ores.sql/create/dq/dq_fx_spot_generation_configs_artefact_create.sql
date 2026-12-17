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
/*
 * AUTO-GENERATED FILE - DO NOT EDIT MANUALLY
 * Template: sql_schema_domain_entity_artefact_create.mustache
 * To modify, update the template and regenerate.
 */

-- =============================================================================
-- A typed sub-configuration owned by a market_data_generation_config. Describes how to synthesise the tick stream for a single FX spot rate: which ORE market key it produces, the starting price, the tick cadence, and the price process. The price process is a Gaussian Mixture Model whose components are held separately as gmm_component rows. Scoped to a tenant and a party. - Artefact Table
-- =============================================================================

create table if not exists "ores_dq_fx_spot_generation_configs_artefact_tbl" (
    "dataset_id" uuid not null,
    "tenant_id" uuid not null,
    "row_id" uuid not null default gen_random_uuid(),
    "id" uuid not null,
    "version" integer not null,
    "name" text not null,
    "description" text null,
    "enabled" boolean not null,
    "auto_start" boolean not null default false,
    "base_currency_code" text not null,
    "quote_currency_code" text not null,
    "gmm_initial_price" double precision not null,
    "ticks_per_hour" integer not null,
    "process_type" text not null,
    "price_source" text not null default 'fixed',
    "provider_code" text null,
    "arrival_mode" text not null default 'periodic',
    "branching_ratio" double precision not null default 0.0,
    "decay" double precision not null default 1.0,
    "sensitivity" double precision not null default 1.0,
    "variance_model" text not null default 'constant',
    "garch_alpha" double precision not null default 0.05,
    "garch_gamma" double precision not null default 0.0,
    "garch_beta" double precision not null default 0.9,
    "garch_long_run_persistence" double precision null,
    "garch_long_run_reaction" double precision null,
    "garch_window_days" integer not null default 1826
    ,"change_reason_code" text
    ,"change_commentary" text
    ,"modified_by" text
    ,"recorded_at" timestamp with time zone
    ,primary key ("row_id")
);

create index if not exists dq_fx_spot_generation_configs_artefact_dataset_idx
on ores_dq_fx_spot_generation_configs_artefact_tbl (dataset_id);

create index if not exists dq_fx_spot_generation_configs_artefact_tenant_idx
on ores_dq_fx_spot_generation_configs_artefact_tbl (tenant_id);

create index if not exists dq_fx_spot_generation_configs_artefact_id_idx
on ores_dq_fx_spot_generation_configs_artefact_tbl (id);

create index if not exists dq_fx_spot_generation_configs_artefact_base_currency_code_idx
on ores_dq_fx_spot_generation_configs_artefact_tbl (base_currency_code);

create index if not exists dq_fx_spot_generation_configs_artefact_quote_currency_code_idx
on ores_dq_fx_spot_generation_configs_artefact_tbl (quote_currency_code);
