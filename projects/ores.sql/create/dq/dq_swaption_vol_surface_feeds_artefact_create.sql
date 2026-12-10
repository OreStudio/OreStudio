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
-- A synthetic swaption volatility surface of one currency, struck against the curve curve_name names and following its short rate's law. Each swap tenor of terms is a latent eSSVI surface along expiries, on normal total variance, its expiries each an option on a forward swap of its own. Each tenor's state is the variance of each expiry, a skew driver and a curvature driver, each reverting to where the curve's law puts it. The surface is quoted by the vendors whose swaption_vol_view rows name it. - Artefact Table
-- =============================================================================

create table if not exists "ores_dq_swaption_vol_surface_feeds_artefact_tbl" (
    "dataset_id" uuid not null,
    "tenant_id" uuid not null,
    "row_id" uuid not null default gen_random_uuid(),
    "id" uuid not null,
    "version" integer not null,
    "currency_code" text not null,
    "provider_code" text null,
    "ticks_per_hour" integer not null,
    "enabled" boolean not null,
    "auto_start" boolean not null,
    "arrival_mode" text not null,
    "branching_ratio" double precision not null,
    "decay" double precision not null,
    "sensitivity" double precision not null,
    "skew_reversion" double precision not null,
    "skew_volatility" double precision not null,
    "curvature_reversion" double precision not null,
    "curvature_volatility" double precision not null,
    "rate_skew_correlation" double precision not null,
    "segment_correlation" double precision not null,
    "variance_reversion" double precision not null,
    "variance_volatility" double precision not null,
    "noise_scale" double precision not null,
    "expiries" text not null,
    "terms" text not null,
    "curve_name" text not null
    ,"change_reason_code" text
    ,"change_commentary" text
    ,"modified_by" text
    ,"recorded_at" timestamp with time zone
    ,primary key ("row_id")
);

create index if not exists dq_swaption_vol_surface_feeds_artefact_dataset_idx
on ores_dq_swaption_vol_surface_feeds_artefact_tbl (dataset_id);

create index if not exists dq_swaption_vol_surface_feeds_artefact_tenant_idx
on ores_dq_swaption_vol_surface_feeds_artefact_tbl (tenant_id);

create index if not exists dq_swaption_vol_surface_feeds_artefact_id_idx
on ores_dq_swaption_vol_surface_feeds_artefact_tbl (id);

create index if not exists dq_swaption_vol_surface_feeds_artefact_currency_code_idx
on ores_dq_swaption_vol_surface_feeds_artefact_tbl (currency_code);
