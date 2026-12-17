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
-- A synthetic contributor, a provider of the simulator that quotes volatility as a broker does, holds one noise profile per kind of surface it quotes. A profile is stated in the volatility its surface kind quotes: lognormal volatility for an FX pair, normal volatility for a swaption. A vendor's profile is its own whatever pair or currency it quotes, so it is held once per kind here, and each fx_vol_view or swaption_vol_view of the vendor says which surfaces it quotes and reads the row of its kind. A profile of zeros is the clean contributor, whose quotes are the truth. The noise of a point is noise, widened on the wings by 1 + wing_widening * (0.5 - delta) and for long expiries by 1 + expiry_widening * (years - 1) past one year. - Artefact Table
-- =============================================================================

create table if not exists "ores_dq_vol_contributors_artefact_tbl" (
    "dataset_id" uuid not null,
    "tenant_id" uuid not null,
    "row_id" uuid not null default gen_random_uuid(),
    "id" uuid not null,
    "version" integer not null,
    "provider_code" text not null,
    "surface_kind" text not null,
    "noise" double precision not null,
    "wing_widening" double precision not null,
    "expiry_widening" double precision not null,
    "quote_step" double precision not null,
    "missing_probability" double precision not null,
    "stale_probability" double precision not null,
    "outlier_probability" double precision not null,
    "outlier_size" double precision not null,
    "bias" double precision not null
    ,"change_reason_code" text
    ,"change_commentary" text
    ,"modified_by" text
    ,"recorded_at" timestamp with time zone
    ,primary key ("row_id")
);

create index if not exists dq_vol_contributors_artefact_dataset_idx
on ores_dq_vol_contributors_artefact_tbl (dataset_id);

create index if not exists dq_vol_contributors_artefact_tenant_idx
on ores_dq_vol_contributors_artefact_tbl (tenant_id);

create index if not exists dq_vol_contributors_artefact_id_idx
on ores_dq_vol_contributors_artefact_tbl (id);

create index if not exists dq_vol_contributors_artefact_provider_code_idx
on ores_dq_vol_contributors_artefact_tbl (provider_code, surface_kind);
