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
-- One quoted point a surface's calibration reads: an expiry and a strike label, ATM, a risk reversal or butterfly at a delta, or a call or put at a delta, such as 25RR or 10P. Unlike a curve's pillars, a surface's pillars have no order the construction depends on, so a pillar is keyed by its point rather than by a sequence. Its quotes come from its sources in fx_vol_surface_pillar_source, one per contributor, each with the weight it carries in the calibration. expiry_code is a soft tenor reference, as the IR pillar's tenor codes are: the expiry is resolved to a date through the tenor machinery at the application layer. - Artefact Table
-- =============================================================================

create table if not exists "ores_dq_fx_vol_surface_pillars_artefact_tbl" (
    "dataset_id" uuid not null,
    "tenant_id" uuid not null,
    "row_id" uuid not null default gen_random_uuid(),
    "id" uuid not null,
    "version" integer not null,
    "party_id" uuid not null,
    "blueprint_id" uuid not null,
    "expiry_code" text not null,
    "strike_label" text not null
    ,"change_reason_code" text
    ,"change_commentary" text
    ,"modified_by" text
    ,"recorded_at" timestamp with time zone
    ,primary key ("row_id")
);

create index if not exists dq_fx_vol_surface_pillars_artefact_dataset_idx
on ores_dq_fx_vol_surface_pillars_artefact_tbl (dataset_id);

create index if not exists dq_fx_vol_surface_pillars_artefact_tenant_idx
on ores_dq_fx_vol_surface_pillars_artefact_tbl (tenant_id);

create index if not exists dq_fx_vol_surface_pillars_artefact_id_idx
on ores_dq_fx_vol_surface_pillars_artefact_tbl (id);
