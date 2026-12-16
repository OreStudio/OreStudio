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
-- Defines the fixed-leg schedule and the floating-leg index for a standard interest rate swap. Used by ORE to bootstrap par swap rates off a yield curve. Corresponds to the <Swap> element in ORE conventions.xml. Its fixed calendar, which may join several calendars, is held as one row per member in [[id:598FA282-F0C0-4C80-99BC-74C59217BEDD][ores.refdata.swap_convention_fixed_calendar]]. - Artefact Table
-- =============================================================================

create table if not exists "ores_dq_swap_conventions_artefact_tbl" (
    "dataset_id" uuid not null,
    "tenant_id" uuid not null,
    "row_id" uuid not null default gen_random_uuid(),
    "id" text not null,
    "version" integer not null,
    "party_id" uuid not null,
    "fixed_frequency" text not null,
    "fixed_convention" text null,
    "fixed_day_count_fraction" text not null,
    "index" text not null,
    "float_frequency" text null,
    "sub_periods_coupon_type" text null,
    "oresmd_uri" text null
    ,"change_reason_code" text
    ,"change_commentary" text
    ,"modified_by" text
    ,"recorded_at" timestamp with time zone
    ,primary key ("row_id")
);

create index if not exists dq_swap_conventions_artefact_dataset_idx
on ores_dq_swap_conventions_artefact_tbl (dataset_id);

create index if not exists dq_swap_conventions_artefact_tenant_idx
on ores_dq_swap_conventions_artefact_tbl (tenant_id);

create index if not exists dq_swap_conventions_artefact_id_idx
on ores_dq_swap_conventions_artefact_tbl (id);
