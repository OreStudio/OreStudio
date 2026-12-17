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
-- The three curves a discount ratio segment is built from and the currency of each, as ORE's BaseCurve, NumeratorCurve and DenominatorCurve. They hold one invariant: the segment is the base curve times the ratio of the other two. ORE requires all three curves and their currencies, so every discount ratio segment has this part. A segment holds at most one row of this part, so the generated table adds the unique index on the live rows of (tenant_id, curve_segment_id). - Artefact Table
-- =============================================================================

create table if not exists "ores_dq_curve_segment_discount_ratios_artefact_tbl" (
    "dataset_id" uuid not null,
    "tenant_id" uuid not null,
    "row_id" uuid not null default gen_random_uuid(),
    "id" uuid not null,
    "version" integer not null,
    "party_id" uuid not null,
    "curve_segment_id" uuid not null,
    "base_curve" text not null,
    "base_curve_currency" text not null,
    "numerator_curve" text not null,
    "numerator_curve_currency" text not null,
    "denominator_curve" text not null,
    "denominator_curve_currency" text not null
    ,"change_reason_code" text
    ,"change_commentary" text
    ,"modified_by" text
    ,"recorded_at" timestamp with time zone
    ,primary key ("row_id")
);

create index if not exists dq_curve_segment_discount_ratios_artefact_dataset_idx
on ores_dq_curve_segment_discount_ratios_artefact_tbl (dataset_id);

create index if not exists dq_curve_segment_discount_ratios_artefact_tenant_idx
on ores_dq_curve_segment_discount_ratios_artefact_tbl (tenant_id);

create index if not exists dq_curve_segment_discount_ratios_artefact_id_idx
on ores_dq_curve_segment_discount_ratios_artefact_tbl (id);
