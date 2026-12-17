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
-- The settings of one InflationCurve entry of a curveconfig.xml, one row per curve_definition in the InflationCurves section: the nominal curve it is built over, whether it is zero coupon or year on year, its lag and frequency, and its interpolation. The quotes it is built from are rows of curve_quote. Its seasonality is a row of inflation_seasonality, present only when the curve states one, and the seasonality factors are rows of inflation_seasonality_factor. The schema also allows a list of segments, each a convention and quotes. No corpus document writes one, and the mapper refuses an entry that does rather than lose it. - Artefact Table
-- =============================================================================

create table if not exists "ores_dq_inflation_curve_configs_artefact_tbl" (
    "dataset_id" uuid not null,
    "tenant_id" uuid not null,
    "row_id" uuid not null default gen_random_uuid(),
    "id" uuid not null,
    "version" integer not null,
    "party_id" uuid not null,
    "curve_definition_id" uuid not null,
    "nominal_term_structure" text not null,
    "inflation_type" text not null,
    "conventions" text null,
    "has_quotes" boolean not null,
    "extrapolation" text null,
    "calendar" text not null,
    "day_counter" text null,
    "lag" text not null,
    "frequency" text not null,
    "base_rate" text null,
    "tolerance" double precision null,
    "use_last_fixing_date" text null,
    "interpolation_variable" text null,
    "interpolation_method" text null
    ,"change_reason_code" text
    ,"change_commentary" text
    ,"modified_by" text
    ,"recorded_at" timestamp with time zone
    ,primary key ("row_id")
);

create index if not exists dq_inflation_curve_configs_artefact_dataset_idx
on ores_dq_inflation_curve_configs_artefact_tbl (dataset_id);

create index if not exists dq_inflation_curve_configs_artefact_tenant_idx
on ores_dq_inflation_curve_configs_artefact_tbl (tenant_id);

create index if not exists dq_inflation_curve_configs_artefact_id_idx
on ores_dq_inflation_curve_configs_artefact_tbl (id);
