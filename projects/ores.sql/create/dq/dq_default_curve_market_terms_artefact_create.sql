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
-- What a default curve built from market quotes states about those quotes, as ORE's DiscountCurve, Conventions and Quotes. The CDS spread, hazard rate, price, conventional spread and null constructions read them. A transition matrix reads only its Quotes, but every transition matrix in the ORE examples also states a discount curve and conventions, so the part holds them for that type too and the document round trips as written. A default curve configuration holds at most one row of this part, so the generated table adds the unique index on the live rows of (tenant_id, default_curve_configuration_id). - Artefact Table
-- =============================================================================

create table if not exists "ores_dq_default_curve_market_terms_artefact_tbl" (
    "dataset_id" uuid not null,
    "tenant_id" uuid not null,
    "row_id" uuid not null default gen_random_uuid(),
    "id" uuid not null,
    "version" integer not null,
    "party_id" uuid not null,
    "default_curve_configuration_id" uuid not null,
    "discount_curve" text null,
    "conventions" text null,
    "has_quotes" boolean not null
    ,"change_reason_code" text
    ,"change_commentary" text
    ,"modified_by" text
    ,"recorded_at" timestamp with time zone
    ,primary key ("row_id")
);

create index if not exists dq_default_curve_market_terms_artefact_dataset_idx
on ores_dq_default_curve_market_terms_artefact_tbl (dataset_id);

create index if not exists dq_default_curve_market_terms_artefact_tenant_idx
on ores_dq_default_curve_market_terms_artefact_tbl (tenant_id);

create index if not exists dq_default_curve_market_terms_artefact_id_idx
on ores_dq_default_curve_market_terms_artefact_tbl (id);
