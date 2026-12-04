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
-- A historical index fixing: the official value of a fixing index (identified via series_id) on a given fixing_date. Separate from observations: fixings are historical facts (e.g. EUR-EURIBOR-3M fixed at X on date Y) rather than forward-looking curve points. TimescaleDB hypertable partitioned by fixing_date with 30-day chunks. Corrections use the soft-update/soft-delete pattern (no GIST, no DELETE RULEs). No audit trail columns — volume makes them impractical. - Artefact Table
-- =============================================================================

create table if not exists "ores_dq_market_fixings_artefact_tbl" (
    "dataset_id" uuid not null,
    "tenant_id" uuid not null,
    "row_id" uuid not null default gen_random_uuid(),
    "oresmd_uri" text not null,
    "fixing_date" date not null,
    "value" numeric not null,
    "source" text null
    ,"change_reason_code" text
    ,"change_commentary" text
    ,"modified_by" text
    ,"recorded_at" timestamp with time zone
    ,check ("oresmd_uri" <> '')
    ,primary key ("row_id")
);

create index if not exists dq_market_fixings_artefact_dataset_idx
on ores_dq_market_fixings_artefact_tbl (dataset_id);

create index if not exists dq_market_fixings_artefact_tenant_idx
on ores_dq_market_fixings_artefact_tbl (tenant_id);

create index if not exists dq_market_fixings_artefact_oresmd_uri_idx
on ores_dq_market_fixings_artefact_tbl (oresmd_uri);

create unique index if not exists dq_market_fixings_artefact_series_date_idx
on ores_dq_market_fixings_artefact_tbl (tenant_id, dataset_id, oresmd_uri, fixing_date);
