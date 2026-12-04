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
 * Template: sql_schema_junction_artefact_create.mustache
 * To modify, update the template and regenerate.
 */

-- =============================================================================
-- Currency Pair Convention Calendar - Artefact Table
-- =============================================================================

create table if not exists "ores_dq_currency_pair_convention_calendars_artefact_tbl" (
    "dataset_id" uuid not null,
    "tenant_id" uuid not null,
    "row_id" uuid not null default gen_random_uuid(),
    "pair_code" text not null,
    "calendar_code" text not null,
    "version" integer not null
    ,"change_reason_code" text
    ,"change_commentary" text
    ,"modified_by" text
    ,"recorded_at" timestamp with time zone
    ,primary key ("row_id")
);

create index if not exists dq_currency_pair_convention_calendars_artefact_dataset_idx
on ores_dq_currency_pair_convention_calendars_artefact_tbl (dataset_id);

create index if not exists dq_currency_pair_convention_calendars_artefact_tenant_idx
on ores_dq_currency_pair_convention_calendars_artefact_tbl (tenant_id);

create index if not exists dq_currency_pair_convention_calendars_artefact_pair_idx
on ores_dq_currency_pair_convention_calendars_artefact_tbl (pair_code);

create index if not exists dq_currency_pair_convention_calendars_artefact_calendar_idx
on ores_dq_currency_pair_convention_calendars_artefact_tbl (calendar_code);
