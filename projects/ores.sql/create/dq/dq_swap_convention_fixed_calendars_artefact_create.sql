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
-- One platform calendar of the calendar a swap convention states in ORE's <FixedCalendar>. ORE writes a calendar there as one name or as several joined, and a joint calendar's business days are those of every member. The platform holds each member as a row of its own, so each is checked against ores_refdata_calendars_tbl, as the advance calendars of a currency pair convention are held. A convention with one calendar has one row. The rows of a convention are written whole: the conventions document states every member, and the platform translates each to and from ORE's names at the ORE boundary. A member a later document no longer states is not removed by that document's import, as no family's import removes a row the document does not name. - Artefact Table
-- =============================================================================

create table if not exists "ores_dq_swap_convention_fixed_calendars_artefact_tbl" (
    "dataset_id" uuid not null,
    "tenant_id" uuid not null,
    "row_id" uuid not null default gen_random_uuid(),
    "id" text not null,
    "version" integer not null,
    "party_id" uuid not null,
    "convention_id" text not null,
    "calendar_code" text not null
    ,"change_reason_code" text
    ,"change_commentary" text
    ,"modified_by" text
    ,"recorded_at" timestamp with time zone
    ,primary key ("row_id")
);

create index if not exists dq_swap_convention_fixed_calendars_artefact_dataset_idx
on ores_dq_swap_convention_fixed_calendars_artefact_tbl (dataset_id);

create index if not exists dq_swap_convention_fixed_calendars_artefact_tenant_idx
on ores_dq_swap_convention_fixed_calendars_artefact_tbl (tenant_id);

create index if not exists dq_swap_convention_fixed_calendars_artefact_id_idx
on ores_dq_swap_convention_fixed_calendars_artefact_tbl (id);
