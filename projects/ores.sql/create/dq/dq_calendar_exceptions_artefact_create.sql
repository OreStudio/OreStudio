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
-- One row per one-off override for a single [[id:C09DF2B2-0E14-4742-8BAC-5D5842069580][calendar]] day, held by the party it belongs to, or by the installation when it belongs to everyone. A holiday is a party's fact. A party in Hong Kong closes on days a party in the United Kingdom opens, and both sit in one installation, so the row states the party it belongs to: party_id names the party, and a row that names none is the installation's. Two levels and no third: an exception is the installation's or a party's, never a tenant's, because a tenant's closure would close the day for every party it holds. The overlay is the shape [[id:B0BC735F-7E05-4882-A216-C250B26B0091][Precedence among the levels of reference data]] states: the installation states the day for every party, and a party states only the day it moves. Mirrors ores::analytics::quant::domain::calendar_exception plus the usual refdata plumbing. Applies uniformly to *any* calendar -- transcribed or user-authored, based or base-less: a based calendar's full override story is entirely calendar.base_calendar_code (which base) plus its own exception rows (what's different), no separate "adjustment" concept needed. QuantLib's own irregular, year-gated special dates (the UK's Jubilee bank holidays, the NYSE's special closings) are transcribed here, not folded into a [[id:875E96F6-3FC7-4E0B-8E3C-2AC0F8BD488F][calendar_rule]] row, so a rule stays a timeless, indefinitely-repeating pattern and the genuinely irregular part of a calendar stays flat, no-logic-at-all data. - Artefact Table
-- =============================================================================

create table if not exists "ores_dq_calendar_exceptions_artefact_tbl" (
    "dataset_id" uuid not null,
    "tenant_id" uuid not null,
    "row_id" uuid not null default gen_random_uuid(),
    "id" uuid not null,
    "version" integer not null,
    "calendar_code" text not null,
    "exception_date" date not null,
    "party_id" uuid null,
    "is_business_day" boolean not null default false,
    "description" text null
    ,"change_reason_code" text
    ,"change_commentary" text
    ,"modified_by" text
    ,"recorded_at" timestamp with time zone
    ,primary key ("row_id")
);

create index if not exists dq_calendar_exceptions_artefact_dataset_idx
on ores_dq_calendar_exceptions_artefact_tbl (dataset_id);

create index if not exists dq_calendar_exceptions_artefact_tenant_idx
on ores_dq_calendar_exceptions_artefact_tbl (tenant_id);

create index if not exists dq_calendar_exceptions_artefact_id_idx
on ores_dq_calendar_exceptions_artefact_tbl (id);
