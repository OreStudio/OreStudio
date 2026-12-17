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
-- GLEIF LEI entity master data from LEI2 golden copy files - Artefact Table
-- =============================================================================

create table if not exists "ores_dq_lei_entities_artefact_tbl" (
    "dataset_id" uuid not null,
    "tenant_id" uuid not null,
    "row_id" uuid not null default gen_random_uuid(),
    "lei" text not null,
    "version" integer not null,
    "entity_legal_name" text not null,
    "entity_entity_category" text not null,
    "entity_entity_sub_category" text null,
    "entity_entity_status" text not null,
    "entity_legal_form_entity_legal_form_code" text null,
    "entity_legal_form_other_legal_form" text null,
    "entity_legal_jurisdiction" text null,
    "entity_legal_address_first_address_line" text null,
    "entity_legal_address_city" text null,
    "entity_legal_address_region" text null,
    "entity_legal_address_country" text not null,
    "entity_legal_address_postal_code" text null,
    "entity_headquarters_address_first_address_line" text null,
    "entity_headquarters_address_city" text null,
    "entity_headquarters_address_region" text null,
    "entity_headquarters_address_country" text null,
    "entity_headquarters_address_postal_code" text null,
    "entity_entity_creation_date" timestamp with time zone null,
    "registration_initial_registration_date" timestamp with time zone null,
    "registration_last_update_date" timestamp with time zone null,
    "registration_next_renewal_date" timestamp with time zone null,
    "registration_registration_status" text null,
    "entity_transliterated_name_1" text null,
    "entity_transliterated_name_1_type" text null
    ,"change_reason_code" text
    ,"change_commentary" text
    ,"modified_by" text
    ,"recorded_at" timestamp with time zone
    ,primary key ("row_id")
);

create index if not exists dq_lei_entities_artefact_dataset_idx
on ores_dq_lei_entities_artefact_tbl (dataset_id);

create index if not exists dq_lei_entities_artefact_tenant_idx
on ores_dq_lei_entities_artefact_tbl (tenant_id);

create index if not exists dq_lei_entities_artefact_lei_idx
on ores_dq_lei_entities_artefact_tbl (lei);

create index if not exists dq_lei_entities_artefact_entity_legal_address_country_idx
on ores_dq_lei_entities_artefact_tbl (entity_legal_address_country);

create index if not exists dq_lei_entities_artefact_entity_entity_category_idx
on ores_dq_lei_entities_artefact_tbl (entity_entity_category);
