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
-- Describes how ORE builds a basis swap whose two legs reference a BMA municipal index and an IBOR or overnight index, and how each leg's payments are scheduled. Corresponds to the <BMABasisSwap> element in ORE conventions.xml. The id field is the natural key (ORE <Id> element). Three fields are required and the rest are optional. The corpus sets the two payment lags, the settlement days, the index payment period and the overnight lockout days in one element each, and never sets either payment calendar or either payment convention. - Artefact Table
-- =============================================================================

create table if not exists "ores_dq_bma_basis_swap_conventions_artefact_tbl" (
    "dataset_id" uuid not null,
    "tenant_id" uuid not null,
    "row_id" uuid not null default gen_random_uuid(),
    "id" text not null,
    "version" integer not null,
    "party_id" uuid not null,
    "index" text not null,
    "bma_index" text not null,
    "bma_payment_calendar" text null,
    "bma_payment_convention" text null,
    "bma_payment_lag" integer null,
    "index_payment_calendar" text null,
    "index_payment_convention" text null,
    "index_payment_lag" integer null,
    "index_settlement_days" integer null,
    "index_payment_period" text null,
    "overnight_lockout_days" integer null,
    "oresmd_uri" text null
    ,"change_reason_code" text
    ,"change_commentary" text
    ,"modified_by" text
    ,"recorded_at" timestamp with time zone
    ,primary key ("row_id")
);

create index if not exists dq_bma_basis_swap_conventions_artefact_dataset_idx
on ores_dq_bma_basis_swap_conventions_artefact_tbl (dataset_id);

create index if not exists dq_bma_basis_swap_conventions_artefact_tenant_idx
on ores_dq_bma_basis_swap_conventions_artefact_tbl (tenant_id);

create index if not exists dq_bma_basis_swap_conventions_artefact_id_idx
on ores_dq_bma_basis_swap_conventions_artefact_tbl (id);
