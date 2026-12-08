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
-- Records that a party holds the FX forward set of one currency pair, and *how* the set is built, as a named, inspectable recipe: the forward set's counterpart of the FX volatility surface blueprint and of the IR curve bootstrap config. See [[id:AB7A0BE5-7EB8-5B44-B98D-05E0CD58E51D][covered interest parity]] for the construction the blueprint records. A currency pair and its convention are reference data every party shares, so the pair alone does not say which forward sets a party wants. The blueprint is that statement. A party's forward sets are the pairs its blueprints name: a pair with no blueprint is not a subject of the party, is never built for it, and is in no report of it. A pair with a blueprint and no set in use is a failure the party is told of. The blueprint names no quote source. The build reads the party's delivered spot of the pair and the party's published funding curve of each currency, and each of those is found by the pair and not by a reference the blueprint holds. method is a small, fixed vocabulary intrinsic to the record, held by a check constraint, as the surface blueprint's smile_model is. - Artefact Table
-- =============================================================================

create table if not exists "ores_dq_fx_forward_blueprints_artefact_tbl" (
    "dataset_id" uuid not null,
    "tenant_id" uuid not null,
    "row_id" uuid not null default gen_random_uuid(),
    "id" uuid not null,
    "version" integer not null,
    "party_id" uuid not null,
    "base_currency_code" text not null,
    "quote_currency_code" text not null,
    "name" text not null,
    "method" text not null
    ,"change_reason_code" text
    ,"change_commentary" text
    ,"modified_by" text
    ,"recorded_at" timestamp with time zone
    ,primary key ("row_id")
);

create index if not exists dq_fx_forward_blueprints_artefact_dataset_idx
on ores_dq_fx_forward_blueprints_artefact_tbl (dataset_id);

create index if not exists dq_fx_forward_blueprints_artefact_tenant_idx
on ores_dq_fx_forward_blueprints_artefact_tbl (tenant_id);

create index if not exists dq_fx_forward_blueprints_artefact_id_idx
on ores_dq_fx_forward_blueprints_artefact_tbl (id);
