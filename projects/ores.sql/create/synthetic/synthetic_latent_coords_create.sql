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
/**
 * AUTO-GENERATED FILE - DO NOT EDIT MANUALLY
 * Template: sql_schema_domain_entity_create.mustache
 * To modify, update the template and regenerate.
 *
 * Latent Coordinate Table
 *
 * A latent value row stores the point of its object as a small number, not as the
 * label. This table says which label each number means within one object, such as
 * 1M 25P or 3M ATM of a surface, or a pillar of a curve. The numbers of an
 * object start at 1 and stay, because a value row refers to them; a new expiry or
 * pillar adds a number rather than changing one. The writer holds the numbers of
 * each object in memory, loaded from this table when the service starts, and adds
 * a row in the transaction of the round that first states a label.
 *
 * The table belongs to no tenant and no party and carries no row-level security,
 * as the latent time series do. It is not a time series: a row, once written,
 * keeps its meaning, so the housekeeping sweep does not bound it.
 */

create table if not exists "ores_synthetic_latent_coords_tbl" (
    "object_id" uuid not null,
    "coord" smallint not null,
    "label" text not null,
    primary key (object_id, coord),
    check ("object_id" <> ores_utility_nil_uuid_fn())
);



create unique index if not exists synthetic_latent_coords_object_label_idx
on "ores_synthetic_latent_coords_tbl" (object_id, label);

create or replace function ores_synthetic_latent_coords_insert_fn()
returns trigger as $$
declare
begin


    return NEW;
end;
$$ language plpgsql security definer set search_path = public, pg_temp;

create or replace trigger ores_synthetic_latent_coords_insert_trg
before insert on "ores_synthetic_latent_coords_tbl"
for each row execute function ores_synthetic_latent_coords_insert_fn();

