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
 * Service Secret References
 *
 * The named secrets a service reads, never their values. A publisher key is one
 * a unit proves itself with at the vault; a placed secret is one the deployment
 * stores for the unit's account. The name is what the registry states, and the
 * deployment resolves it.
 */
create table if not exists ores_telemetry_service_secret_refs_tbl (
    "service_name"  text not null,
    "ref_kind"      text not null,
    "name"          text not null,
    primary key (service_name, ref_kind, name),
    constraint service_secret_refs_kind_chk
        check (ref_kind in ('publisher_key', 'placed_secret')),
    constraint service_secret_refs_service_fk
        foreign key (service_name)
        references ores_telemetry_services_tbl (service_name)
        on delete cascade
);
