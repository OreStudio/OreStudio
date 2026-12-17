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
 * Service Grants
 *
 * The catalogue prefixes a service's database role may reach, from the three
 * grant sections of the registry entry. The kind says which section named the
 * prefix: DML, select on a table, or execute on a function. The comment carries
 * the registry's reason for the grant, when it states one.
 */
create table if not exists ores_telemetry_service_grants_tbl (
    "service_name"  text not null,
    "grant_kind"    text not null,
    "prefix"        text not null,
    "comment"       text not null default '',
    primary key (service_name, grant_kind, prefix),
    constraint service_grants_kind_chk
        check (grant_kind in ('dml', 'select', 'execute')),
    constraint service_grants_service_fk
        foreign key (service_name)
        references ores_telemetry_services_tbl (service_name)
        on delete cascade
);
