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
 * Service Dependencies
 *
 * Which registry services a service starts after, one row per pair. Both sides
 * are catalogue entries, so a dependency on a service the registry does not
 * describe cannot be stored.
 */
create table if not exists ores_telemetry_service_dependencies_tbl (
    "service_name"              text not null,
    "depends_on_service_name"   text not null,
    primary key (service_name, depends_on_service_name),
    constraint service_dependencies_self_chk
        check (service_name <> depends_on_service_name),
    constraint service_dependencies_service_fk
        foreign key (service_name)
        references ores_telemetry_services_tbl (service_name)
        on delete cascade,
    constraint service_dependencies_target_fk
        foreign key (depends_on_service_name)
        references ores_telemetry_services_tbl (service_name)
        on delete cascade
);
