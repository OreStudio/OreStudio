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
 * Service Database Access
 *
 * The database-facing half of a registry entry, for the services that hold a
 * database of their own. A service with no row here opens no pool; the official
 * rates adapter is one, and it still holds an IAM account.
 *
 * The psql variable names the role in the generated SQL, the environment key
 * names the variable the process reads its password from, and the IAM role is
 * the role the account holds.
 */
create table if not exists ores_telemetry_service_db_access_tbl (
    "service_name"  text not null,
    "psql_var"      text not null,
    "env_key"       text not null,
    "iam_role"      text not null,
    "account_var"   text null,
    primary key (service_name),
    constraint service_db_access_service_fk
        foreign key (service_name)
        references ores_telemetry_services_tbl (service_name)
        on delete cascade
);
