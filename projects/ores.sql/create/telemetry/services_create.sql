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
 * Services
 *
 * The catalogue of the fleet's processes, from the service registry
 * (projects/modeling/service_registry.org). Every registry entry is here,
 * enabled or not: a disabled entry is a process the installation describes but
 * does not run, and the service page can say so.
 *
 * The display name is the name a person reads, the description is the short
 * label, and the summary is the sentence that says what the service does. The
 * runtime and entry point name how the process starts, and are empty for a
 * compiled service. The service account is the IAM account the process signs in
 * as, null for a process that signs in as no account of its own; it is a soft
 * reference to ores_iam_accounts_tbl(username), which is seeded separately, so
 * there is no foreign key.
 *
 * Installation-level, like the heartbeat samples: no tenant owns a service.
 */
create table if not exists ores_telemetry_services_tbl (
    "service_name"     text not null,
    "display_name"     text not null default '',
    "description"      text not null default '',
    "summary"          text not null default '',
    "email"            text not null default '',
    "replicas"         integer not null,
    "enabled"          boolean not null default true,
    "runtime"          text not null default '',
    "entry_point"      text not null default '',
    "service_account"  text null,
    "vault_consumer"   text null,
    "password_secret"  text null,
    primary key (service_name),
    constraint services_replicas_chk check (replicas > 0)
);

-- The account is a soft reference; the page resolves it by username, so the
-- lookup needs an index.
create index if not exists ores_telemetry_services_account_idx
    on ores_telemetry_services_tbl (service_account);
