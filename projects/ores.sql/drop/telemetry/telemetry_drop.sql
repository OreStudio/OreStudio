/* -*- sql-product: postgres; tab-width: 4; indent-tabs-mode: nil -*-
 *
 * Copyright (C) 2025 Marco Craveiro <marco.craveiro@gmail.com>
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

-- Stats functions depend on logs
\ir ./telemetry_stats_functions_drop.sql
\ir ./telemetry_logs_drop.sql
\ir ./nats_server_samples_drop.sql
\ir ./nats_stream_samples_drop.sql
\ir ./service_roster_functions_drop.sql
\ir ./service_secret_refs_drop.sql
\ir ./service_db_access_drop.sql
\ir ./service_grants_drop.sql
\ir ./service_dependencies_drop.sql
\ir ./services_drop.sql
\ir ./service_samples_drop.sql
