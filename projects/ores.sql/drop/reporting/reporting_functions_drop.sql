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

drop function if exists ores_reporting_initial_definition_state_fn();
drop function if exists ores_reporting_active_definition_state_fn();
drop function if exists ores_reporting_suspended_definition_state_fn();
drop function if exists ores_reporting_in_flight_instance_fn(uuid, uuid);
drop function if exists ores_reporting_compare_run_inputs_fn(uuid, uuid, uuid);
drop function if exists ores_reporting_compare_runs_fn(uuid, uuid, uuid, text, double precision, boolean);
drop function if exists ores_reporting_compare_run_keys_fn(uuid, uuid, uuid);
drop function if exists ores_reporting_resolve_book_ids_for_config_fn(uuid, uuid, uuid);
drop function if exists ores_reporting_config_refuses_book_fn(uuid, uuid, uuid);
drop function if exists ores_reporting_definition_scope_names_other_type_fn(uuid, uuid, text);
drop function if exists ores_reporting_config_scope_names_other_type_fn(uuid, uuid, text);
drop function if exists ores_reporting_definition_regulatory_type_fn(uuid, uuid);
drop function if exists ores_reporting_definition_exists_fn(uuid, uuid);
drop function if exists ores_reporting_book_regulatory_type_fn(uuid, uuid);
drop function if exists ores_reporting_book_valuation_route_fn(uuid, uuid);
drop function if exists ores_reporting_definition_scope_has_sandbox_fn(uuid, uuid);
drop function if exists ores_reporting_definition_is_official_fn(uuid, uuid);
drop function if exists ores_reporting_config_scope_has_sandbox_fn(uuid, uuid);
drop function if exists ores_reporting_portfolio_is_sandbox_fn(uuid, uuid);
drop function if exists ores_reporting_book_is_virtual_fn(uuid, uuid);
drop function if exists ores_reporting_config_is_official_fn(uuid, uuid);
