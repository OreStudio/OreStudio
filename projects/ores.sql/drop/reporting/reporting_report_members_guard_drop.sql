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

-- Drop the triggers before the functions they call, then the functions.
drop trigger if exists ores_reporting_report_definitions_member_retire_trg
    on "ores_reporting_report_definitions_tbl";
drop trigger if exists ores_reporting_report_members_validate_trg
    on "ores_reporting_report_members_tbl";
drop function if exists ores_reporting_guard_retired_member_fn();
drop function if exists ores_reporting_validate_report_member_fn();
drop function if exists ores_reporting_report_type_of_definition_fn(uuid, uuid);
