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
 * Whether a column names a platform calendar.
 *
 * A convention, trade or instrument names its calendars by platform code, the
 * code of a row of ores_refdata_calendars_tbl; ORE's names appear only in the
 * ORE documents the projections write. An insert trigger asks these functions
 * rather than the table, because a calendar column holds a code, or for a
 * calendar joined from several, an expression of codes.
 *
 * NullCalendar is a platform code with no row: the platform reserves it for
 * the calendar that never closes, as the business-day request answers it.
 *
 * The tenant comes from the session: a calendar of the session's tenant, or a
 * calendar of the system tenant, which every tenant reads.
 */
create or replace function ores_refdata_calendar_code_exists_fn(p_code text)
returns boolean as $$
    select p_code = 'NullCalendar' or exists (
        select 1
        from ores_refdata_calendars_tbl c
        where c.code = p_code
          and c.valid_to = ores_utility_infinity_timestamp_fn()
          and (c.tenant_id = ores_iam_current_tenant_id_fn()
               or c.tenant_id = ores_utility_system_tenant_id_fn())
    );
$$ language sql stable;

/**
 * Whether every member of a calendar expression is a platform calendar.
 *
 * An expression is one code, or several joined by commas for the calendar
 * whose business days are those of every member; white space around a member
 * is not part of it. An empty member refuses the expression.
 */
create or replace function ores_refdata_calendar_expression_valid_fn(p_expression text)
returns boolean as $$
    select coalesce(bool_and(
               btrim(m) <> '' and ores_refdata_calendar_code_exists_fn(btrim(m))), false)
    from unnest(string_to_array(p_expression, ',')) as m;
$$ language sql stable;
