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
-- Tenant-aware change reason validation.
-- Change reasons are DQ governance data owned by the system tenant,
-- so we validate against system tenant's change reasons.
--
-- SECURITY DEFINER: called from INSERT/UPDATE triggers in every service component.
-- The triggering session user must not need SELECT on ores_dq_change_reasons_tbl.
-- Running as the DDL owner satisfies the read.
create or replace function ores_dq_validate_change_reason_fn(
    p_tenant_id uuid,
    p_change_reason_code text
) returns text as $$
begin
    if p_change_reason_code is null or p_change_reason_code = '' then
        return 'system.new_record';
    end if;

    if not exists (select 1 from ores_dq_change_reasons_tbl limit 1) then
        return p_change_reason_code;
    end if;

    -- Validate against system tenant's change reasons (shared governance data)
    if not exists (
        select 1 from ores_dq_change_reasons_tbl
        where code = p_change_reason_code
        and tenant_id = ores_utility_system_tenant_id_fn()
        and valid_to = ores_utility_infinity_timestamp_fn()
    ) then
        raise exception 'Invalid change_reason_code: %. Reason must exist in ores_dq_change_reasons_tbl.',
            p_change_reason_code
            using errcode = '23503';
    end if;

    return p_change_reason_code;
end;
$$ language plpgsql
    stable
    security definer
    set search_path = public, pg_temp;

-- Whether a change reason of a category applies to a new record ('create') or to a
-- deletion ('delete'). An act that states its own reason rule asks here before it
-- writes, as the system tenant's governance data says.
--
-- SECURITY DEFINER for the reason ores_dq_validate_change_reason_fn gives: a service
-- asks without holding SELECT on ores_dq_change_reasons_tbl.
create or replace function ores_dq_change_reason_applies_fn(
    p_change_reason_code text,
    p_category_code text,
    p_use text
) returns boolean as $$
    select coalesce((
        select case p_use
                   when 'create' then applies_to_new
                   when 'delete' then applies_to_delete
                   else false
               end
          from ores_dq_change_reasons_tbl
         where code = p_change_reason_code
           and category_code = p_category_code
           and tenant_id = ores_utility_system_tenant_id_fn()
           and valid_to = ores_utility_infinity_timestamp_fn()
         limit 1), false);
$$ language sql
    stable
    security definer
    set search_path = public, pg_temp;
