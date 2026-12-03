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
 * Move a dataset's horizon to a release date.
 *
 * A dataset that carries a cached history states the last day it holds in its
 * as-of date. Moving that date forward is the one step a release takes on the
 * cache: it records the new horizon and answers the band between the old one
 * and the new, which is the range a fetch has to ask for.
 *
 * It only ever moves forward. Asking for the date it already holds, or an
 * earlier one, writes nothing and answers that it moved nothing, so running the
 * step twice for one release is the same as running it once.
 */

-- compass:except(entity_writes/sql_writer) expires=2027-12-03 approver=marco reason=a DQ function that records the cache horizon on the dataset, written in SQL like its siblings
create or replace function ores_dq_move_horizon_fn(
    p_dataset_code text,
    p_to_date date
) returns table (
    previous_horizon date,
    new_horizon date,
    band_start date,
    band_end date,
    band_days integer,
    moved boolean
) as $$
declare
    v_as_of_date timestamp with time zone;
begin
    select d.as_of_date into v_as_of_date
    from ores_dq_datasets_tbl d
    where d.code = p_dataset_code
      and d.tenant_id = ores_utility_system_tenant_id_fn()
      and d.valid_to = ores_utility_infinity_timestamp_fn();

    if not found then
        raise exception 'Dataset not found: %', p_dataset_code using errcode = 'P0001';
    end if;

    if p_to_date <= v_as_of_date::date then
        return query select v_as_of_date::date, v_as_of_date::date, null::date, null::date,
                            0, false;
        return;
    end if;

    update ores_dq_datasets_tbl d
    set as_of_date = p_to_date::timestamp with time zone,
        change_reason_code = 'system.update',
        change_commentary = 'Moved the cache horizon from ' || v_as_of_date::date
            || ' to ' || p_to_date
    where d.code = p_dataset_code
      and d.tenant_id = ores_utility_system_tenant_id_fn()
      and d.valid_to = ores_utility_infinity_timestamp_fn();

    return query select v_as_of_date::date,
                        p_to_date,
                        (v_as_of_date::date + 1)::date,
                        p_to_date,
                        (p_to_date - v_as_of_date::date),
                        true;
end;
$$ language plpgsql security definer set search_path = public, pg_temp;
