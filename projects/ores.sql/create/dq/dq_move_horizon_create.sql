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
 * A dataset states in its as-of date the last day its values reach. The cache
 * seed sets that date, and moving it forward is the one step a release takes on
 * the cache: it records the new date and answers the band between the old one
 * and the new, which is the range a fetch has to ask for.
 *
 * It only ever moves forward. Asking for the date it already holds, or an
 * earlier one, writes nothing and answers that it moved nothing, so running the
 * step twice for one release is the same as running it once.
 *
 * It refuses a date after today, because a horizon a fetch cannot reach would
 * stop every fetch: the gap it describes has not happened yet.
 */

-- compass:except(entity_writes/sql_writer) expires=2027-05-18 approver=marco reason=a DQ function states the cache horizon by inserting a dataset version, which no generated writer offers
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
    v_row jsonb;
    v_previous date;
begin
    -- Taken for update, so two releases racing on one dataset move the horizon
    -- once and the second answers that it moved nothing, rather than both
    -- reading the same date and writing two versions of it.
    select to_jsonb(d) into v_row
    from ores_dq_datasets_tbl d
    where d.code = p_dataset_code
      and d.tenant_id = ores_utility_system_tenant_id_fn()
      and d.valid_to = ores_utility_infinity_timestamp_fn()
    for update;

    if v_row is null then
        raise exception 'Dataset not found: %', p_dataset_code using errcode = 'P0001';
    end if;

    v_previous := (v_row ->> 'as_of_date')::timestamp with time zone::date;

    if p_to_date > current_date then
        raise exception 'Horizon % is ahead of today (%): a fetch cannot reach a day that has not happened.',
            p_to_date, current_date using errcode = 'P0001';
    end if;

    if p_to_date <= v_previous then
        return query select v_previous, v_previous, null::date, null::date, 0, false;
        return;
    end if;

    -- A new version, never a rewrite. The table is bitemporal and its insert
    -- trigger numbers the version, stamps the actor and closes the row it
    -- replaces, so writing the row in place would leave the previous version
    -- claiming a horizon it never held and skip the change-reason validation.
    -- The version the copy carries is what the trigger compares against, so a
    -- row that moved on since this read is refused there rather than here.
    v_row := v_row || jsonb_build_object(
        'as_of_date', to_jsonb(p_to_date::timestamp with time zone),
        'change_reason_code', 'system.update',
        'change_commentary', 'Moved the cache horizon from ' || v_previous
            || ' to ' || p_to_date);

    insert into ores_dq_datasets_tbl
    select (jsonb_populate_record(null::ores_dq_datasets_tbl, v_row)).*;

    return query select v_previous, p_to_date, v_previous + 1, p_to_date,
                        p_to_date - v_previous, true;
end;
$$ language plpgsql security definer set search_path = public, pg_temp;
