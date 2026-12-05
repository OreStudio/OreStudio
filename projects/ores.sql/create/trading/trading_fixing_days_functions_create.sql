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

-- =============================================================================
-- The days a set of swaps fix on, and whether the store holds each one
-- =============================================================================

-- A floating leg names the item it fixes on by an oresmd address, and states a
-- fixing schedule that says which days it fixes. The address and the days are
-- in different tables and nothing joined them, so no caller could list the days
-- a party's trades require or tell which of them no series holds.
--
-- The schedule's date arm states its days as rows and those are returned. The
-- rule arm states a tenor a calendar expands, and nothing expands it yet, so a
-- schedule in that arm yields one row with no date, and =has_fixing= is null
-- rather than false: a day that was never worked out is not a day the store
-- failed to hold, and a caller counting missing days must not count it.
--
-- A day is covered when the series the address names holds a fixing for it. The
-- series is found by plain equality on the address, because an address is the
-- identity of the series that answers it, and the fixing by the series and the
-- day.
--
-- The series is not required to be the trade's own. A party's trade names a
-- market fixing, and the market is the platform's: on a provisioned tenant the
-- trade's parties own no fixing series at all, and the addresses they name are
-- answered by the system tenant's, so a join on the trade's tenant and party
-- finds nothing. Row-level security decides which series the session can see;
-- the function adds no tenant or party filter of its own.
--
-- Two parties of one tenant may each hold a series under the same address, so
-- one day could be answered twice, once held and once missing. The function
-- therefore answers once per day: the day is covered when any series the caller
-- can see holds it, and the series it names is the installation's when there is
-- one and the party's own otherwise, because that is where a new fixing is
-- written.
--
-- This reads the swap legs. The other families that state a fixing schedule --
-- a bond's floating leg, a cap or a floor -- hold their legs in their own
-- tables and are not read yet.
create or replace function ores_trading_swap_fixing_days_fn(
    p_tenant_id uuid,
    p_trade_ids uuid[],
    p_as_of     timestamptz default null
)
returns table (
    trade_id      uuid,
    leg_number    integer,
    oresmd_uri    text,
    schedule_kind text,
    fixing_date   date,
    series_id     uuid,
    has_fixing    boolean
) as $$
begin
    return query
    select l.trade_id,
           l.leg_number,
           l.floating_index_code,
           sc.schedule_kind,
           d.schedule_date,
           (array_agg(s.id
                      order by (s.tenant_id = ores_utility_system_tenant_id_fn()) desc,
                               s.valid_from desc,
                               s.id))[1],
           case when d.schedule_date is null then null
                else bool_or(f.series_id is not null)
           end
    from ores_trading_swap_legs_tbl l
    join ores_trading_instrument_schedules_tbl sc
      on sc.tenant_id = l.tenant_id
     and sc.trade_id = l.trade_id
     and sc.owner_role = 'swap'
     and sc.owner_number = l.leg_number
     and sc.schedule_role = 'fixing_schedule'
     and (case when p_as_of is null
               then sc.valid_to = ores_utility_infinity_timestamp_fn()
               else sc.valid_from <= p_as_of and sc.valid_to > p_as_of end)
    left join ores_trading_instrument_schedule_dates_tbl d
      on d.tenant_id = l.tenant_id
     and d.trade_id = l.trade_id
     and d.owner_role = 'swap'
     and d.owner_number = l.leg_number
     and d.schedule_role = 'fixing_schedule'
     and d.schedule_sequence_number = sc.sequence_number
     and (case when p_as_of is null
               then d.valid_to = ores_utility_infinity_timestamp_fn()
               else d.valid_from <= p_as_of and d.valid_to > p_as_of end)
    left join ores_marketdata_market_series_tbl s
      on s.oresmd_uri = l.floating_index_code
     and (case when p_as_of is null
               then s.valid_to = ores_utility_infinity_timestamp_fn()
               else s.valid_from <= p_as_of and s.valid_to > p_as_of end)
    left join ores_marketdata_market_fixings_tbl f
      on f.tenant_id = s.tenant_id
     and f.party_id = s.party_id
     and f.series_id = s.id
     and f.fixing_date = d.schedule_date
     and (case when p_as_of is null
               then f.valid_to = ores_utility_infinity_timestamp_fn()
               else f.valid_from <= p_as_of and f.valid_to > p_as_of end)
    where l.tenant_id = p_tenant_id
      and l.trade_id = any(p_trade_ids)
      and l.floating_index_code is not null
      and (case when p_as_of is null
                then l.valid_to = ores_utility_infinity_timestamp_fn()
                else l.valid_from <= p_as_of and l.valid_to > p_as_of end)
    group by l.trade_id, l.leg_number, l.floating_index_code,
             sc.schedule_kind, d.schedule_date
    order by l.trade_id, l.leg_number, d.schedule_date;
end;
$$ language plpgsql stable;
