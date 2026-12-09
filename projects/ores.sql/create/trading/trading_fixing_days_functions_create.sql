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
-- A leg takes its days from one of two places, and =schedule_kind= says which:
--
-- - =dates=: the leg states a fixing schedule in the date arm. Its days are
--   rows and those are returned.
-- - =generated=: the leg states no fixing schedule, and the schedule engine
--   derived its days from its period dates. The days are the generated dates
--   of kind =fixing_dates=.
--
-- A leg whose days are not worked out yields one row with no date, and
-- =has_fixing= is null rather than false: a day that was never worked out is
-- not a day the store failed to hold, and a caller counting missing days must
-- not count it. =schedule_kind= says why there is no day:
--
-- - =rules=: the leg states a fixing schedule as a tenor a calendar expands,
--   and nothing expands it yet.
-- - =not_generated=: the leg states no fixing schedule and the engine has not
--   derived its days. Generating the schedules of the trade fills them.
-- - =stale=: the engine derived the days, and the trade changed after. The
--   stored days may be wrong, so none is returned. Generating again fills them.
--
-- A generated schedule and its dates are read by the same key and the same
-- time. That is sound because the engine writes both in one transaction.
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
-- finds nothing. Row-level security decides which fixings the session reads: a
-- fixing of the installation only where a party the session sees subscribes to
-- the provider of its series. The function adds no tenant or party filter of its
-- own.
--
-- Two parties of one tenant may each hold a series under the same address, so
-- one day could be answered twice, once held and once missing. The function
-- therefore answers once per day: the day is covered when any fixing the caller
-- reads holds it, and the series it names is one whose fixings the session reads
-- before one whose it does not, then the installation's before the party's own.
--
-- A day with no fixing states its reason: not_subscribed when the installation
-- holds a series of the address and no party the session sees subscribes to a
-- source of it, and before_subscription when every subscribed source refuses
-- the values from before the subscription started and the day is one of them.
-- The party subscribes, or states the day itself.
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
    has_fixing    boolean,
    reason        text
) as $$
begin
    return query
    with legs as (
        select l.tenant_id, l.trade_id, l.leg_number, l.floating_index_code
        from ores_trading_swap_legs_tbl l
        where l.tenant_id = p_tenant_id
          and l.trade_id = any(p_trade_ids)
          and l.floating_index_code is not null
          and (case when p_as_of is null
                    then l.valid_to = ores_utility_infinity_timestamp_fn()
                    else l.valid_from <= p_as_of and l.valid_to > p_as_of end)
    ),
    stated as (
        select l.tenant_id, l.trade_id, l.leg_number, l.floating_index_code,
               sc.schedule_kind, sc.sequence_number
        from legs l
        join ores_trading_instrument_schedules_tbl sc
          on sc.tenant_id = l.tenant_id
         and sc.trade_id = l.trade_id
         and sc.owner_role = 'swap'
         and sc.owner_number = l.leg_number
         and sc.schedule_role = 'fixing_schedule'
         and (case when p_as_of is null
                   then sc.valid_to = ores_utility_infinity_timestamp_fn()
                   else sc.valid_from <= p_as_of and sc.valid_to > p_as_of end)
    ),
    days as (
        select st.trade_id, st.leg_number, st.floating_index_code,
               st.schedule_kind, d.schedule_date
        from stated st
        left join ores_trading_instrument_schedule_dates_tbl d
          on d.tenant_id = st.tenant_id
         and d.trade_id = st.trade_id
         and d.owner_role = 'swap'
         and d.owner_number = st.leg_number
         and d.schedule_role = 'fixing_schedule'
         and d.schedule_sequence_number = st.sequence_number
         and (case when p_as_of is null
                   then d.valid_to = ores_utility_infinity_timestamp_fn()
                   else d.valid_from <= p_as_of and d.valid_to > p_as_of end)
        union all
        select l.trade_id, l.leg_number, l.floating_index_code,
               case when g.trade_id is null then 'not_generated'
                    when g.is_stale then 'stale'
                    else 'generated'
               end,
               gd.schedule_date
        from legs l
        left join ores_trading_generated_schedules_tbl g
          on g.tenant_id = l.tenant_id
         and g.trade_id = l.trade_id
         and g.owner_role = 'swap'
         and g.owner_number = l.leg_number
         and g.generated_kind = 'fixing_dates'
         and (case when p_as_of is null
                   then g.valid_to = ores_utility_infinity_timestamp_fn()
                   else g.valid_from <= p_as_of and g.valid_to > p_as_of end)
        left join ores_trading_generated_schedule_dates_tbl gd
          on not g.is_stale
         and gd.tenant_id = g.tenant_id
         and gd.trade_id = g.trade_id
         and gd.owner_role = g.owner_role
         and gd.owner_number = g.owner_number
         and gd.generated_kind = g.generated_kind
         and (case when p_as_of is null
                   then gd.valid_to = ores_utility_infinity_timestamp_fn()
                   else gd.valid_from <= p_as_of and gd.valid_to > p_as_of end)
        where not exists (
            select 1 from stated st
            where st.trade_id = l.trade_id and st.leg_number = l.leg_number)
    )
    select d.trade_id,
           d.leg_number,
           d.floating_index_code,
           d.schedule_kind,
           d.schedule_date,
           (array_agg(s.id
                      order by (s.tenant_id = ores_iam_current_tenant_id_fn()
                                or s.provider_code = any(subscribed.providers)) desc,
                               (s.tenant_id = ores_utility_system_tenant_id_fn()) desc,
                               s.valid_from desc,
                               s.id))[1],
           case when d.schedule_date is null then null
                else bool_or(f.series_id is not null)
           end,
           case when d.schedule_date is not null and not bool_or(f.series_id is not null)
                then ores_marketdata_fixing_unread_reason_fn(d.floating_index_code, d.schedule_date)
           end
    from days d
    cross join (select ores_marketdata_subscribed_providers_fn() as providers) subscribed
    left join ores_marketdata_market_series_tbl s
      on s.oresmd_uri = d.floating_index_code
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
    group by d.trade_id, d.leg_number, d.floating_index_code,
             d.schedule_kind, d.schedule_date, subscribed.providers
    order by d.trade_id, d.leg_number, d.schedule_date;
end;
$$ language plpgsql stable;
