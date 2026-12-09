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
-- Mark a generated schedule stale when the schedule it came from changes
-- =============================================================================
-- A generated schedule holds the dates the schedule engine computed from the
-- schedule a leg states. Nothing computes them when a trade is saved: a caller
-- asks for them, by batch. So a stated schedule can change after its dates were
-- generated, and the dates then answer a schedule that no longer exists.
--
-- These triggers say so on the row. When a stated schedule is written or
-- removed, the generated schedules that name it as their source are written
-- again with =is_stale= true. The dates stay, so a reader still has the last
-- answer, and the flag tells it that the answer is old. The next run of the
-- engine over the trade replaces the row and clears the flag.
--
-- The triggers fire once per statement and read the rows the statement
-- changed as a set, because a book of trades is saved in bulk and a trigger
-- per row would run one statement per schedule. The changed rows drive the
-- join, so the generated schedules are found by their key.
--
-- A write that leaves the schedule as it was still marks its dates stale. The
-- trigger does not compare the old rules with the new ones: a run that was not
-- needed costs less than a stale answer that reads as current.
--
-- A save of a new version closes the old row and inserts the new one, so both
-- triggers fire for one save. The second finds the row already stale and
-- writes nothing.
--
-- The function runs with the rights of its owner, because the writer of a
-- stated schedule need not hold the right to write a generated one. It reads
-- the tenant from the changed rows and not from the session, and joins on it,
-- so it marks rows of the tenant whose schedule changed and of no other.
--
-- The mark is stamped with a user who changed the schedule. When one statement
-- changes a schedule as several users, it names one of them.
--
-- A generated schedule of a trade that is no longer current is not marked. A
-- trade that is removed takes its stated schedules with it, and a row cannot
-- be written for a trade that does not exist.

-- compass:except(entity_writes/sql_writer) expires=2027-05-18 approver=marco reason=marks a generated schedule stale in the transaction that changes its stated schedule, so that no writer of a stated schedule can leave generated dates that read as current
create or replace function ores_trading_generated_schedules_mark_stale_fn()
returns trigger as $$
begin
    insert into ores_trading_generated_schedules_tbl (
        trade_id, owner_role, owner_number, generated_kind, tenant_id, version,
        source_schedule_role, source_sequence_number, horizon_first, horizon_last,
        calendar_codes, computed_at, is_stale, modified_by, performed_by,
        change_reason_code, change_commentary, valid_from, valid_to)
    select g.trade_id, g.owner_role, g.owner_number, g.generated_kind, g.tenant_id,
           g.version, g.source_schedule_role, g.source_sequence_number,
           g.horizon_first, g.horizon_last, g.calendar_codes, g.computed_at, true,
           c.modified_by, c.modified_by,
           'system.update', 'The stated schedule changed',
           clock_timestamp(), ores_utility_infinity_timestamp_fn()
    from (
        select s.tenant_id, s.trade_id, s.owner_role, s.owner_number,
               s.schedule_role, max(s.modified_by) as modified_by
        from changed_schedules s
        group by s.tenant_id, s.trade_id, s.owner_role, s.owner_number,
                 s.schedule_role
    ) c
    join ores_trading_generated_schedules_tbl g
      on g.tenant_id = c.tenant_id
     and g.trade_id = c.trade_id
     and g.owner_role = c.owner_role
     and g.owner_number = c.owner_number
     and g.source_schedule_role = c.schedule_role
    where g.valid_to = ores_utility_infinity_timestamp_fn()
      and not g.is_stale
      and exists (
          select 1 from ores_trading_trades_tbl t
          where t.tenant_id = g.tenant_id
            and t.id = g.trade_id
            and t.valid_to = ores_utility_infinity_timestamp_fn());
    return null;
end;
$$ language plpgsql security definer set search_path = public, pg_temp;

create or replace trigger ores_trading_instrument_schedules_stale_insert_trg
after insert on ores_trading_instrument_schedules_tbl
referencing new table as changed_schedules
for each statement execute function ores_trading_generated_schedules_mark_stale_fn();

create or replace trigger ores_trading_instrument_schedules_stale_update_trg
after update on ores_trading_instrument_schedules_tbl
referencing new table as changed_schedules
for each statement execute function ores_trading_generated_schedules_mark_stale_fn();

-- =============================================================================
-- Mark generated fixing dates stale when their leg changes
-- =============================================================================
-- The fixing dates of a floating leg come from its period dates and from the
-- leg itself: the index it names, the fixing days it states, whether it fixes
-- in arrears, and its fixing calendar. A stated schedule that stays the same
-- does not make them current when one of these changes.
--
-- These triggers mark the generated schedule of kind =fixing_dates= of a swap
-- leg stale when the leg is written or removed. They follow the triggers
-- above in every other respect: once per statement, driven by the changed
-- rows, with the rights of the owner, the tenant read from the changed rows,
-- and no comparison of the old leg with the new one.
--
-- A leg is removed by an update that closes its row, so the update trigger
-- covers a removal and no delete trigger is needed.
--
-- Any write to the leg marks its fixing dates stale, also one that changes a
-- term the fixing dates do not read, such as the notional. The cost is one run
-- of the engine that was not needed.
--
-- The period dates of the leg are not marked. They come from the stated
-- schedule alone, and the triggers above watch it.

-- compass:except(entity_writes/sql_writer) expires=2027-05-18 approver=marco reason=marks the generated fixing dates of a swap leg stale in the transaction that changes the leg, so that no writer of a leg can leave fixing dates that read as current
create or replace function ores_trading_generated_fixing_dates_mark_stale_fn()
returns trigger as $$
begin
    insert into ores_trading_generated_schedules_tbl (
        trade_id, owner_role, owner_number, generated_kind, tenant_id, version,
        source_schedule_role, source_sequence_number, horizon_first, horizon_last,
        calendar_codes, computed_at, is_stale, modified_by, performed_by,
        change_reason_code, change_commentary, valid_from, valid_to)
    select g.trade_id, g.owner_role, g.owner_number, g.generated_kind, g.tenant_id,
           g.version, g.source_schedule_role, g.source_sequence_number,
           g.horizon_first, g.horizon_last, g.calendar_codes, g.computed_at, true,
           c.modified_by, c.modified_by,
           'system.update', 'The leg changed',
           clock_timestamp(), ores_utility_infinity_timestamp_fn()
    from (
        select l.tenant_id, l.trade_id, l.leg_number,
               max(l.modified_by) as modified_by
        from changed_legs l
        group by l.tenant_id, l.trade_id, l.leg_number
    ) c
    join ores_trading_generated_schedules_tbl g
      on g.tenant_id = c.tenant_id
     and g.trade_id = c.trade_id
     and g.owner_role = 'swap'
     and g.owner_number = c.leg_number
     and g.generated_kind = 'fixing_dates'
    where g.valid_to = ores_utility_infinity_timestamp_fn()
      and not g.is_stale
      and exists (
          select 1 from ores_trading_trades_tbl t
          where t.tenant_id = g.tenant_id
            and t.id = g.trade_id
            and t.valid_to = ores_utility_infinity_timestamp_fn());
    return null;
end;
$$ language plpgsql security definer set search_path = public, pg_temp;

create or replace trigger ores_trading_swap_legs_stale_insert_trg
after insert on ores_trading_swap_legs_tbl
referencing new table as changed_legs
for each statement execute function ores_trading_generated_fixing_dates_mark_stale_fn();

create or replace trigger ores_trading_swap_legs_stale_update_trg
after update on ores_trading_swap_legs_tbl
referencing new table as changed_legs
for each statement execute function ores_trading_generated_fixing_dates_mark_stale_fn();

