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
 * The days a trade fixes on, and whether the store holds each one.
 *
 * A floating leg names its item by an oresmd address and states a fixing
 * schedule that says which days it fixes. Those are two tables, and the
 * function under test is the join: the address finds the series, the series and
 * the day find the fixing, and a day with no fixing is the one a party's
 * operations must fill.
 *
 * The last two cases cover the arm that cannot be listed yet: a schedule stated
 * as a rule block yields one row with no date and its kind, so a caller reads it
 * as unexpanded rather than as a trade with no days.
 *
 * Run with: pg_prove -d <database> test/trading_fixing_days_test.sql
 */

begin;

select plan(6);

select set_config('app.current_tenant_id', ores_utility_system_tenant_id_fn()::text, true);

create temp table t_ctx on commit drop as
select (select id from ores_refdata_parties_tbl
        where tenant_id = ores_utility_system_tenant_id_fn() and short_code = 'system_party'
          and valid_to = ores_utility_infinity_timestamp_fn()) as party_id,
       (select id from ores_marketdata_market_series_tbl
        where oresmd_uri = 'oresmd://ir/USD?type=fixing&index=ibor&name=SOFR&tenor=1M'
          and valid_to = ores_utility_infinity_timestamp_fn() limit 1) as series_id;

select set_config('app.current_party_id', (select party_id from t_ctx)::text, true);
select set_config('app.visible_party_ids', '{' || (select party_id from t_ctx)::text || '}', true);

create or replace function pg_temp.book_trade(p_trade uuid, p_activity uuid,
    p_index text)
returns void as $$
    insert into ores_trading_trades_tbl (id, tenant_id, party_id, trade_type,
        counterparty_scope, booking_nature, entry_channel, origin,
        external_version, modified_by, performed_by, change_reason_code, change_commentary)
    select p_trade, ores_utility_system_tenant_id_fn(), party_id, 'Swap',
        'intra_entity', 'actual', 'manual', 'api', 0,
        current_user, current_user, 'system.new_record', 'Fixing days pgTAP fixture'
    from t_ctx;

    insert into ores_trading_trade_activities_tbl (id, tenant_id, party_id,
        activity_type_code, actor, occurred_at, comment,
        modified_by, performed_by, change_reason_code, change_commentary)
    select p_activity, ores_utility_system_tenant_id_fn(), party_id,
        'new_booking', current_user, now(), 'booked by test',
        current_user, current_user, 'system.new_record', 'Fixing days pgTAP fixture'
    from t_ctx;

    insert into ores_trading_swap_legs_tbl (trade_id, tenant_id, version, party_id,
        trade_activity_id, leg_number, leg_type_code, currency, floating_index_code,
        modified_by, performed_by, change_reason_code, change_commentary)
    select p_trade, ores_utility_system_tenant_id_fn(), 0, party_id,
        p_activity, 1, 'Floating', 'USD', p_index,
        current_user, current_user, 'system.new_record', 'Fixing days pgTAP fixture'
    from t_ctx;
$$ language sql;

-- The trade whose days are stated as a list, and the trade whose days are
-- stated as a tenor a calendar would expand.
select pg_temp.book_trade('00000000-0000-0000-0000-0000000f1001',
    '00000000-0000-0000-0000-0000000f2001',
    'oresmd://ir/USD?type=fixing&index=ibor&name=SOFR&tenor=1M');
select pg_temp.book_trade('00000000-0000-0000-0000-0000000f1002',
    '00000000-0000-0000-0000-0000000f2002',
    'oresmd://ir/USD?type=fixing&index=ibor&name=SOFR&tenor=1M');

insert into ores_trading_instrument_schedules_tbl (trade_id, owner_role,
    owner_number, schedule_role, sequence_number, tenant_id, version,
    trade_activity_id, schedule_kind, modified_by, performed_by,
    change_reason_code, change_commentary)
values
    ('00000000-0000-0000-0000-0000000f1001', 'swap', 1, 'fixing_schedule', 1,
     ores_utility_system_tenant_id_fn(), 0,
     '00000000-0000-0000-0000-0000000f2001', 'dates',
     current_user, current_user, 'system.new_record', 'Fixing days pgTAP fixture'),
    ('00000000-0000-0000-0000-0000000f1002', 'swap', 1, 'fixing_schedule', 1,
     ores_utility_system_tenant_id_fn(), 0,
     '00000000-0000-0000-0000-0000000f2002', 'rules',
     current_user, current_user, 'system.new_record', 'Fixing days pgTAP fixture');

insert into ores_trading_instrument_schedule_dates_tbl (trade_id, owner_role,
    owner_number, schedule_role, schedule_sequence_number, sequence_number,
    tenant_id, version, trade_activity_id, schedule_date, modified_by,
    performed_by, change_reason_code, change_commentary)
values
    ('00000000-0000-0000-0000-0000000f1001', 'swap', 1, 'fixing_schedule', 1, 1,
     ores_utility_system_tenant_id_fn(), 0,
     '00000000-0000-0000-0000-0000000f2001', date '2031-01-05',
     current_user, current_user, 'system.new_record', 'Fixing days pgTAP fixture'),
    ('00000000-0000-0000-0000-0000000f1001', 'swap', 1, 'fixing_schedule', 1, 2,
     ores_utility_system_tenant_id_fn(), 0,
     '00000000-0000-0000-0000-0000000f2001', date '2031-02-05',
     current_user, current_user, 'system.new_record', 'Fixing days pgTAP fixture'),
    ('00000000-0000-0000-0000-0000000f1001', 'swap', 1, 'fixing_schedule', 1, 3,
     ores_utility_system_tenant_id_fn(), 0,
     '00000000-0000-0000-0000-0000000f2001', date '2031-03-05',
     current_user, current_user, 'system.new_record', 'Fixing days pgTAP fixture');

-- Two of the three days are held, the third is the hole a party must fill.
insert into ores_marketdata_market_fixings_tbl (id, tenant_id, party_id,
    series_id, fixing_date, value, source)
select gen_random_uuid(), ores_utility_system_tenant_id_fn(),
    (select party_id from ores_marketdata_market_series_tbl where id = t_ctx.series_id),
    series_id, d, 0.0425, 'ecb'
from t_ctx,
     (values (date '2031-01-05'), (date '2031-02-05')) as v(d);

select is(
    (select count(*)::int
       from ores_trading_fixing_days_fn(ores_utility_system_tenant_id_fn(),
            array['00000000-0000-0000-0000-0000000f1001']::uuid[])),
    3,
    'every day the trade states is listed');

select is(
    (select count(*)::int
       from ores_trading_fixing_days_fn(ores_utility_system_tenant_id_fn(),
            array['00000000-0000-0000-0000-0000000f1001']::uuid[])
      where has_fixing),
    2,
    'the days the series holds are marked held');

select is(
    (select fixing_date
       from ores_trading_fixing_days_fn(ores_utility_system_tenant_id_fn(),
            array['00000000-0000-0000-0000-0000000f1001']::uuid[])
      where not has_fixing),
    date '2031-03-05',
    'the day no series holds is named, which is the hole to fill');

select is(
    (select count(*)::int
       from ores_trading_fixing_days_fn(ores_utility_system_tenant_id_fn(),
            array['00000000-0000-0000-0000-0000000f1002']::uuid[])),
    1,
    'a schedule stated as a rule block yields one row, not none');

select is(
    (select schedule_kind
       from ores_trading_fixing_days_fn(ores_utility_system_tenant_id_fn(),
            array['00000000-0000-0000-0000-0000000f1002']::uuid[])
      where fixing_date is null),
    'rules',
    'the row says the schedule is unexpanded, so a caller is not misled');

-- A party of its own, so the leg's party differs from the party that owns the
-- fixing series. The platform publishes the market, so a party's trade names a
-- series it does not own, and the join must not ask for one.
insert into ores_refdata_parties_tbl (id, tenant_id, version, full_name,
    short_code, party_category, party_type, parent_party_id,
    business_center_code, status, modified_by, performed_by,
    change_reason_code, change_commentary)
select '00000000-0000-0000-0000-0000000f0bad'::uuid, ores_utility_system_tenant_id_fn(),
    0, 'Fixing days tenant party', 'PGTAP-FIX', 'Operational', 'Bank', null,
    'WRLD', 'Active', current_user, current_user, 'system.test',
    'Fixing days pgTAP fixture';

insert into ores_trading_trades_tbl (id, tenant_id, party_id, trade_type,
    counterparty_scope, booking_nature, entry_channel, origin, external_version,
    modified_by, performed_by, change_reason_code, change_commentary)
values ('00000000-0000-0000-0000-0000000f1003', ores_utility_system_tenant_id_fn(),
    '00000000-0000-0000-0000-0000000f0bad'::uuid, 'Swap', 'intra_entity',
    'actual', 'manual', 'api', 0, current_user, current_user,
    'system.new_record', 'Fixing days pgTAP fixture');

insert into ores_trading_trade_activities_tbl (id, tenant_id, party_id,
    activity_type_code, actor, occurred_at, comment, modified_by, performed_by,
    change_reason_code, change_commentary)
values ('00000000-0000-0000-0000-0000000f2003', ores_utility_system_tenant_id_fn(),
    '00000000-0000-0000-0000-0000000f0bad'::uuid, 'new_booking', current_user,
    now(), 'booked by test', current_user, current_user, 'system.new_record',
    'Fixing days pgTAP fixture');

insert into ores_trading_swap_legs_tbl (trade_id, tenant_id, version, party_id,
    trade_activity_id, leg_number, leg_type_code, currency, floating_index_code,
    modified_by, performed_by, change_reason_code, change_commentary)
values ('00000000-0000-0000-0000-0000000f1003', ores_utility_system_tenant_id_fn(),
    0, '00000000-0000-0000-0000-0000000f0bad'::uuid,
    '00000000-0000-0000-0000-0000000f2003', 1, 'Floating', 'USD',
    'oresmd://ir/USD?type=fixing&index=ibor&name=SOFR&tenor=1M',
    current_user, current_user, 'system.new_record', 'Fixing days pgTAP fixture');

insert into ores_trading_instrument_schedules_tbl (trade_id, owner_role,
    owner_number, schedule_role, sequence_number, tenant_id, version,
    trade_activity_id, schedule_kind, modified_by, performed_by,
    change_reason_code, change_commentary)
values ('00000000-0000-0000-0000-0000000f1003', 'swap', 1, 'fixing_schedule', 1,
    ores_utility_system_tenant_id_fn(), 0,
    '00000000-0000-0000-0000-0000000f2003', 'dates', current_user, current_user,
    'system.new_record', 'Fixing days pgTAP fixture');

insert into ores_trading_instrument_schedule_dates_tbl (trade_id, owner_role,
    owner_number, schedule_role, schedule_sequence_number, sequence_number,
    tenant_id, version, trade_activity_id, schedule_date, modified_by,
    performed_by, change_reason_code, change_commentary)
values ('00000000-0000-0000-0000-0000000f1003', 'swap', 1, 'fixing_schedule', 1, 1,
    ores_utility_system_tenant_id_fn(), 0,
    '00000000-0000-0000-0000-0000000f2003', date '2031-01-05',
    current_user, current_user, 'system.new_record', 'Fixing days pgTAP fixture');

select is(
    (select count(*)::int
       from ores_trading_fixing_days_fn(ores_utility_system_tenant_id_fn(),
            array['00000000-0000-0000-0000-0000000f1003']::uuid[])
      where series_id is not null),
    1,
    'a party finds the series the platform owns, which is not its own');

select * from finish();
rollback;
