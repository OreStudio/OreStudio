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
 * The days a swap fixes on, and whether the store holds each one.
 *
 * A floating leg names its item by an oresmd address and states a fixing
 * schedule that says which days it fixes. Those are two tables, and the
 * function under test is the join: the address finds the series, the series and
 * the day find the fixing, and a day with no fixing is the one a party's
 * operations must fill.
 *
 * A leg that states no fixing schedule takes its days from the fixing dates the
 * schedule engine generated for it. The cases cover a leg with generated days,
 * one whose generated days are stale, and one the engine has not generated.
 *
 * Every row is this test's own -- the publisher, both parties, the series and
 * the fixings -- so the suite says the same thing on a seeded installation, on
 * a provisioned one, and on one where another suite has run. The rollback
 * removes all of it.
 *
 * The address is deliberately one the seeded corpus does not hold, and the days
 * fall in 2031, past the horizon of every series the platform publishes.
 *
 * Run with: pg_prove -d <database> test/trading_fixing_days_test.sql
 */

begin;

select plan(15);

select set_config('app.current_tenant_id', ores_utility_system_tenant_id_fn()::text, true);

-- The publisher whose id the series carries, and the two parties: one books the
-- trades, the other owns the market series they name.
select ores_utility_allow_version_replace_fn();

insert into ores_marketdata_providers_tbl (
    code, tenant_id, version, name, kind, description, display_order, precedence,
    terms_url, terms_credit, allows_storage, modified_by, performed_by,
    change_reason_code, change_commentary)
values (
    'pgtap-fixings', ores_utility_system_tenant_id_fn(), 0, 'pgTAP fixings',
    'reference', 'A publisher that exists only for the fixing-days cases.',
    0, 0, 'https://example.org/pgtap-terms', 'pgTAP', true,
    current_user, current_user, 'system.new_record', 'Fixing days pgTAP fixture');

-- The trade party is the root of its own tree, because a tenant holds one root
-- party and no more; the series party hangs off it. Neither is the installation
-- party, so neither borrows a row another suite or a provisioning run left.
insert into ores_refdata_parties_tbl (id, tenant_id, version, full_name,
    short_code, party_category, party_type, parent_party_id,
    business_center_code, status, modified_by, performed_by,
    change_reason_code, change_commentary)
values
    ('00000000-0000-0000-0000-0000000f0bad', ores_utility_system_tenant_id_fn(),
     0, 'Fixing days trade party', 'PGTAP-FIX-TRADE', 'Operational', 'Bank',
     null, 'WRLD', 'Active', current_user, current_user, 'system.new_record',
     'Fixing days pgTAP fixture');

insert into ores_refdata_parties_tbl (id, tenant_id, version, full_name,
    short_code, party_category, party_type, parent_party_id,
    business_center_code, status, modified_by, performed_by,
    change_reason_code, change_commentary)
values
    ('00000000-0000-0000-0000-0000000f0bee', ores_utility_system_tenant_id_fn(),
     0, 'Fixing days series party', 'PGTAP-FIX-SERIES', 'Operational', 'Bank',
     '00000000-0000-0000-0000-0000000f0bad', 'WRLD', 'Active', current_user,
     current_user, 'system.new_record', 'Fixing days pgTAP fixture');

select set_config('app.current_party_id', '00000000-0000-0000-0000-0000000f0bad', true);
select set_config('app.visible_party_ids', '{00000000-0000-0000-0000-0000000f0bad,00000000-0000-0000-0000-0000000f0bee}', true);

-- The series the trades name, owned by the party that does not book them.
insert into ores_marketdata_market_series_tbl (id, tenant_id, version, party_id,
    oresmd_uri, series_subclass, probability_measure, provider_code, derivation_kind,
    derivation_config_id, derivation_config_version, modified_by, performed_by,
    change_reason_code, change_commentary)
values ('00000000-0000-0000-0000-0000000f3001', ores_utility_system_tenant_id_fn(),
    0, '00000000-0000-0000-0000-0000000f0bee',
    'oresmd://ir/TST?type=fixing&index=ibor&name=PGTAP&tenor=1M', 'index_fixing',
    'physical', 'pgtap-fixings', 'OBSERVED', ores_utility_nil_uuid_fn(), 0,
    current_user, current_user, 'system.new_record', 'Fixing days pgTAP fixture');

-- Two trades of the trade party: one states its days as a list, the other as a
-- tenor a calendar would expand.
insert into ores_trading_trades_tbl (id, tenant_id, party_id, trade_type,
    counterparty_scope, booking_nature, entry_channel, origin, external_version,
    modified_by, performed_by, change_reason_code, change_commentary)
values
    ('00000000-0000-0000-0000-0000000f1001', ores_utility_system_tenant_id_fn(),
     '00000000-0000-0000-0000-0000000f0bad', 'Swap', 'intra_entity', 'actual',
     'manual', 'api', 0, current_user, current_user, 'system.new_record',
     'Fixing days pgTAP fixture'),
    ('00000000-0000-0000-0000-0000000f1002', ores_utility_system_tenant_id_fn(),
     '00000000-0000-0000-0000-0000000f0bad', 'Swap', 'intra_entity', 'actual',
     'manual', 'api', 0, current_user, current_user, 'system.new_record',
     'Fixing days pgTAP fixture');

insert into ores_trading_trade_activities_tbl (id, tenant_id, party_id,
    activity_type_code, actor, occurred_at, comment, modified_by, performed_by,
    change_reason_code, change_commentary)
values
    ('00000000-0000-0000-0000-0000000f2001', ores_utility_system_tenant_id_fn(),
     '00000000-0000-0000-0000-0000000f0bad', 'new_booking', current_user, now(),
     'booked by test', current_user, current_user, 'system.new_record',
     'Fixing days pgTAP fixture'),
    ('00000000-0000-0000-0000-0000000f2002', ores_utility_system_tenant_id_fn(),
     '00000000-0000-0000-0000-0000000f0bad', 'new_booking', current_user, now(),
     'booked by test', current_user, current_user, 'system.new_record',
     'Fixing days pgTAP fixture');

insert into ores_trading_swap_legs_tbl (trade_id, tenant_id, version, party_id,
    trade_activity_id, leg_number, leg_type_code, currency, floating_index_code,
    modified_by, performed_by, change_reason_code, change_commentary)
values
    ('00000000-0000-0000-0000-0000000f1001', ores_utility_system_tenant_id_fn(),
     0, '00000000-0000-0000-0000-0000000f0bad',
     '00000000-0000-0000-0000-0000000f2001', 1, 'Floating', 'TST',
     'oresmd://ir/TST?type=fixing&index=ibor&name=PGTAP&tenor=1M',
     current_user, current_user, 'system.new_record', 'Fixing days pgTAP fixture'),
    ('00000000-0000-0000-0000-0000000f1002', ores_utility_system_tenant_id_fn(),
     0, '00000000-0000-0000-0000-0000000f0bad',
     '00000000-0000-0000-0000-0000000f2002', 1, 'Floating', 'TST',
     'oresmd://ir/TST?type=fixing&index=ibor&name=PGTAP&tenor=1M',
     current_user, current_user, 'system.new_record', 'Fixing days pgTAP fixture');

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
    '00000000-0000-0000-0000-0000000f0bee', '00000000-0000-0000-0000-0000000f3001',
    d, 0.0425, 'pgtap-fixings'
from (values (date '2031-01-05'), (date '2031-02-05')) as v(d);

select is(
    (select count(*)::int
       from ores_trading_swap_fixing_days_fn(ores_utility_system_tenant_id_fn(),
            array['00000000-0000-0000-0000-0000000f1001']::uuid[])),
    3,
    'every day the trade states is listed');

select is(
    (select count(*)::int
       from ores_trading_swap_fixing_days_fn(ores_utility_system_tenant_id_fn(),
            array['00000000-0000-0000-0000-0000000f1001']::uuid[])
      where has_fixing),
    2,
    'the days the series holds are marked held');

select is(
    (select fixing_date
       from ores_trading_swap_fixing_days_fn(ores_utility_system_tenant_id_fn(),
            array['00000000-0000-0000-0000-0000000f1001']::uuid[])
      where not has_fixing),
    date '2031-03-05',
    'the day no series holds is named, which is the hole to fill');

select is(
    (select series_id
       from ores_trading_swap_fixing_days_fn(ores_utility_system_tenant_id_fn(),
            array['00000000-0000-0000-0000-0000000f1001']::uuid[])
      limit 1),
    '00000000-0000-0000-0000-0000000f3001'::uuid,
    'a trade finds a series another party owns, which is the platform''s market');

select is(
    (select count(*)::int
       from ores_trading_swap_fixing_days_fn(ores_utility_system_tenant_id_fn(),
            array['00000000-0000-0000-0000-0000000f1002']::uuid[])),
    1,
    'a schedule stated as a rule block yields one row, not none');

select is(
    (select has_fixing
       from ores_trading_swap_fixing_days_fn(ores_utility_system_tenant_id_fn(),
            array['00000000-0000-0000-0000-0000000f1002']::uuid[])),
    null::boolean,
    'an unexpanded schedule holds no day to be missing, so it is not counted as one');

select is(
    (select schedule_kind
       from ores_trading_swap_fixing_days_fn(ores_utility_system_tenant_id_fn(),
            array['00000000-0000-0000-0000-0000000f1002']::uuid[])
      where fixing_date is null),
    'rules',
    'the row says the schedule is unexpanded, so a caller is not misled');

-- Three trades whose leg states no fixing schedule: the engine generated the
-- days of the first, those of the second are stale, and the third has none.
insert into ores_trading_trades_tbl (id, tenant_id, party_id, trade_type,
    counterparty_scope, booking_nature, entry_channel, origin, external_version,
    modified_by, performed_by, change_reason_code, change_commentary)
select ('00000000-0000-0000-0000-0000000f100' || n)::uuid, ores_utility_system_tenant_id_fn(),
    '00000000-0000-0000-0000-0000000f0bad', 'Swap', 'intra_entity', 'actual',
    'manual', 'api', 0, current_user, current_user, 'system.new_record', 'Fixing days pgTAP fixture'
from generate_series(3, 5) as n;

insert into ores_trading_trade_activities_tbl (id, tenant_id, party_id,
    activity_type_code, actor, occurred_at, comment, modified_by, performed_by,
    change_reason_code, change_commentary)
select ('00000000-0000-0000-0000-0000000f200' || n)::uuid, ores_utility_system_tenant_id_fn(),
    '00000000-0000-0000-0000-0000000f0bad', 'new_booking', current_user, now(),
    'booked by test', current_user, current_user, 'system.new_record', 'Fixing days pgTAP fixture'
from generate_series(3, 5) as n;

insert into ores_trading_swap_legs_tbl (trade_id, tenant_id, version, party_id,
    trade_activity_id, leg_number, leg_type_code, currency, floating_index_code,
    modified_by, performed_by, change_reason_code, change_commentary)
select ('00000000-0000-0000-0000-0000000f100' || n)::uuid, ores_utility_system_tenant_id_fn(), 0,
    '00000000-0000-0000-0000-0000000f0bad',
    ('00000000-0000-0000-0000-0000000f200' || n)::uuid, 1, 'Floating', 'TST',
    'oresmd://ir/TST?type=fixing&index=ibor&name=PGTAP&tenor=1M', current_user, current_user, 'system.new_record', 'Fixing days pgTAP fixture'
from generate_series(3, 5) as n;

insert into ores_trading_generated_schedules_tbl (trade_id, owner_role,
    owner_number, generated_kind, tenant_id, version, source_schedule_role,
    source_sequence_number, horizon_first, horizon_last, computed_at, is_stale,
    modified_by, performed_by, change_reason_code, change_commentary)
values
    ('00000000-0000-0000-0000-0000000f1003', 'swap', 1, 'fixing_dates',
     ores_utility_system_tenant_id_fn(), 0, 'schedule', 1, date '2024-01-01', date '2060-12-31', now(),
     false, current_user, current_user, 'system.new_record', 'Fixing days pgTAP fixture'),
    ('00000000-0000-0000-0000-0000000f1004', 'swap', 1, 'fixing_dates',
     ores_utility_system_tenant_id_fn(), 0, 'schedule', 1, date '2024-01-01', date '2060-12-31', now(),
     true, current_user, current_user, 'system.new_record', 'Fixing days pgTAP fixture');

-- The first day is one the series holds and the second is not. The stale
-- schedule keeps its day, which must not be returned.
insert into ores_trading_generated_schedule_dates_tbl (trade_id, owner_role,
    owner_number, generated_kind, sequence_number, tenant_id, version,
    schedule_date, modified_by, performed_by, change_reason_code,
    change_commentary)
values
    ('00000000-0000-0000-0000-0000000f1003', 'swap', 1, 'fixing_dates', 1,
     ores_utility_system_tenant_id_fn(), 0, date '2031-01-05', current_user, current_user, 'system.new_record', 'Fixing days pgTAP fixture'),
    ('00000000-0000-0000-0000-0000000f1003', 'swap', 1, 'fixing_dates', 2,
     ores_utility_system_tenant_id_fn(), 0, date '2031-04-05', current_user, current_user, 'system.new_record', 'Fixing days pgTAP fixture'),
    ('00000000-0000-0000-0000-0000000f1004', 'swap', 1, 'fixing_dates', 1,
     ores_utility_system_tenant_id_fn(), 0, date '2031-01-05', current_user, current_user, 'system.new_record', 'Fixing days pgTAP fixture');

select is(
    (select string_agg(schedule_kind || ' ' || fixing_date || ' ' || has_fixing, ', '
                       order by fixing_date)
       from ores_trading_swap_fixing_days_fn(ores_utility_system_tenant_id_fn(),
            array['00000000-0000-0000-0000-0000000f1003']::uuid[])),
    'generated 2031-01-05 true, generated 2031-04-05 false',
    'a leg that states no fixing schedule takes its days from the generated dates');

select is(
    (select series_id
       from ores_trading_swap_fixing_days_fn(ores_utility_system_tenant_id_fn(),
            array['00000000-0000-0000-0000-0000000f1003']::uuid[])
      order by fixing_date
      limit 1),
    '00000000-0000-0000-0000-0000000f3001'::uuid,
    'a generated day finds the series the leg names');

select is(
    (select count(*)::int || ' ' || min(schedule_kind) || ' ' ||
            coalesce(bool_or(has_fixing)::text, 'null') || ' ' ||
            count(fixing_date)::int
       from ores_trading_swap_fixing_days_fn(ores_utility_system_tenant_id_fn(),
            array['00000000-0000-0000-0000-0000000f1004']::uuid[])),
    '1 stale null 0',
    'a stale generated schedule yields one row with no day, and is not counted as missing');

select is(
    (select count(*)::int || ' ' || min(schedule_kind) || ' ' ||
            coalesce(bool_or(has_fixing)::text, 'null') || ' ' ||
            count(fixing_date)::int
       from ores_trading_swap_fixing_days_fn(ores_utility_system_tenant_id_fn(),
            array['00000000-0000-0000-0000-0000000f1005']::uuid[])),
    '1 not_generated null 0',
    'a leg the engine has not generated yields one row that says so');

-- Read as of a time, the function answers what was current then: the same
-- days just after the rows were written, and no leg before the trade existed.
select is(
    (select string_agg(schedule_kind || ' ' || fixing_date, ', ' order by fixing_date)
       from ores_trading_swap_fixing_days_fn(ores_utility_system_tenant_id_fn(),
            array['00000000-0000-0000-0000-0000000f1003']::uuid[],
            clock_timestamp())),
    'generated 2031-01-05, generated 2031-04-05',
    'read as of now, a leg answers its generated days');

select is(
    (select count(*)::int
       from ores_trading_swap_fixing_days_fn(ores_utility_system_tenant_id_fn(),
            array['00000000-0000-0000-0000-0000000f1003']::uuid[],
            timestamptz '2000-01-01')),
    0,
    'read as of a time before the trade, a leg has no row');

-- Three days the first trade states, and two the engine generated for the
-- third.
select is(
    (select count(*)::int
       from ores_trading_swap_fixing_days_fn(ores_utility_system_tenant_id_fn(),
            array['00000000-0000-0000-0000-0000000f1001',
                  '00000000-0000-0000-0000-0000000f1003']::uuid[])),
    5,
    'a leg that states its days is not also answered from generated dates');

-- A second series under the same address, this time owned by the party that
-- books the trade. One day must still be answered once, and the day the
-- platform's series holds must stay held.
insert into ores_marketdata_market_series_tbl (id, tenant_id, version, party_id,
    oresmd_uri, series_subclass, probability_measure, provider_code, derivation_kind,
    derivation_config_id, derivation_config_version, modified_by, performed_by,
    change_reason_code, change_commentary)
values ('00000000-0000-0000-0000-0000000f3002', ores_utility_system_tenant_id_fn(),
    0, '00000000-0000-0000-0000-0000000f0bad',
    'oresmd://ir/TST?type=fixing&index=ibor&name=PGTAP&tenor=1M', 'index_fixing',
    'physical', 'pgtap-fixings', 'OBSERVED', ores_utility_nil_uuid_fn(), 0,
    current_user, current_user, 'system.new_record', 'Fixing days pgTAP fixture');

select is(
    (select count(*)::int || '/' ||
            count(*) filter (where has_fixing)::int
       from ores_trading_swap_fixing_days_fn(ores_utility_system_tenant_id_fn(),
            array['00000000-0000-0000-0000-0000000f1001']::uuid[])),
    '3/2',
    'a day two parties hold a series for is answered once, and stays held');

select * from finish();
rollback;
