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
 * The fixing a party reads for a day: its own where one is in force.
 *
 * A party's operations state a fixing as the detail row of a
 * marketdata.party_fixing approval request, and the function under test
 * decides what the day reads: the party's value while its request is approved,
 * the platform's otherwise, and nothing where neither holds the day.
 *
 * Every row is this test's own -- the publisher, the parties, the account,
 * the series, the fixing and the requests -- so the suite says the same thing
 * on a seeded installation, on a provisioned one, and on one where another
 * suite has run. The rollback removes all of it.
 *
 * The address is one the seeded corpus does not hold, and the days fall in
 * 2031, past the horizon of every series the platform publishes.
 *
 * Run with: pg_prove -d <database> test/marketdata_party_fixing_test.sql
 */

begin;

select plan(30);

select set_config('app.current_tenant_id', ores_utility_system_tenant_id_fn()::text, true);

select ores_utility_allow_version_replace_fn();

insert into ores_marketdata_providers_tbl (
    code, tenant_id, version, name, kind, description, display_order, precedence,
    terms_url, terms_credit, allows_storage, modified_by, performed_by,
    change_reason_code, change_commentary)
values (
    'pgtap-party-fixing', ores_utility_system_tenant_id_fn(), 0, 'pgTAP party fixing',
    'reference', 'A publisher that exists only for the party fixing cases.',
    0, 0, 'https://example.org/pgtap-terms', 'pgTAP', true,
    current_user, current_user, 'system.new_record', 'Party fixing pgTAP fixture');

-- The party that states fixings is the root of its own tree. The party that
-- owns the market series and a third party hang off it.
insert into ores_refdata_parties_tbl (id, tenant_id, version, full_name,
    short_code, party_category, party_type, parent_party_id,
    business_center_code, status, modified_by, performed_by,
    change_reason_code, change_commentary)
values
    ('00000000-0000-0000-0000-0000000a0bad', ores_utility_system_tenant_id_fn(),
     0, 'Party fixing stating party', 'PGTAP-PF-STATE', 'Operational', 'Bank',
     null, 'WRLD', 'Active', current_user, current_user, 'system.new_record',
     'Party fixing pgTAP fixture');

insert into ores_refdata_parties_tbl (id, tenant_id, version, full_name,
    short_code, party_category, party_type, parent_party_id,
    business_center_code, status, modified_by, performed_by,
    change_reason_code, change_commentary)
values
    ('00000000-0000-0000-0000-0000000a0bee', ores_utility_system_tenant_id_fn(),
     0, 'Party fixing series party', 'PGTAP-PF-SERIES', 'Operational', 'Bank',
     '00000000-0000-0000-0000-0000000a0bad', 'WRLD', 'Active', current_user,
     current_user, 'system.new_record', 'Party fixing pgTAP fixture'),
    ('00000000-0000-0000-0000-0000000a0cab', ores_utility_system_tenant_id_fn(),
     0, 'Party fixing other party', 'PGTAP-PF-OTHER', 'Operational', 'Bank',
     '00000000-0000-0000-0000-0000000a0bad', 'WRLD', 'Active', current_user,
     current_user, 'system.new_record', 'Party fixing pgTAP fixture');

select set_config('app.current_party_id', '00000000-0000-0000-0000-0000000a0bad', true);
select set_config('app.visible_party_ids', '{00000000-0000-0000-0000-0000000a0bad,00000000-0000-0000-0000-0000000a0bee,00000000-0000-0000-0000-0000000a0cab}', true);

-- The person who states the fixings.
insert into ores_iam_accounts_tbl (
    id, tenant_id, version, account_type, username, email, shared,
    modified_by, performed_by, change_reason_code, change_commentary)
values (
    '00000000-0000-0000-0000-0000000a5001', ores_utility_system_tenant_id_fn(), 0,
    'user', 'pgtap-party-fixing-maker', 'pgtap-party-fixing-maker@example.org', false,
    current_user, current_user, 'system.test', 'Party fixing pgTAP fixture');

-- The second person, who authorises them.
insert into ores_iam_accounts_tbl (
    id, tenant_id, version, account_type, username, email, shared,
    modified_by, performed_by, change_reason_code, change_commentary)
values (
    '00000000-0000-0000-0000-0000000a5002', ores_utility_system_tenant_id_fn(), 0,
    'user', 'pgtap-party-fixing-checker', 'pgtap-party-fixing-checker@example.org', false,
    current_user, current_user, 'system.test', 'Party fixing pgTAP fixture');

-- The platform's series, and the one day it holds.
insert into ores_marketdata_market_series_tbl (id, tenant_id, version, party_id,
    oresmd_uri, series_subclass, probability_measure, provider_code, derivation_kind,
    derivation_config_id, derivation_config_version, modified_by, performed_by,
    change_reason_code, change_commentary)
values ('00000000-0000-0000-0000-0000000a3001', ores_utility_system_tenant_id_fn(),
    0, '00000000-0000-0000-0000-0000000a0bee',
    'oresmd://ir/TST?type=fixing&index=ibor&name=PGTAPPF&tenor=1M', 'index_fixing',
    'physical', 'pgtap-party-fixing', 'OBSERVED', ores_utility_nil_uuid_fn(), 0,
    current_user, current_user, 'system.new_record', 'Party fixing pgTAP fixture');

insert into ores_marketdata_market_fixings_tbl (id, tenant_id, party_id,
    series_id, fixing_date, value, source)
values (gen_random_uuid(), ores_utility_system_tenant_id_fn(),
    '00000000-0000-0000-0000-0000000a0bee', '00000000-0000-0000-0000-0000000a3001',
    date '2031-01-05', '0.0425', 'pgtap-party-fixing');

-- A request in a given state, and the fixing it details.
create or replace function pg_temp.state_fixing(p_request uuid, p_state text, p_party uuid,
    p_day date, p_value text) returns void as $$
begin
    insert into ores_inbox_approval_requests_tbl (id, tenant_id, version, kind_code,
        state_code, requested_by, requested_at, reason, modified_by, performed_by,
        change_reason_code, change_commentary)
    values (p_request, ores_utility_system_tenant_id_fn(), 0,
        'marketdata.party_fixing', p_state,
        '00000000-0000-0000-0000-0000000a5001', now(), 'The day has no fixing',
        current_user, current_user, 'system.test', 'Party fixing pgTAP fixture');

    insert into ores_marketdata_party_fixings_tbl (id, tenant_id, version,
        request_id, party_id, oresmd_uri, fixing_date, value, reason_code,
        explanation, modified_by, performed_by, change_reason_code,
        change_commentary)
    values (gen_random_uuid(), ores_utility_system_tenant_id_fn(), 0, p_request,
        p_party, 'oresmd://ir/TST?type=fixing&index=ibor&name=PGTAPPF&tenor=1M',
        p_day, p_value, 'fixing.not_published',
        'Taken from the publisher''s page by hand.',
        current_user, current_user, 'system.test', 'Party fixing pgTAP fixture');
end;
$$ language plpgsql;

-- The request moves to another state, as a decision moves it.
create or replace function pg_temp.move_request(p_request uuid, p_state text) returns void as $$
begin
    insert into ores_inbox_approval_requests_tbl (id, tenant_id, version, kind_code,
        state_code, requested_by, requested_at, reason, modified_by, performed_by,
        change_reason_code, change_commentary)
    select id, tenant_id, version, kind_code, p_state, requested_by, requested_at,
        reason, current_user, current_user, 'system.test', 'Party fixing pgTAP fixture'
    from ores_inbox_approval_requests_tbl
    where id = p_request and valid_to = ores_utility_infinity_timestamp_fn();

    if p_state = 'approved' then
        insert into ores_inbox_approval_decisions_tbl (id, tenant_id, version,
            request_id, decision_code, decided_by, decided_at, comment,
            modified_by, performed_by, change_reason_code, change_commentary)
        values (gen_random_uuid(), ores_utility_system_tenant_id_fn(), 0,
            p_request, 'approve', '00000000-0000-0000-0000-0000000a5002',
            clock_timestamp(), 'The page shows this value.',
            current_user, current_user, 'system.test', 'Party fixing pgTAP fixture');
    end if;
end;
$$ language plpgsql;

-- A withdrawal request in a given state, and the fixing it names.
create or replace function pg_temp.withdraw_fixing(p_request uuid, p_state text,
    p_fixing_request uuid) returns void as $$
begin
    insert into ores_inbox_approval_requests_tbl (id, tenant_id, version, kind_code,
        state_code, requested_by, requested_at, reason, modified_by, performed_by,
        change_reason_code, change_commentary)
    values (p_request, ores_utility_system_tenant_id_fn(), 0,
        'marketdata.party_fixing_withdrawal', p_state,
        '00000000-0000-0000-0000-0000000a5001', now(), 'The value was mistyped',
        current_user, current_user, 'system.test', 'Party fixing pgTAP fixture');

    insert into ores_marketdata_party_fixing_withdrawals_tbl (id, tenant_id, version,
        request_id, fixing_request_id, reason_code, explanation, modified_by,
        performed_by, change_reason_code, change_commentary)
    values (gen_random_uuid(), ores_utility_system_tenant_id_fn(), 0, p_request,
        p_fixing_request, 'fixing.stated_in_error', 'The value was mistyped.',
        current_user, current_user, 'system.test', 'Party fixing pgTAP fixture');
end;
$$ language plpgsql;

create or replace function pg_temp.reads(p_party uuid, p_day date) returns text as $$
    select coalesce(
        (select source || ':' || value
           from ores_marketdata_party_fixing_fn(ores_utility_system_tenant_id_fn(),
                p_party, 'oresmd://ir/TST?type=fixing&index=ibor&name=PGTAPPF&tenor=1M',
                p_day)),
        'none');
$$ language sql;

-- Every fixing a party stated, as the last four characters of its request and
-- the state it stands in, with the state of a withdrawal that names it.
create or replace function pg_temp.states(p_party uuid) returns text as $$
    select coalesce(
        string_agg(right(request_id::text, 4) || '=' || state ||
                   coalesce('+' || withdrawal_state, ''), ',' order by request_id),
        'none')
    from ores_marketdata_party_fixings_fn(ores_utility_system_tenant_id_fn(), p_party);
$$ language sql;

select is(pg_temp.reads('00000000-0000-0000-0000-0000000a0bad', date '2031-01-05'),
    'platform:0.0425',
    'a day the platform holds reads the platform''s value');

select is(pg_temp.reads('00000000-0000-0000-0000-0000000a0bad', date '2031-03-05'),
    'none',
    'a day nobody holds reads nothing');

-- The party states the missing day, and the request waits.
select pg_temp.state_fixing('00000000-0000-0000-0000-0000000a7001', 'waiting',
    '00000000-0000-0000-0000-0000000a0bad', date '2031-03-05', '0.0431');

select is(pg_temp.reads('00000000-0000-0000-0000-0000000a0bad', date '2031-03-05'),
    'none',
    'a fixing no second person has authorised fixes nothing');

select is(pg_temp.states('00000000-0000-0000-0000-0000000a0bad'),
    '7001=waiting',
    'a statement that waits is listed as waiting');

select pg_temp.move_request('00000000-0000-0000-0000-0000000a7001', 'approved');

select is(pg_temp.reads('00000000-0000-0000-0000-0000000a0bad', date '2031-03-05'),
    'party:0.0431',
    'an authorised fixing is the day''s value, and the source says it is the party''s');

select is(
    (select request_id
       from ores_marketdata_party_fixing_fn(ores_utility_system_tenant_id_fn(),
            '00000000-0000-0000-0000-0000000a0bad', 'oresmd://ir/TST?type=fixing&index=ibor&name=PGTAPPF&tenor=1M', date '2031-03-05')),
    '00000000-0000-0000-0000-0000000a7001'::uuid,
    'the answer names the request that authorised it');

select is(pg_temp.reads('00000000-0000-0000-0000-0000000a0cab', date '2031-03-05'),
    'none',
    'one party''s fixing is not another party''s');

-- The party overrides the platform's own value for a day the platform holds.
select pg_temp.state_fixing('00000000-0000-0000-0000-0000000a7002', 'waiting',
    '00000000-0000-0000-0000-0000000a0bad', date '2031-01-05', '0.0419');
select pg_temp.move_request('00000000-0000-0000-0000-0000000a7002', 'approved');

select is(pg_temp.reads('00000000-0000-0000-0000-0000000a0bad', date '2031-01-05'),
    'party:0.0419',
    'an authorised override is read before the platform''s value');

select is(
    (select value from ores_marketdata_market_fixings_tbl
      where series_id = '00000000-0000-0000-0000-0000000a3001'
        and fixing_date = date '2031-01-05'
        and valid_to = ores_utility_infinity_timestamp_fn()),
    '0.0425',
    'the platform''s observation is as it was stored');

-- The request leaves the approved state, and the day reads the platform again.
select pg_temp.move_request('00000000-0000-0000-0000-0000000a7002', 'withdrawn');

select is(pg_temp.reads('00000000-0000-0000-0000-0000000a0bad', date '2031-01-05'),
    'platform:0.0425',
    'a fixing whose request is no longer approved is out of force in the same act');

-- A second statement for the day already stated, authorised later.
select pg_temp.state_fixing('00000000-0000-0000-0000-0000000a7003', 'waiting',
    '00000000-0000-0000-0000-0000000a0bad', date '2031-03-05', '0.0433');
select pg_temp.move_request('00000000-0000-0000-0000-0000000a7003', 'approved');

select is(pg_temp.reads('00000000-0000-0000-0000-0000000a0bad', date '2031-03-05'),
    'party:0.0433',
    'of two authorised statements for one day, the one authorised last is read');

select is(pg_temp.states('00000000-0000-0000-0000-0000000a0bad'),
    '7001=overridden,7002=withdrawn,7003=in_force',
    'the list says which statement is in force, which one it replaced and which one its maker took back');

select is(
    (select count(*)::int
       from ores_marketdata_party_fixings_fn(ores_utility_system_tenant_id_fn(),
            '00000000-0000-0000-0000-0000000a0bad',
            'oresmd://ir/TST?type=fixing&index=ibor&name=PGTAPPF&tenor=1M', date '2031-01-05')),
    1,
    'an address and a day narrow the list to their statements');

-- The earlier request is written again after the later one was authorised, as
-- a comment or a metadata touch writes it. Its row is now the newer of the two.
insert into ores_inbox_approval_requests_tbl (id, tenant_id, version, kind_code,
    state_code, requested_by, requested_at, reason, modified_by, performed_by,
    change_reason_code, change_commentary)
select id, tenant_id, version, kind_code, state_code, requested_by, requested_at,
    reason, current_user, current_user, 'system.test', 'Party fixing pgTAP fixture'
from ores_inbox_approval_requests_tbl
where id = '00000000-0000-0000-0000-0000000a7001'
  and valid_to = ores_utility_infinity_timestamp_fn();

select is(pg_temp.reads('00000000-0000-0000-0000-0000000a0bad', date '2031-03-05'),
    'party:0.0433',
    'a later write to an authorised request does not change which statement is read');

select is(pg_temp.states('00000000-0000-0000-0000-0000000a0bad'),
    '7001=overridden,7002=withdrawn,7003=in_force',
    'a later write to an authorised request does not change which statement the list calls in force');

-- A session that works in another party names this party's id.
select set_config('app.visible_party_ids', '{00000000-0000-0000-0000-0000000a0cab}', true);

select is(pg_temp.reads('00000000-0000-0000-0000-0000000a0bad', date '2031-03-05'),
    'none',
    'a session that works in another party does not read this party''s fixing');

select is(pg_temp.states('00000000-0000-0000-0000-0000000a0bad'),
    'none',
    'a session that works in another party is listed none of this party''s fixings');

select set_config('app.visible_party_ids', '{00000000-0000-0000-0000-0000000a0bad,00000000-0000-0000-0000-0000000a0bee,00000000-0000-0000-0000-0000000a0cab}', true);

-- The later statement is withdrawn. The withdrawal waits first.
select pg_temp.withdraw_fixing('00000000-0000-0000-0000-0000000a8001', 'waiting',
    '00000000-0000-0000-0000-0000000a7003');

select is(pg_temp.reads('00000000-0000-0000-0000-0000000a0bad', date '2031-03-05'),
    'party:0.0433',
    'a withdrawal no second person approved leaves the fixing in force');

select is(pg_temp.states('00000000-0000-0000-0000-0000000a0bad'),
    '7001=overridden,7002=withdrawn,7003=in_force+waiting',
    'a withdrawal that waits is stated beside the fixing it names, which stays in force');

select pg_temp.move_request('00000000-0000-0000-0000-0000000a8001', 'approved');

select is(pg_temp.reads('00000000-0000-0000-0000-0000000a0bad', date '2031-03-05'),
    'party:0.0431',
    'an approved withdrawal ends the fixing, and the day reads the party''s earlier fixing');

select is(pg_temp.states('00000000-0000-0000-0000-0000000a0bad'),
    '7001=in_force,7002=withdrawn,7003=out_of_force+approved',
    'an approved withdrawal puts the fixing out of force, and the statement it replaced is in force again');

select pg_temp.withdraw_fixing('00000000-0000-0000-0000-0000000a8002', 'approved',
    '00000000-0000-0000-0000-0000000a7001');

select is(pg_temp.reads('00000000-0000-0000-0000-0000000a0bad', date '2031-03-05'),
    'none',
    'with every fixing of the day withdrawn, a day the platform does not hold reads nothing');

select pg_temp.withdraw_fixing('00000000-0000-0000-0000-0000000a8003', 'approved',
    '00000000-0000-0000-0000-0000000a7002');

select is(pg_temp.reads('00000000-0000-0000-0000-0000000a0bad', date '2031-01-05'),
    'platform:0.0425',
    'a withdrawn override gives the day back to the platform''s value');

select throws_ok(
    $$ select pg_temp.state_fixing('00000000-0000-0000-0000-0000000a7004', 'waiting',
        '00000000-0000-0000-0000-0000000a0bad', date '2031-04-05', 'about four') $$,
    '23514',
    null,
    'a value that is not a number is refused at the write');

-- The platform's value stands beside the party's in the list.
select is(
    (select string_agg(right(request_id::text, 4) || '=' || coalesce(platform_value, 'no day'),
                       ',' order by request_id)
       from ores_marketdata_party_fixings_fn(ores_utility_system_tenant_id_fn(),
            '00000000-0000-0000-0000-0000000a0bad')),
    '7001=no day,7002=0.0425,7003=no day',
    'each listed fixing states the platform''s value of its day, or that it holds none');

-- A request a rule approved without a person says which rule, in the list.
update ores_inbox_approval_requests_tbl
   set auto_approval_code = 'tenant'
 where id = '00000000-0000-0000-0000-0000000a7003'
   and valid_to = ores_utility_infinity_timestamp_fn();

select is(
    (select string_agg(right(request_id::text, 4) || '=' ||
                       coalesce(nullif(auto_approval_code, ''), 'a person'),
                       ',' order by request_id)
       from ores_marketdata_party_fixings_fn(ores_utility_system_tenant_id_fn(),
            '00000000-0000-0000-0000-0000000a0bad')),
    '7001=a person,7002=a person,7003=tenant',
    'each listed fixing names the rule that approved it without a person, or none');

-- What a decider reads of a request: the fixing it is about.
create or replace function pg_temp.subjects(p_requests uuid[]) returns text as $$
    select coalesce(
        string_agg(right(asked_request_id::text, 4) || ':' || kind_code || ' of ' ||
                   right(request_id::text, 4) || ' ' || fixing_date || ' ' || value ||
                   ' ' || state || ' platform=' || coalesce(platform_value, 'none') ||
                   ' reads=' || coalesce(reads_source || ':' || reads_value, 'none') ||
                   coalesce(' because ' || withdrawal_reason_code, ''),
                   '; ' order by asked_request_id),
        'none')
    from ores_marketdata_party_fixing_subjects_fn(ores_utility_system_tenant_id_fn(), p_requests);
$$ language sql;

select is(pg_temp.subjects(array['00000000-0000-0000-0000-0000000a7002']::uuid[]),
    '7002:marketdata.party_fixing of 7002 2031-01-05 0.0419 withdrawn platform=0.0425 reads=platform:0.0425',
    'a statement''s request is about the fixing it states, beside what the day reads now');

select is(pg_temp.subjects(array['00000000-0000-0000-0000-0000000a8001']::uuid[]),
    '8001:marketdata.party_fixing_withdrawal of 7003 2031-03-05 0.0433 out_of_force platform=none reads=none because fixing.stated_in_error',
    'a withdrawal''s request is about the fixing it names, with the withdrawal''s own reason');

select is(
    (select count(*)::int
       from ores_marketdata_party_fixing_subjects_fn(ores_utility_system_tenant_id_fn(),
            array['00000000-0000-0000-0000-0000000a7001', '00000000-0000-0000-0000-0000000a8002',
                  '00000000-0000-0000-0000-0000000a9999']::uuid[])),
    2,
    'one read answers a page of requests, and a request of another kind is answered nothing');

select set_config('app.visible_party_ids', '{00000000-0000-0000-0000-0000000a0cab}', true);

select is(pg_temp.subjects(array['00000000-0000-0000-0000-0000000a7002',
                                 '00000000-0000-0000-0000-0000000a8001']::uuid[]),
    'none',
    'a session that works in another party reads the fixing of neither request');

select set_config('app.visible_party_ids', '{00000000-0000-0000-0000-0000000a0bad,00000000-0000-0000-0000-0000000a0bee,00000000-0000-0000-0000-0000000a0cab}', true);

select * from finish();

rollback;
