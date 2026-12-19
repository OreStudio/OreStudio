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
 * pgTAP tests for the read of a published fixing through a subscription.
 *
 * A published fixing is stored once, under the system tenant. A party reads it
 * only where a party the session sees subscribes to the provider of its series,
 * and a session that reads no fixing of an address learns why.
 *
 * A provider whose rate card carries components and no history component
 * refuses the values from before a subscription started; a history component
 * grants them.
 *
 * The behavioural assertions need a tenant that people set up, with two
 * parties, so provision the Acme dataset first, as the test environments do.
 * Without one they are skipped, and the structural assertions still run.
 *
 * Run as ORES_TEST_DB_USER, never as the owner role, which bypasses row-level
 * security: pg_prove -d <database> test/marketdata_fixing_subscription_read_test.sql
 */

begin;

select plan(15);

-- Structural: no policy admits every system fixing to every tenant.
select ok(
    not exists(select 1 from pg_policies
               where tablename = 'ores_marketdata_market_fixings_tbl'
                 and policyname = 'market_fixings_tbl_shared_reference_read_policy'),
    'the fixings carry no shared read policy'
);

select ok(
    exists(select 1 from pg_policies
           where tablename = 'ores_marketdata_market_fixings_tbl'
             and policyname = 'market_fixings_tbl_subscribed_read_policy'
             and cmd = 'SELECT'
             and qual ~ 'ores_marketdata_readable_series_starts_fn'),
    'the fixings carry a select-only read policy through the subscriptions'
);

-- The installation's series of a publisher no tenant subscribes to, and its day.
select set_config('app.current_tenant_id', ores_utility_system_tenant_id_fn()::text, true);

insert into ores_marketdata_providers_tbl (
    code, tenant_id, version, name, kind, description, display_order, precedence,
    terms_url, terms_credit, allows_storage, modified_by, performed_by,
    change_reason_code, change_commentary)
values (
    'pgtap-fixing-read', ores_utility_system_tenant_id_fn(), 0, 'pgTAP fixing read',
    'reference', 'A publisher that exists only for the fixing read cases.',
    0, 0, 'https://example.org/pgtap-terms', 'pgTAP', true,
    current_user, current_user, 'system.new_record', 'Fixing read pgTAP fixture');

insert into ores_marketdata_market_series_tbl (id, tenant_id, version, party_id,
    oresmd_uri, series_subclass, probability_measure, provider_code, derivation_kind,
    derivation_config_id, derivation_config_version, modified_by, performed_by,
    change_reason_code, change_commentary)
values ('00000000-0000-0000-0000-0000000b3001', ores_utility_system_tenant_id_fn(),
    0, ores_utility_nil_uuid_fn(),
    'oresmd://ir/TST?type=fixing&index=ibor&name=PGTAPFR&tenor=1M', 'index_fixing',
    'physical', 'pgtap-fixing-read', 'OBSERVED', ores_utility_nil_uuid_fn(), 0,
    current_user, current_user, 'system.new_record', 'Fixing read pgTAP fixture');

insert into ores_marketdata_market_fixings_tbl (id, tenant_id, party_id,
    series_id, fixing_date, value, source)
values (gen_random_uuid(), ores_utility_system_tenant_id_fn(), ores_utility_nil_uuid_fn(),
    '00000000-0000-0000-0000-0000000b3001', date '2031-02-03', '0.0371', 'pgtap-fixing-read');

-- A tenant that people set up, and two of its parties.
create temporary table t_tenant as
select id from ores_iam_tenants_tbl
where id <> ores_utility_system_tenant_id_fn()
  and valid_to = ores_utility_infinity_timestamp_fn()
  and status = 'active'
  and type <> 'automation'
order by id
limit 1;

select set_config('app.current_tenant_id',
                  coalesce((select id::text from t_tenant),
                           ores_utility_system_tenant_id_fn()::text),
                  true);

create temporary table t_parties as
select p.id, row_number() over (order by p.id) as n
from ores_refdata_parties_tbl p
join t_tenant t on t.id = p.tenant_id
where p.valid_to = ores_utility_infinity_timestamp_fn()
order by p.id
limit 2;

-- The first party subscribes to the publisher; the second does not.
insert into ores_marketdata_subscriptions_tbl (id, tenant_id, version, party_id,
    provider_code, display, non_display, derived, modified_by, performed_by,
    change_reason_code, change_commentary)
select gen_random_uuid(), t.id, 0, p.id, 'pgtap-fixing-read', false, true, false,
       current_user, current_user, 'system.new_record', 'Fixing read pgTAP fixture'
from t_tenant t
join t_parties p on p.n = 1
where (select count(*) from t_parties) = 2;

create or replace function pg_temp.ready() returns boolean as $$
    select (select count(*) from t_parties) = 2;
$$ language sql;

create or replace function pg_temp.as_party(p_n integer) returns void as $$
    select set_config('app.current_party_id',
                      coalesce((select id::text from t_parties where n = p_n), ''), true);
    select set_config('app.visible_party_ids',
                      '{' || coalesce((select id::text from t_parties where n = p_n), '') || '}',
                      true);
$$ language sql;

create or replace function pg_temp.days_read() returns integer as $$
    select count(*)::int from ores_marketdata_market_fixings_tbl
    where series_id = '00000000-0000-0000-0000-0000000b3001';
$$ language sql;

create or replace function pg_temp.reason() returns text as $$
    select ores_marketdata_fixing_unread_reason_fn(
        'oresmd://ir/TST?type=fixing&index=ibor&name=PGTAPFR&tenor=1M');
$$ language sql;

-- The party that subscribes.
select pg_temp.as_party(1);

select case when not pg_temp.ready()
    then skip('no tenant that people set up holds two parties', 2)
    else collect_tap(
        is(pg_temp.days_read(), 1, 'a party subscribed to the publisher reads its fixing'),
        is(pg_temp.reason(), null::text, 'a party subscribed to the publisher is given no reason'))
    end;

-- The party that does not.
select pg_temp.as_party(2);

select case when not pg_temp.ready()
    then skip('no tenant that people set up holds two parties', 3)
    else collect_tap(
        is(pg_temp.days_read(), 0, 'a party with no subscription to the publisher reads no fixing'),
        is(pg_temp.reason(), 'not_subscribed',
           'a party with no subscription to the publisher is told it holds none'),
        is((select count(*)::int
            from ores_marketdata_platform_fixing_fn(
                'oresmd://ir/TST?type=fixing&index=ibor&name=PGTAPFR&tenor=1M',
                date '2031-02-03')),
           0,
           'the platform value of the day is none for a party with no subscription'))
    end;

-- A session bound to no party sees every party of its tenant.
select set_config('app.current_party_id', '', true);
select set_config('app.visible_party_ids', '', true);

select case when not pg_temp.ready()
    then skip('no tenant that people set up holds two parties', 2)
    else collect_tap(
        is(pg_temp.days_read(), 1,
           'a session that sees every party reads the fixing one of them subscribes to'),
        is(pg_temp.reason(), null::text,
           'a session that sees every party is given no reason when one of them subscribes'))
    end;

-- A provider with no card states no terms, so it refuses no history.
select pg_temp.as_party(1);

select case when not pg_temp.ready()
    then skip('no tenant that people set up holds two parties', 1)
    else collect_tap(
        is((select readable_from from ores_marketdata_fixing_reads_fn()
            where provider_code = 'pgtap-fixing-read'),
           null::date,
           'a provider with no rate card refuses no history'))
    end;

-- The publisher's card refuses history, and the subscribed party's subscription
-- opened after the first day the installation holds.
select set_config('app.current_tenant_id', ores_utility_system_tenant_id_fn()::text, true);

insert into ores_marketdata_feeds_tbl (
    id, tenant_id, version, name, publisher_code, session_code, service,
    provider_key, is_default, description,
    modified_by, performed_by, change_reason_code, change_commentary
) values (
    '00000000-0000-0000-0000-0000000b4001', ores_utility_system_tenant_id_fn(), 0,
    'pgtap-fixing-read', 'pgtap-fixing-read', 'frankfurter-eu', 'real_time', 'PGTAPFR',
    true, 'pgTAP fixing read feed',
    current_user, current_user, 'system.initial_load', 'Fixing read pgTAP fixture'
);

insert into ores_marketdata_rate_card_components_tbl (
    id, tenant_id, version, feed_id, driver, licence_right, currency, charge_micros,
    effective_from, modified_by, performed_by, change_reason_code, change_commentary
) values (
    gen_random_uuid(), ores_utility_system_tenant_id_fn(), 0,
    '00000000-0000-0000-0000-0000000b4001', 'per_party', '', 'USD', 1000000,
    timestamptz '2026-01-01 00:00:00+00',
    current_user, current_user, 'system.initial_load', 'Fixing read pgTAP fixture'
);

insert into ores_marketdata_market_fixings_tbl (id, tenant_id, party_id,
    series_id, fixing_date, value, source)
values (gen_random_uuid(), ores_utility_system_tenant_id_fn(), ores_utility_nil_uuid_fn(),
    '00000000-0000-0000-0000-0000000b3001', date '2031-03-05', '0.0372', 'pgtap-fixing-read');

select set_config('app.current_tenant_id',
                  coalesce((select id::text from t_tenant),
                           ores_utility_system_tenant_id_fn()::text),
                  true);

insert into ores_marketdata_subscription_intervals_tbl (id, tenant_id, version, party_id,
    provider_code, feed_id, interval_from, display, non_display, derived,
    modified_by, performed_by, change_reason_code, change_commentary)
select gen_random_uuid(), t.id, 0, p.id, 'pgtap-fixing-read',
       '00000000-0000-0000-0000-0000000b4001', timestamptz '2031-03-01 00:00:00+00',
       false, true, false,
       current_user, current_user, 'system.new_record', 'Fixing read pgTAP fixture'
from t_tenant t
join t_parties p on p.n = 1
where pg_temp.ready();

create or replace function pg_temp.reason_on(p_day date) returns text as $$
    select ores_marketdata_fixing_unread_reason_fn(
        'oresmd://ir/TST?type=fixing&index=ibor&name=PGTAPFR&tenor=1M', p_day);
$$ language sql;

select pg_temp.as_party(1);

select case when not pg_temp.ready()
    then skip('no tenant that people set up holds two parties', 3)
    else collect_tap(
        is(pg_temp.days_read(), 1,
           'a card that refuses history admits only the days from the subscription''s start'),
        is(pg_temp.reason_on(date '2031-02-03'), 'before_subscription',
           'a day before the subscription started is refused with that reason'),
        is(pg_temp.reason_on(date '2031-03-05'), null::text,
           'a day after the subscription started is given no reason'))
    end;

-- The card grants history.
select set_config('app.current_tenant_id', ores_utility_system_tenant_id_fn()::text, true);

insert into ores_marketdata_rate_card_components_tbl (
    id, tenant_id, version, feed_id, driver, licence_right, currency, charge_micros,
    effective_from, modified_by, performed_by, change_reason_code, change_commentary
) values (
    gen_random_uuid(), ores_utility_system_tenant_id_fn(), 0,
    '00000000-0000-0000-0000-0000000b4001', 'history', '', 'USD', 500000,
    timestamptz '2026-01-01 00:00:00+00',
    current_user, current_user, 'system.initial_load', 'Fixing read pgTAP fixture'
);

select set_config('app.current_tenant_id',
                  coalesce((select id::text from t_tenant),
                           ores_utility_system_tenant_id_fn()::text),
                  true);
select pg_temp.as_party(1);

select case when not pg_temp.ready()
    then skip('no tenant that people set up holds two parties', 2)
    else collect_tap(
        is(pg_temp.days_read(), 2,
           'a card with a history component admits the days before the subscription''s start'),
        is(pg_temp.reason_on(date '2031-02-03'), null::text,
           'a day before the subscription started is given no reason when history is granted'))
    end;

select * from finish();

rollback;
