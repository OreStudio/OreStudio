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
 * pgTAP tests for the refusals of a removal of a book and of a portfolio.
 *
 * Tests cover:
 * - A book that holds a trade may not be removed
 * - A book that holds no trade may be removed
 * - A portfolio that holds a book may not be removed
 * - A portfolio that holds a portfolio may not be removed
 * - A portfolio that holds nothing may be removed
 * - Another tenant is told nothing about a book of this tenant
 *
 * Run with: pg_prove -d <database> test/refdata_delete_refusals_test.sql
 */

begin;

select plan(6);

select set_config('app.current_tenant_id', ores_utility_system_tenant_id_fn()::text, true);

-- The bring-up publishes the FpML business centres into the system tenant, so
-- the fixture writes GBLO only when the catalogue does not already hold it. The
-- suite rolls back whatever it writes.
insert into ores_refdata_business_centres_tbl (
    code, tenant_id, version, coding_scheme_code, source, description,
    modified_by, performed_by, change_reason_code, change_commentary
)
select 'GBLO', ores_utility_system_tenant_id_fn(), 0, 'NONE', 'Internal',
    'London. Trading pgTAP fixture.',
    current_user, current_user, 'system.test', 'Trading pgTAP fixture'
where not exists (
    select 1 from ores_refdata_business_centres_tbl
    where tenant_id = ores_utility_system_tenant_id_fn()
      and code = 'GBLO'
      and valid_to = ores_utility_infinity_timestamp_fn());

select set_config('app.visible_party_ids',
    (select '{' || string_agg(id::text, ',') || '}' from ores_refdata_parties_tbl), true);

create temp table t_ctx on commit drop as
select (select id from ores_refdata_parties_tbl
        where tenant_id = ores_utility_system_tenant_id_fn() and short_code = 'system_party'
          and valid_to = ores_utility_infinity_timestamp_fn()) as party_id,
       (select username from ores_iam_accounts_tbl
        where account_type = 'service' and valid_to = ores_utility_infinity_timestamp_fn()
        order by username limit 1) as owner_name;

select set_config('app.current_actor', (select owner_name from t_ctx), true);

insert into ores_refdata_portfolios_tbl (id, tenant_id, version, party_id, name,
    parent_portfolio_id, purpose_type, is_virtual, sandbox_id, status,
    modified_by, performed_by, change_reason_code, change_commentary)
select '00000000-0000-0000-0000-0000000ac000', ores_utility_system_tenant_id_fn(), 0,
    party_id, 'DELTEST-PORTFOLIO', null, 'Risk', false, null, 'Active', owner_name,
    owner_name, 'system.new_record', 'test'
from t_ctx;

insert into ores_refdata_books_tbl (id, tenant_id, version, party_id, name,
    parent_portfolio_id, functional_currency, book_status, regulatory_book_type,
    is_sweepable, rates_centre_code, sandbox_id,
    book_purpose_type, ledger_feed_type,
    modified_by, performed_by, change_reason_code, change_commentary)
select '00000000-0000-0000-0000-0000000ab000', ores_utility_system_tenant_id_fn(), 0,
    party_id, 'DELTEST-BOOK', '00000000-0000-0000-0000-0000000ac000', 'USD', 'Active',
    'Trading', false, 'GBLO', null, 'Test', 'None',
    owner_name, owner_name, 'system.new_record', 'test'
from t_ctx;

-- A booking writes the four rows the service writes, so this test exercises
-- the schema the service writes against. The service is tested in
-- service_trade_operations_service_tests.cpp.
create or replace function pg_temp.book_trade(p_id uuid)
returns uuid as $$
declare
    v_activity_id uuid := gen_random_uuid();
begin
    insert into ores_trading_trades_tbl (id, tenant_id, party_id, trade_type,
        counterparty_scope, booking_nature, entry_channel, origin,
        external_version, modified_by, performed_by, change_reason_code, change_commentary)
    select p_id, ores_utility_system_tenant_id_fn(), party_id, 'Swap',
        'intra_entity', 'actual', 'manual',
        'api', 0, current_user, current_user, 'system.new_record', 'Trade pgTAP fixture'
    from t_ctx;

    insert into ores_trading_trade_activities_tbl (id, tenant_id, party_id,
        activity_type_code, actor, occurred_at, comment,
        modified_by, performed_by, change_reason_code, change_commentary)
    select v_activity_id, ores_utility_system_tenant_id_fn(), party_id,
        'new_booking', owner_name, now(), 'booked by test',
        current_user, current_user, 'system.new_record', 'Delete refusal pgTAP fixture'
    from t_ctx;

    insert into ores_trading_trade_bookings_tbl (trade_id, trade_activity_id, tenant_id,
        version, book_id, modified_by, performed_by, change_reason_code,
        change_commentary)
    select p_id, v_activity_id, ores_utility_system_tenant_id_fn(), 0,
        '00000000-0000-0000-0000-0000000ab000', owner_name, owner_name,
        'system.new_record', 'booked by test'
    from t_ctx;

    insert into ores_trading_trade_states_tbl (trade_id, trade_activity_id, tenant_id,
        version, status_id, modified_by, performed_by, change_reason_code,
        change_commentary)
    select p_id, v_activity_id, ores_utility_system_tenant_id_fn(), 0,
        ores_utility_nil_uuid_fn(), owner_name, owner_name, 'system.new_record', 'test'
    from t_ctx;

    return v_activity_id;
end;
$$ language plpgsql;

create temp table t_booked on commit drop as
select pg_temp.book_trade('00000000-0000-0000-0000-0000000aa001'::uuid) as activity_id;

insert into ores_refdata_portfolios_tbl (id, tenant_id, version, party_id, name,
    parent_portfolio_id, purpose_type, is_virtual, sandbox_id, status,
    modified_by, performed_by, change_reason_code, change_commentary)
select '00000000-0000-0000-0000-0000000ac002', ores_utility_system_tenant_id_fn(), 0,
    party_id, 'DELTEST-PARENT-OF-A-PORTFOLIO', null, 'Risk', false, null,
    'Active', owner_name, owner_name, 'system.new_record', 'test'
from t_ctx;

insert into ores_refdata_portfolios_tbl (id, tenant_id, version, party_id, name,
    parent_portfolio_id, purpose_type, is_virtual, sandbox_id, status,
    modified_by, performed_by, change_reason_code, change_commentary)
select '00000000-0000-0000-0000-0000000ac003', ores_utility_system_tenant_id_fn(), 0,
    party_id, 'DELTEST-GRANDCHILD', '00000000-0000-0000-0000-0000000ac002', 'Risk', false, null,
    'Active', owner_name, owner_name, 'system.new_record', 'test'
from t_ctx;

select is(
    ores_refdata_book_delete_refusal_fn('00000000-0000-0000-0000-0000000ab000'),
    'The book holds trades. A book that holds trades cannot be removed.',
    'a book that holds a trade may not be removed');

select is(
    ores_refdata_book_delete_refusal_fn('00000000-0000-0000-0000-0000000ab0ff'),
    '',
    'a book that holds no trade may be removed');

select is(
    ores_refdata_portfolio_delete_refusal_fn('00000000-0000-0000-0000-0000000ac000'),
    'The portfolio holds books. Move or remove them first.',
    'a portfolio that holds a book may not be removed');

select is(
    ores_refdata_portfolio_delete_refusal_fn('00000000-0000-0000-0000-0000000ac002'),
    'The portfolio holds portfolios. Move or remove them first.',
    'a portfolio that holds a portfolio may not be removed');

select is(
    ores_refdata_portfolio_delete_refusal_fn('00000000-0000-0000-0000-0000000ac003'),
    '',
    'a portfolio that holds nothing may be removed');

select set_config('app.current_tenant_id', gen_random_uuid()::text, true);

select is(
    ores_refdata_book_delete_refusal_fn('00000000-0000-0000-0000-0000000ab000'),
    '',
    'another tenant is told nothing about a book of this tenant');

select * from finish();

rollback;
