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
 * pgTAP tests for the valuation route a report run reads to decide which books
 * it sends to the engine.
 */

begin;

select plan(5);

select set_config('app.current_tenant_id', ores_utility_system_tenant_id_fn()::text, true);
select set_config('app.visible_party_ids',
    (select '{' || string_agg(id::text, ',') || '}' from ores_refdata_parties_tbl), true);

insert into ores_refdata_portfolios_tbl (
    id, tenant_id, version, party_id, name, parent_portfolio_id, purpose_type,
    is_virtual, sandbox_id, status, modified_by, performed_by,
    change_reason_code, change_commentary
)
select '00000000-0000-0000-0000-0000000cc001'::uuid, ores_utility_system_tenant_id_fn(), 0,
    p.id, 'VR-FIXTURE', null, 'Risk', false, null,
    'Active', current_user, current_user, 'system.test', 'Valuation route pgTAP fixture'
from ores_refdata_parties_tbl p
where p.tenant_id = ores_utility_system_tenant_id_fn() and p.short_code = 'system_party'
  and p.valid_to = ores_utility_infinity_timestamp_fn();

insert into ores_refdata_books_tbl (
    id, tenant_id, version, party_id, name, parent_portfolio_id, functional_currency,
    book_status, regulatory_book_type, is_sweepable, rates_centre_code, sandbox_id,
    book_purpose_type, ledger_feed_type,
    modified_by, performed_by, change_reason_code, change_commentary
)
select '00000000-0000-0000-0000-0000000cc011'::uuid, ores_utility_system_tenant_id_fn(), 0,
    p.party_id, 'VR-DEFAULT', p.id, 'USD', 'Active', 'Trading', false, 'WRLD', null,
    'Trading', 'None', current_user, current_user, 'system.test', 'Valuation route pgTAP fixture'
from ores_refdata_portfolios_tbl p
where p.id = '00000000-0000-0000-0000-0000000cc001'::uuid
  and p.valid_to = ores_utility_infinity_timestamp_fn();

insert into ores_refdata_books_tbl (
    id, tenant_id, version, party_id, name, parent_portfolio_id, functional_currency,
    book_status, regulatory_book_type, is_sweepable, rates_centre_code, sandbox_id,
    book_purpose_type, ledger_feed_type, valuation_route,
    modified_by, performed_by, change_reason_code, change_commentary
)
select '00000000-0000-0000-0000-0000000cc012'::uuid, ores_utility_system_tenant_id_fn(), 0,
    p.party_id, 'VR-MANUAL', p.id, 'USD', 'Active', 'Trading', false, 'WRLD', null,
    'Trading', 'None', 'Manual', current_user, current_user, 'system.test',
    'Valuation route pgTAP fixture'
from ores_refdata_portfolios_tbl p
where p.id = '00000000-0000-0000-0000-0000000cc001'::uuid
  and p.valid_to = ores_utility_infinity_timestamp_fn();

select is(ores_reporting_book_valuation_route_fn(ores_utility_system_tenant_id_fn(),
    '00000000-0000-0000-0000-0000000cc011'::uuid), 'Grid',
    'a book that states no route is valued by the engine');

select is(ores_reporting_book_valuation_route_fn(ores_utility_system_tenant_id_fn(),
    '00000000-0000-0000-0000-0000000cc012'::uuid), 'Manual',
    'a manual valuation book reads as Manual');

select is(ores_reporting_book_valuation_route_fn(ores_utility_system_tenant_id_fn(),
    '00000000-0000-0000-0000-0000000cc0ff'::uuid), null,
    'a book that cannot be found has no route');

select throws_ok($$
    insert into ores_refdata_books_tbl (
        id, tenant_id, version, party_id, name, parent_portfolio_id, functional_currency,
        book_status, regulatory_book_type, is_sweepable, rates_centre_code, sandbox_id,
        book_purpose_type, ledger_feed_type, valuation_route,
        modified_by, performed_by, change_reason_code, change_commentary
    )
    select '00000000-0000-0000-0000-0000000cc013'::uuid, ores_utility_system_tenant_id_fn(), 0,
        p.party_id, 'VR-UNKNOWN', p.id, 'USD', 'Active', 'Trading', false, 'WRLD', null,
        'Trading', 'None', 'Spreadsheet', current_user, current_user, 'system.test',
        'Valuation route pgTAP fixture'
    from ores_refdata_portfolios_tbl p
    where p.id = '00000000-0000-0000-0000-0000000cc001'::uuid
      and p.valid_to = ores_utility_infinity_timestamp_fn()
$$, null, null, 'a route the lookup does not hold is refused');

select is((select count(*) from ores_refdata_valuation_routes_tbl
           where valid_to = ores_utility_infinity_timestamp_fn()
             and code in ('Grid', 'Manual', 'None')), 3::bigint,
    'the lookup holds Grid, Manual and None');

select * from finish();

rollback;
