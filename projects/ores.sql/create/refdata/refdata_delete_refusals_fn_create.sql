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
 * Why a book or a portfolio may not be removed, or the empty text when it may.
 *
 * A book that holds a trade is not removed: the trade would name a book that
 * is gone. A portfolio that holds a book or a portfolio is not removed: the
 * person empties it first, and nothing under it is removed with it.
 *
 * The functions read past the party policy and the grants of the trading
 * tables, because the answer is about every row of the tenant and the refdata
 * service reads no trade. They answer a sentence only, and only for the
 * caller's own tenant. The bodies are PL/pgSQL so that the trading table,
 * which is created after this file, is resolved when the function runs.
 */
create or replace function ores_refdata_book_delete_refusal_fn(p_book_id uuid)
returns text as $$
begin
    if exists (
        select 1
        from ores_trading_trade_bookings_tbl b
        where b.tenant_id = ores_iam_current_tenant_id_fn()
          and b.book_id = p_book_id
          and b.valid_to = ores_utility_infinity_timestamp_fn()
    ) then
        return 'The book holds trades. A book that holds trades cannot be removed.';
    end if;
    return '';
end;
$$ language plpgsql stable security definer set search_path = public, pg_temp;

create or replace function ores_refdata_portfolio_delete_refusal_fn(p_portfolio_id uuid)
returns text as $$
begin
    if exists (
        select 1
        from ores_refdata_portfolios_tbl p
        where p.tenant_id = ores_iam_current_tenant_id_fn()
          and p.parent_portfolio_id = p_portfolio_id
          and p.valid_to = ores_utility_infinity_timestamp_fn()
    ) then
        return 'The portfolio holds portfolios. Move or remove them first.';
    end if;
    if exists (
        select 1
        from ores_refdata_books_tbl b
        where b.tenant_id = ores_iam_current_tenant_id_fn()
          and b.parent_portfolio_id = p_portfolio_id
          and b.valid_to = ores_utility_infinity_timestamp_fn()
    ) then
        return 'The portfolio holds books. Move or remove them first.';
    end if;
    return '';
end;
$$ language plpgsql stable security definer set search_path = public, pg_temp;

-- The functions read past the party policy, so PostgreSQL's default grant to
-- PUBLIC is revoked. The refdata service asks them before a removal and is the
-- only service granted them (Execute prefixes in service_registry.org). The
-- read-write role the test suites sign in under keeps them, so they can be
-- tested.
revoke execute on function ores_refdata_book_delete_refusal_fn(uuid) from public;
grant execute on function ores_refdata_book_delete_refusal_fn(uuid) to :rw_role;
revoke execute on function ores_refdata_portfolio_delete_refusal_fn(uuid) from public;
grant execute on function ores_refdata_portfolio_delete_refusal_fn(uuid) to :rw_role;
