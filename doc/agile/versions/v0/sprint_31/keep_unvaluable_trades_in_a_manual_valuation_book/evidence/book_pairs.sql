\pset footer off

\echo '== Each pair: types in both books (expect none) and permitted types in neither'
with live_books as (
    select b.id, b.name, b.party_id, b.parent_portfolio_id, b.valuation_route
    from ores_refdata_books_tbl b
    where b.valid_to = ores_utility_infinity_timestamp_fn()
),
pairs as (
    select g.id as grid_id, m.id as manual_id, g.name
    from live_books m
    join live_books g on g.party_id = m.party_id and g.parent_portfolio_id = m.parent_portfolio_id
        and m.name = g.name || ' Manual Valuation'
    where m.valuation_route = 'Manual'
),
booked as (
    select distinct tb.book_id, t.trade_type
    from ores_trading_trade_bookings_tbl tb
    join ores_trading_trades_tbl t on t.id = tb.trade_id and t.tenant_id = tb.tenant_id
        and t.valid_to = ores_utility_infinity_timestamp_fn()
    where tb.valid_to = ores_utility_infinity_timestamp_fn()
),
permitted as (
    select book_id, product_type_code from ores_refdata_book_product_types_tbl
    where valid_to = ores_utility_infinity_timestamp_fn()
)
select p.name,
       (select count(*) from booked a join booked b on a.trade_type = b.trade_type
         where a.book_id = p.grid_id and b.book_id = p.manual_id) as in_both,
       (select string_agg(pp.product_type_code, ', ' order by pp.product_type_code)
          from permitted pp
         where pp.book_id = p.grid_id
           and not exists (select 1 from booked b where b.book_id in (p.grid_id, p.manual_id)
                             and b.trade_type = pp.product_type_code)) as in_neither
from pairs p order by p.name;
