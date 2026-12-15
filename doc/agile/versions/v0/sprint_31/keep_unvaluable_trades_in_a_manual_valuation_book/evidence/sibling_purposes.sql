\pset footer off
\echo '== Each manual book beside its book: purpose and route'
select p.short_code as party, m.name, g.book_purpose_type as book_purpose,
       m.book_purpose_type as sibling_purpose, m.valuation_route
from ores_refdata_books_tbl m
join ores_refdata_books_tbl g on g.party_id = m.party_id
  and g.parent_portfolio_id = m.parent_portfolio_id
  and m.name = g.name || ' Manual Valuation'
  and g.valid_to = ores_utility_infinity_timestamp_fn()
join ores_refdata_parties_tbl p on p.id = m.party_id and p.valid_to = ores_utility_infinity_timestamp_fn()
where m.valid_to = ores_utility_infinity_timestamp_fn() and m.valuation_route = 'Manual'
order by p.short_code, m.name;
