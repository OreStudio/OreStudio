/*
 * The reads that prove the USD swaption path on a freshly provisioned tenant.
 *
 * Run with: compass sql -- -f <this file>
 */

\echo '--- 1. The USD par yields the store holds, a series a term ---'
select substring(s.oresmd_uri from 'tenor=(.*)$') as term,
       s.provider_code,
       count(f.*) as fixings,
       min(f.fixing_date) as first_day,
       max(f.fixing_date) as last_day
from ores_marketdata_market_series_tbl s
left join ores_marketdata_market_fixings_tbl f
  on f.series_id = s.id
 and f.valid_to = ores_utility_infinity_timestamp_fn()
where s.oresmd_uri like 'oresmd://security/US-TREASURY%'
  and s.valid_to = ores_utility_infinity_timestamp_fn()
group by 1, 2
order by min(f.fixing_date), 1;

\echo '--- 2. The vendor instruments that name the Fed as the supplier ---'
select provider_code, id_scheme, count(*) as instruments
from ores_marketdata_market_data_vendor_instruments_tbl
where provider_code = 'ustreasury'
  and valid_to = ores_utility_infinity_timestamp_fn()
group by 1, 2;

\echo '--- 3. The ticks of the derived feeds ---'
select f.name, count(t.*) as ticks, count(distinct t.coord) as coordinates, max(t.ts) as stated_at
from ores_marketdata_feeds_tbl f
left join ores_marketdata_ticks_tbl t on t.feed_id = f.id
where f.name in ('derived-ir-vol', 'derived-fx-vol')
group by 1
order by 1;

\echo '--- 4. The quotes and the fitted points of the USD swaption surface, a party a row ---'
select p.short_code as party,
       b.name,
       (select count(*) from ores_marketdata_market_observations_tbl o
         where o.series_id = b.source_series_id
           and o.valid_to = ores_utility_infinity_timestamp_fn()) as stated_quotes,
       (select count(*) from ores_marketdata_market_observations_tbl o
         where o.series_id = b.output_series_id
           and o.valid_to = ores_utility_infinity_timestamp_fn()) as fitted_points
from ores_refdata_ir_vol_surface_blueprints_tbl b
join ores_refdata_parties_tbl p
  on p.id = b.party_id
 and p.valid_to = ores_utility_infinity_timestamp_fn()
where b.valid_to = ores_utility_infinity_timestamp_fn()
order by 1;

\echo '--- 5. The publish record of each party''s USD swaption surface ---'
select p.short_code as party,
       b.name,
       pub.cells_beyond_tolerance,
       pub.violation_count,
       pub.missing_cell_count,
       pub.published_by,
       pub.published_at
from ores_marketdata_ir_vol_surface_publishes_tbl pub
join ores_refdata_ir_vol_surface_blueprints_tbl b
  on b.id = pub.blueprint_id
 and b.valid_to = ores_utility_infinity_timestamp_fn()
join ores_refdata_parties_tbl p
  on p.id = pub.party_id
 and p.valid_to = ores_utility_infinity_timestamp_fn()
where pub.valid_to = ores_utility_infinity_timestamp_fn()
order by 1;
