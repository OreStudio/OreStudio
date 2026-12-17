-- Prototype only: load a simulated CMS fixing history into the fixings store, under the provider
-- ice and the source 'prototype-sim', modelled on an existing simulated fixing series of the
-- system party. Nothing here is a public value, and nothing here is ICE data: the provider code
-- was borrowed for the prototype, and the series are simulated by cms_history.py.
--
-- Make the CSV with: python3 -I cms_history.py ... (see its usage line), then run:
--   compass sql -u postgres -- -v csv=<path to usd_cms.csv> -f load_cms_fixings.sql
\set ON_ERROR_STOP on
begin;

create temp table cms_in (item text, fixing_date date, value text);
\copy cms_in from :'csv' csv header

create temp table model as
select s.* from ores_marketdata_market_series_tbl s
where s.valid_to = ores_utility_infinity_timestamp_fn()
  and s.oresmd_uri = 'oresmd://ir/USD?type=fixing&index=ibor&name=LIBOR&tenor=1M'
limit 1;

select count(*) as model_rows from model;

insert into ores_marketdata_market_series_tbl
    (id, tenant_id, version, party_id, oresmd_uri, provider_code, series_subclass,
     probability_measure,
     derivation_kind, derivation_config_id, derivation_config_version,
     modified_by, performed_by, change_reason_code, change_commentary)
select gen_random_uuid(), m.tenant_id, 0, m.party_id, i.item, 'ice', m.series_subclass,
       m.probability_measure,
       m.derivation_kind, m.derivation_config_id, m.derivation_config_version,
       m.modified_by, m.performed_by, 'system.new_record',
       'Prototype: simulated CMS swap rate history from a Vasicek path fitted to Treasury realized vol'
from (select distinct item from cms_in) i cross join model m;

insert into ores_marketdata_market_fixings_tbl (id, tenant_id, party_id, series_id, fixing_date, value, source)
select gen_random_uuid(), s.tenant_id, s.party_id, s.id, c.fixing_date, c.value, 'prototype-sim'
from cms_in c
join ores_marketdata_market_series_tbl s
  on s.oresmd_uri = c.item and s.provider_code = 'ice' and s.valid_to = ores_utility_infinity_timestamp_fn();

select s.oresmd_uri, count(*), min(f.fixing_date), max(f.fixing_date)
from ores_marketdata_market_fixings_tbl f
join ores_marketdata_market_series_tbl s on s.id = f.series_id
where s.provider_code = 'ice' and s.oresmd_uri like '%index=swap%'
group by 1 order by 1;

commit;
