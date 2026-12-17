-- The queries behind the measurements of the investigation
-- "How each party receives market data", run with the sql command of compass
-- on 2026-12-09.

-- Fixing series and publishers of the system party.
select s.provider_code, count(distinct s.oresmd_uri)
from ores_marketdata_market_series_tbl s
where s.tenant_id = ores_utility_system_tenant_id_fn() and s.valid_to > now()
  and exists (select 1 from ores_marketdata_market_fixings_tbl f where f.series_id = s.id)
group by 1 order by 2 desc;

-- Fixing series of the Acme parties.
select s.provider_code, count(distinct s.party_id), count(distinct s.oresmd_uri), count(distinct s.id)
from ores_marketdata_market_series_tbl s
join ores_iam_tenants_tbl t on t.id = s.tenant_id
where t.name = 'Acme Corporation' and s.valid_to > now()
  and exists (select 1 from ores_marketdata_market_fixings_tbl f where f.series_id = s.id)
group by 1;

-- Routes by tenant.
select t.name, count(*) from ores_marketdata_routes_tbl r
join ores_iam_tenants_tbl t on t.id = r.tenant_id
where r.valid_to > now() group by 1;

-- The metering tables.
select 'delivery_counts', count(*) from ores_marketdata_delivery_counts_tbl
union all select 'demand_intervals', count(*) from ores_marketdata_demand_intervals_tbl
union all select 'subscription_intervals', count(*) from ores_marketdata_subscription_intervals_tbl;

-- Deliveries by tenant and provider kind.
select t.name, p.kind, sum(d.deliveries)
from ores_marketdata_delivery_counts_tbl d
join ores_iam_tenants_tbl t on t.id = d.tenant_id
join ores_marketdata_providers_tbl p on p.code = d.provider_code and p.valid_to > now()
 and p.tenant_id = ores_utility_system_tenant_id_fn()
group by 1, 2 order by 1, 2;

-- Providers by kind.
select p.kind, count(*) from ores_marketdata_providers_tbl p where p.valid_to > now() group by 1;
