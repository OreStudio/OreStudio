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
 * The Fixing Publishers Catalogue
 *
 * A fixing states who published it, so every administrator of the fixings the
 * run states is a publisher of the catalogue, of kind reference, with one source
 * served by the simulator on the session synthetic-local. The simulator states
 * the value from the run's own market, as if the administrator had published it
 * at its own fixing time; the source is the one that states it, and the
 * administrator is the one the item belongs to. The design is in
 * doc/knowledge/architecture/synthetic_generation_of_fixings.org.
 *
 * A public adapter serves some of these indices already, and the publishers of
 * those are installed by the official and the overnight rates catalogues. The
 * rows here are the administrators whose fixings have no public adapter in the
 * run: the WM/R cuts, whose benchmark is licensed, and the rates and the money
 * market indices that no free source carries.
 *
 * Three of the publishers state a term index the run computes rather than
 * observes: GPW Benchmark's WIBOR 6M from the run's own POLONIA curve, CME
 * Group's Term SOFR 1M from its SOFR curve, and Banco de la República's IBR 3M
 * from its IBR curve. The index is the administrator's, so it is stated under
 * the administrator's name, and the series' derivation_kind says the run
 * computed it. No publisher is a mechanism: there is no provider called derived
 * for these three.
 *
 * LIBOR is the one publisher whose settings the market retired. ICE Benchmark
 * Administration ceased to publish them between 2021 and 2023, and the teaching
 * material still uses them, so iba publishes them as if the settings continued.
 * The publisher's own description says so, so a reader does not read the
 * store's LIBOR fixings as stale data.
 *
 * The sources carry a shadow rate card of the same shape as any other source, so
 * a party that runs on a simulated publisher sees the bill the same use would
 * cost on a live one. This script is idempotent.
 */

\echo '--- Fixing Publishers ---'

-- The publishers this catalogue installs, stated once. Every statement below reads this list, so a
-- publisher is one row here and not a name repeated in six places.
create temporary table t_fixing_publisher (
    code text primary key,
    name text not null,
    publisher_description text not null,
    display_order integer not null,
    asset_class text not null,
    feed_description text not null
);

insert into t_fixing_publisher (code, name, publisher_description, display_order,
    asset_class, feed_description) values
    ('wmr', 'WM/Reuters FX Benchmarks',
     'LSEG administers the WM/Reuters FX benchmarks, whose rates are taken at seven cuts a day: the cut codes the reference data holds. The benchmark is licensed, so the run states it from its own market.',
     50, 'fx', 'The WM/R cuts the simulator states from the run''s own market, at the cut times the reference data holds.'),
    ('iba', 'ICE Benchmark Administration',
     'ICE Benchmark Administration set the LIBOR settings until the market retired them between 2021 and 2023. The run publishes them as if the settings continued, because the teaching material uses them.',
     51, 'ir', 'The LIBOR settings the simulator states, as if the market had not retired them.'),
    ('emmi', 'European Money Markets Institute',
     'EMMI administers EURIBOR, the euro interbank offered rate, fixed each TARGET business day.',
     52, 'ir', 'The EURIBOR settings the simulator states from the run''s own market.'),
    ('hkab', 'The Hong Kong Association of Banks',
     'The Hong Kong Association of Banks fixes HIBOR, the Hong Kong interbank offered rate, and HONIA, the Hong Kong dollar overnight index average.',
     53, 'ir', 'The HIBOR settings and the HONIA overnight rate the simulator states.'),
    ('gpw', 'GPW Benchmark',
     'GPW Benchmark administers WIBOR, the Warsaw interbank offered rate, and publishes POLONIA. The run states the WIBOR settings from its own POLONIA curve, so the index the administrator owns is stated under its name.',
     54, 'ir', 'The WIBOR settings the simulator states from the run''s own POLONIA curve.'),
    ('banrep', 'Banco de la República',
     'Banco de la República publishes the IBR, the Colombian reference banking indicator, and its overnight rate.',
     55, 'ir', 'The IBR the simulator states from the run''s own market.'),
    ('snb', 'Swiss National Bank',
     'The Swiss National Bank publishes SARON, the Swiss average rate overnight.',
     56, 'ir', 'SARON, as the simulator states it.'),
    ('danmarks-nationalbank', 'Danmarks Nationalbank',
     'Danmarks Nationalbank publishes DESTR, the Danish short-term rate.',
     57, 'ir', 'DESTR, as the simulator states it.'),
    ('mnb', 'Magyar Nemzeti Bank',
     'The Magyar Nemzeti Bank publishes HUFONIA, the Hungarian overnight index average.',
     58, 'ir', 'HUFONIA, as the simulator states it.'),
    ('bok', 'Bank of Korea',
     'The Bank of Korea publishes KOFR, the Korea overnight risk-free rate.',
     59, 'ir', 'KOFR, as the simulator states it.'),
    ('nbp', 'Narodowy Bank Polski',
     'The Narodowy Bank Polski publishes POLONIA, the Polish overnight index average.',
     60, 'ir', 'POLONIA, as the simulator states it.'),
    ('rbnz', 'Reserve Bank of New Zealand',
     'The Reserve Bank of New Zealand publishes NZONIA, the New Zealand overnight index average.',
     61, 'ir', 'NZONIA, as the simulator states it.'),
    ('sarb', 'South African Reserve Bank',
     'The South African Reserve Bank publishes ZARONIA, the South African rand overnight index average.',
     62, 'ir', 'ZARONIA, as the simulator states it.'),
    ('boi', 'Bank of Israel',
     'The Bank of Israel publishes SHIR, the shekel interbank rate.',
     63, 'ir', 'SHIR, as the simulator states it.'),
    ('nifc', 'National Interbank Funding Center',
     'The National Interbank Funding Center publishes SHIBOR, the Shanghai interbank offered rate.',
     64, 'ir', 'SHIBOR settings, as the simulator states them.'),
    ('fbil', 'Financial Benchmarks India',
     'Financial Benchmarks India publishes MIBOR, the Mumbai interbank offered rate.',
     65, 'ir', 'MIBOR settings, as the simulator states them.'),
    ('tba', 'Taiwan Bankers Association',
     'The Taiwan Bankers Association publishes TAIBOR, the Taipei interbank offered rate.',
     66, 'ir', 'TAIBOR settings, as the simulator states them.'),
    ('bist', 'Borsa İstanbul',
     'Borsa İstanbul publishes TLREF, the Turkish lira reference rate.',
     67, 'ir', 'TLREF, as the simulator states it.'),
    ('cme', 'CME Group',
     'CME Group administers the Term SOFR rates, which it publishes from the overnight SOFR it also administers. The run states the term settings from its own SOFR curve, so the index the administrator owns is stated under its name.',
     68, 'ir', 'The Term SOFR settings the simulator states from the run''s own SOFR curve.');

insert into ores_marketdata_providers_tbl (
    tenant_id, code, version, name, kind, description, display_order, precedence,
    allows_storage, modified_by, performed_by, change_reason_code, change_commentary
)
select ores_utility_system_tenant_id_fn(), p.code, 0, p.name, 'reference',
       p.publisher_description, p.display_order, p.display_order, true,
       current_user, current_user, 'system.initial_load',
       'Initial population of the fixing publishers'
from t_fixing_publisher p
on conflict (tenant_id, code)
where valid_to = ores_utility_infinity_timestamp_fn()
do nothing;
\echo '--- Fixing Sources ---'

-- One source for each publisher, on the simulator's session. The source is the publisher's default,
-- so a route that names the publisher reaches it without naming the source.
insert into ores_marketdata_feeds_tbl (
    id, tenant_id, version, name, publisher_code, session_code, service, provider_key,
    is_default, description, modified_by, performed_by, change_reason_code, change_commentary
)
select gen_random_uuid(), ores_utility_system_tenant_id_fn(), 0,
       p.code || '-a', p.code, 'synthetic-local', 'end_of_day', '', true, p.feed_description,
       current_user, current_user, 'system.initial_load',
       'Initial population of the fixing sources'
from t_fixing_publisher p
on conflict do nothing;

\echo '--- Fixing Rate Cards ---'

-- Every source of a fixing publisher carries a card, so that a party's subscription to it is priced
-- like any other. This file runs after the other reference catalogues, so it prices their sources
-- too. The four administrators that license the use of their benchmarks carry illustrative
-- charges, so a party sees what the same use would cost; every other publisher's card prices at
-- zero.
insert into ores_marketdata_rate_card_components_tbl (
    id, tenant_id, version, feed_id, driver, licence_right, currency, charge_micros,
    effective_from, modified_by, performed_by, change_reason_code, change_commentary
)
select gen_random_uuid(), ores_utility_system_tenant_id_fn(), 0, s.id, c.driver,
       c.licence_right, 'USD',
       case when s.publisher_code in ('wmr', 'iba', 'emmi', 'cme') then c.charge_micros else 0 end,
       timestamptz '2026-01-01 00:00:00+00',
       current_user, current_user, 'system.initial_load', 'Initial population of the fixing rate cards'
from ores_marketdata_feeds_tbl s
join ores_marketdata_providers_tbl p
  on p.tenant_id = s.tenant_id
 and p.code = s.publisher_code
 and p.kind = 'reference'
 and p.valid_to = ores_utility_infinity_timestamp_fn()
cross join (values
    ('fixed_per_period',   '',            100000000::bigint),
    ('per_party',          '',             10000000::bigint),
    ('per_licence',        'non_display',   5000000::bigint),
    ('per_licence',        'derived',       8000000::bigint)
) as c(driver, licence_right, charge_micros)
where s.tenant_id = ores_utility_system_tenant_id_fn()
  and s.valid_to = ores_utility_infinity_timestamp_fn()
  and not exists (
      select 1 from ores_marketdata_rate_card_components_tbl x
      where x.tenant_id = ores_utility_system_tenant_id_fn()
        and x.feed_id = s.id
        and x.driver = c.driver
        and x.licence_right = c.licence_right
        and x.valid_to = ores_utility_infinity_timestamp_fn()
  );

\echo '--- Fixing Subscriptions and Routes of the System Party ---'

-- The system party takes every fixing publisher and routes to its source, so a fixing stated by the
-- simulator is stored once, for every party to read. The route trigger refuses a route without the
-- subscription, so the subscriptions are written first.
do $$
declare
    v_party uuid := ores_iam_account_parties_system_party_id_fn(ores_utility_system_tenant_id_fn());
begin
    if v_party is null then
        raise notice 'No system party yet: the fixing subscriptions wait for it';
        return;
    end if;

    insert into ores_marketdata_subscriptions_tbl (
        id, tenant_id, version, party_id, provider_code, display, non_display, derived,
        modified_by, performed_by, change_reason_code, change_commentary
    )
    select gen_random_uuid(), ores_utility_system_tenant_id_fn(), 0, v_party, p.code,
           true, true, false, current_user, current_user, 'system.initial_load',
           'The system party takes the fixings of ' || p.code
    from t_fixing_publisher p
    on conflict do nothing;

    insert into ores_marketdata_routes_tbl (
        id, tenant_id, version, party_id, publisher_code, feed_id,
        modified_by, performed_by, change_reason_code, change_commentary
    )
    select gen_random_uuid(), ores_utility_system_tenant_id_fn(), 0, v_party, p.code,
           f.id, current_user, current_user, 'system.initial_load',
           'The system party reads the fixings of ' || p.code || ' through ' || p.code || '-a'
    from t_fixing_publisher p
    join ores_marketdata_feeds_tbl f
      on f.publisher_code = p.code
     and f.name = p.code || '-a'
     and f.valid_to = ores_utility_infinity_timestamp_fn()
    on conflict do nothing;
end $$;

-- Summary
select 'fixing publishers' as entity, count(*) as count
from ores_marketdata_providers_tbl
where tenant_id = ores_utility_system_tenant_id_fn()
  and valid_to = ores_utility_infinity_timestamp_fn()
  and code in (select code from t_fixing_publisher)
union all
select 'fixing sources', count(*)
from ores_marketdata_feeds_tbl
where tenant_id = ores_utility_system_tenant_id_fn()
  and valid_to = ores_utility_infinity_timestamp_fn()
  and session_code = 'synthetic-local'
  and publisher_code in (select code from t_fixing_publisher)
union all
select 'fixing routes of the system party', count(*)
from ores_marketdata_routes_tbl
where tenant_id = ores_utility_system_tenant_id_fn()
  and party_id = ores_iam_account_parties_system_party_id_fn(ores_utility_system_tenant_id_fn())
  and valid_to = ores_utility_infinity_timestamp_fn()
  and publisher_code in (select code from t_fixing_publisher);

drop table if exists t_fixing_publisher;
