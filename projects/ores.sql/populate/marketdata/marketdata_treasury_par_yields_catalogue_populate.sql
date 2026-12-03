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
 * The US Treasury Par Yield Curve Catalogue
 *
 * The US Department of the Treasury as the publisher of its daily par yield curve, that curve
 * as eleven vendor instruments, one a term from 1 month to 30 years, each mapped to the constant
 * maturity bond fixing of that term, the session and the feed that read them, and the system
 * party's subscription and route. The yields are the one public term structure of interest rates
 * the platform reads.
 *
 * The curve is read from the Federal Reserve's economic data service, which states the same
 * constant maturity rates as daily series from 1962. The Treasury's own per-year CSV export
 * answers 404 for every year, and the archive that replaced it holds 2024 onward. The Fed is
 * therefore the supplier the session names; the
 * publisher, the items and the mappings stay the Treasury's, because the values are its curve.
 * Measured 2026-12-03: both sources state 2Y 4.84, 5Y 4.89, 10Y 5.06, 20Y 5.46 and 30Y 5.41 for
 * 2026-12-01.
 *
 * The Fed states eleven of the curve's terms. It has no two month and no four month rate, so
 * those two items are no longer produced.
 *
 * The Treasury's pages state no terms of reuse, and the Fed's series of the same curve carry
 * their own. On 2026-11-30 the system's owner judged the use acceptable, as the public sources
 * page records, so the provider allows storage and the values carry the credit the old Treasury
 * policy asked for.
 *
 * This script is idempotent.
 */

\echo '--- US Treasury Provider ---'
insert into ores_marketdata_providers_tbl (
    tenant_id, code, version, name, kind, description, display_order,
    terms_url, terms_credit, allows_storage, credential_ref,
    modified_by, performed_by, change_reason_code, change_commentary
)
values
    (ores_utility_system_tenant_id_fn(), 'ustreasury', 0, 'US Department of the Treasury', 'reference',
     'The daily par yield curve of US Treasury securities, from 1 month to 30 years, published each US business day. The platform reads its constant maturity rates from the Federal Reserve''s series, which need no key.',
     40, 'https://fred.stlouisfed.org/docs/api/terms_of_use.html',
     'Source: US Department of the Treasury. Read from the Federal Reserve Economic Data service.', true, '',
     current_user, current_user, 'system.initial_load', 'Initial population of the US Treasury provider')
on conflict (tenant_id, code)
where valid_to = ores_utility_infinity_timestamp_fn()
do nothing;

update ores_marketdata_providers_tbl
set precedence = display_order
where tenant_id = ores_utility_system_tenant_id_fn()
  and valid_to = ores_utility_infinity_timestamp_fn()
  and code = 'ustreasury'
  and precedence = 1000;

/**
 * Records the Fed's terms where the Treasury's own page was recorded.
 *
 * The values come from the Fed's series, and the Fed states its own terms of use, so the provider
 * records those and states the Treasury's credit beside them. The acceptance is cleared because
 * the digest covers the terms text: an installation that has not accepted the new terms refuses
 * the system party's demand until it does, which is the rule the terms gate exists to enforce.
 */
update ores_marketdata_providers_tbl
set terms_url = 'https://fred.stlouisfed.org/docs/api/terms_of_use.html',
    terms_credit = 'Source: US Department of the Treasury. Read from the Federal Reserve Economic Data service.',
    terms_accepted_digest = '',
    terms_accepted_by = '',
    terms_accepted_at = null
where tenant_id = ores_utility_system_tenant_id_fn()
  and valid_to = ores_utility_infinity_timestamp_fn()
  and code = 'ustreasury'
  and terms_url <> 'https://fred.stlouisfed.org/docs/api/terms_of_use.html';

\echo '--- US Treasury Vendor Instruments and Mappings ---'
create temporary table t_treasury_inventory (
    provider_code text, id_scheme text, external_id text, field text, oresmd_uri text
) on commit drop;

insert into t_treasury_inventory (provider_code, id_scheme, external_id, field, oresmd_uri) values
    ('ustreasury', 'fred_cmt', 'DGS1MO', 'par_yield', 'oresmd://security/US-TREASURY?type=fixing&index=cmb&tenor=1M'),
    ('ustreasury', 'fred_cmt', 'DGS3MO', 'par_yield', 'oresmd://security/US-TREASURY?type=fixing&index=cmb&tenor=3M'),
    ('ustreasury', 'fred_cmt', 'DGS6MO', 'par_yield', 'oresmd://security/US-TREASURY?type=fixing&index=cmb&tenor=6M'),
    ('ustreasury', 'fred_cmt', 'DGS1', 'par_yield', 'oresmd://security/US-TREASURY?type=fixing&index=cmb&tenor=1Y'),
    ('ustreasury', 'fred_cmt', 'DGS2', 'par_yield', 'oresmd://security/US-TREASURY?type=fixing&index=cmb&tenor=2Y'),
    ('ustreasury', 'fred_cmt', 'DGS3', 'par_yield', 'oresmd://security/US-TREASURY?type=fixing&index=cmb&tenor=3Y'),
    ('ustreasury', 'fred_cmt', 'DGS5', 'par_yield', 'oresmd://security/US-TREASURY?type=fixing&index=cmb&tenor=5Y'),
    ('ustreasury', 'fred_cmt', 'DGS7', 'par_yield', 'oresmd://security/US-TREASURY?type=fixing&index=cmb&tenor=7Y'),
    ('ustreasury', 'fred_cmt', 'DGS10', 'par_yield', 'oresmd://security/US-TREASURY?type=fixing&index=cmb&tenor=10Y'),
    ('ustreasury', 'fred_cmt', 'DGS20', 'par_yield', 'oresmd://security/US-TREASURY?type=fixing&index=cmb&tenor=20Y'),
    ('ustreasury', 'fred_cmt', 'DGS30', 'par_yield', 'oresmd://security/US-TREASURY?type=fixing&index=cmb&tenor=30Y');

insert into ores_marketdata_market_data_vendor_instruments_tbl (
    id, tenant_id, version, provider_code, id_scheme, external_id, field, minted, deviation_note,
    modified_by, performed_by, change_reason_code, change_commentary
)
select md5(t.provider_code || '|' || t.id_scheme || '|' || t.external_id || '|' || t.field)::uuid,
       ores_utility_system_tenant_id_fn(), 0, t.provider_code, t.id_scheme, t.external_id, t.field,
       false, '', current_user, current_user, 'system.initial_load',
       'Initial population of the US Treasury vendor instruments'
from t_treasury_inventory t
where not exists (
    select 1 from ores_marketdata_market_data_vendor_instruments_tbl v
    where v.tenant_id = ores_utility_system_tenant_id_fn()
      and v.provider_code = t.provider_code
      and v.id_scheme = t.id_scheme
      and v.external_id = t.external_id
      and v.field = t.field
      and v.valid_to = ores_utility_infinity_timestamp_fn()
);

insert into ores_marketdata_market_data_mappings_tbl (
    id, tenant_id, version, vendor_instrument_id, oresmd_uri, effective_from,
    modified_by, performed_by, change_reason_code, change_commentary
)
select gen_random_uuid(), ores_utility_system_tenant_id_fn(), 0, v.id, t.oresmd_uri,
       timestamptz '2026-01-01 00:00:00+00', current_user, current_user, 'system.initial_load',
       'Initial population of the US Treasury mappings'
from t_treasury_inventory t
join ores_marketdata_market_data_vendor_instruments_tbl v
  on v.tenant_id = ores_utility_system_tenant_id_fn()
 and v.provider_code = t.provider_code
 and v.id_scheme = t.id_scheme
 and v.external_id = t.external_id
 and v.field = t.field
 and v.valid_to = ores_utility_infinity_timestamp_fn()
where not exists (
    select 1 from ores_marketdata_market_data_mappings_tbl m
    where m.tenant_id = ores_utility_system_tenant_id_fn()
      and m.vendor_instrument_id = v.id
      and m.valid_to = ores_utility_infinity_timestamp_fn()
);

\echo '--- US Treasury Session, Feed and Scopes ---'
insert into ores_marketdata_sessions_tbl (
    code, tenant_id, version, name, supplier_code, adapter_code, environment,
    endpoint, credential_ref, settings, enabled, description,
    modified_by, performed_by, change_reason_code, change_commentary
)
values
    ('ustreasury-par-yield', ores_utility_system_tenant_id_fn(), 0, 'US Treasury par yield curve',
     'fred', 'fred_cmt', 'production', 'https://fred.stlouisfed.org', '',
     '{"url":"https://fred.stlouisfed.org","backfill_days":13515,"poll_minutes":60}', true,
     'The session that reads the constant maturity rates of the US Treasury par yield curve from the Federal Reserve.',
     current_user, current_user, 'system.initial_load', 'Initial population of the US Treasury session')
on conflict (tenant_id, code)
where valid_to = ores_utility_infinity_timestamp_fn()
do nothing;

insert into ores_marketdata_feeds_tbl (
    id, tenant_id, version, name, publisher_code, session_code, service, provider_key,
    is_default, description, modified_by, performed_by, change_reason_code, change_commentary
)
values
    ('bd5ab74a-e8fc-5823-bfd9-921a10398d86', ores_utility_system_tenant_id_fn(), 0,
     'ustreasury-par-yield', 'ustreasury', 'ustreasury-par-yield', 'end_of_day', 'CMT', true,
     'Every term of the US Treasury par yield curve, read from the Fed''s constant maturity series by the official rates adapter.',
     current_user, current_user, 'system.initial_load', 'Initial population of the US Treasury feed')
on conflict (tenant_id, id)
where valid_to = ores_utility_infinity_timestamp_fn()
do nothing;

insert into ores_marketdata_feed_scopes_tbl (
    id, tenant_id, version, feed_id, asset_class, item, vendor_instrument_id,
    modified_by, performed_by, change_reason_code, change_commentary
)
select gen_random_uuid(), ores_utility_system_tenant_id_fn(), 0, f.id, 'bond',
       m.oresmd_uri, v.id,
       current_user, current_user, 'system.initial_load',
       'Initial population of the US Treasury scopes'
from t_treasury_inventory t
join ores_marketdata_feeds_tbl f
  on f.tenant_id = ores_utility_system_tenant_id_fn()
 and f.name = 'ustreasury-par-yield'
 and f.valid_to = ores_utility_infinity_timestamp_fn()
join ores_marketdata_market_data_vendor_instruments_tbl v
  on v.tenant_id = ores_utility_system_tenant_id_fn()
 and v.provider_code = t.provider_code
 and v.id_scheme = t.id_scheme
 and v.external_id = t.external_id
 and v.valid_to = ores_utility_infinity_timestamp_fn()
join ores_marketdata_market_data_mappings_tbl m
  on m.vendor_instrument_id = v.id
  and m.tenant_id = ores_utility_system_tenant_id_fn()
  and m.valid_to = ores_utility_infinity_timestamp_fn()
where not exists (
    select 1 from ores_marketdata_feed_scopes_tbl x
    where x.tenant_id = ores_utility_system_tenant_id_fn()
      and x.feed_id = f.id
      and x.item = m.oresmd_uri
      and x.valid_to = ores_utility_infinity_timestamp_fn()
);

\echo '--- Retire the scheme the Treasury''s own ids named ---'
/**
 * Retires the vendor instruments of the =treasury_par_yield= scheme.
 *
 * A database that read the curve from the Treasury's files still holds the instruments of that
 * scheme, and the mappings and scopes that point at them. The Fed states its own ids, so those
 * rows name a scheme no adapter serves, and the source reports every one of them unknown. They
 * are closed rather than deleted, so a second run finds nothing to close and the bitemporal
 * history keeps the reason.
 */
update ores_marketdata_feed_scopes_tbl s
set valid_to = clock_timestamp()
where s.tenant_id = ores_utility_system_tenant_id_fn()
  and s.valid_to = ores_utility_infinity_timestamp_fn()
  and exists (
      select 1 from ores_marketdata_market_data_vendor_instruments_tbl v
      where v.id = s.vendor_instrument_id
        and v.tenant_id = ores_utility_system_tenant_id_fn()
        and v.provider_code = 'ustreasury'
        and v.id_scheme = 'treasury_par_yield');

update ores_marketdata_market_data_mappings_tbl m
set valid_to = clock_timestamp()
where m.tenant_id = ores_utility_system_tenant_id_fn()
  and m.valid_to = ores_utility_infinity_timestamp_fn()
  and exists (
      select 1 from ores_marketdata_market_data_vendor_instruments_tbl v
      where v.id = m.vendor_instrument_id
        and v.tenant_id = ores_utility_system_tenant_id_fn()
        and v.provider_code = 'ustreasury'
        and v.id_scheme = 'treasury_par_yield');

update ores_marketdata_market_data_vendor_instruments_tbl v
set valid_to = clock_timestamp()
where v.tenant_id = ores_utility_system_tenant_id_fn()
  and v.provider_code = 'ustreasury'
  and v.id_scheme = 'treasury_par_yield'
  and v.valid_to = ores_utility_infinity_timestamp_fn();

\echo '--- US Treasury Subscription and Route of the System Party ---'
do $$
declare
    v_party uuid := ores_iam_account_parties_system_party_id_fn(ores_utility_system_tenant_id_fn());
begin
    if v_party is null then
        raise notice 'No system party yet: the US Treasury subscription waits for it';
        return;
    end if;

    insert into ores_marketdata_subscriptions_tbl (
        id, tenant_id, version, party_id, provider_code, display, non_display, derived,
        modified_by, performed_by, change_reason_code, change_commentary
    ) values (
        'f7d180a1-57c1-561b-926e-0a03682ead75', ores_utility_system_tenant_id_fn(), 0, v_party, 'ustreasury',
        true, true, true, current_user, current_user, 'system.initial_load',
        'The system party takes the US Treasury par yields for the curve calibration'
    ) on conflict do nothing;
    insert into ores_marketdata_routes_tbl (
        id, tenant_id, version, party_id, publisher_code, feed_id,
        modified_by, performed_by, change_reason_code, change_commentary
    ) values
(
        'd2f2b340-be66-5a7a-81d5-1dce7e19c23b', ores_utility_system_tenant_id_fn(), 0, v_party, 'ustreasury',
        'bd5ab74a-e8fc-5823-bfd9-921a10398d86',
        current_user, current_user, 'system.initial_load',
        'The system party reads the par yields from the US Treasury'
    )
    on conflict do nothing;
end $$;
