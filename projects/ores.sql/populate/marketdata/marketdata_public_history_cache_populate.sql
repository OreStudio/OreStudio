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
 * Public History Cache Population Script
 *
 * Registers the datasets that carry the public fixings history cached through
 * Frankfurter, the Bank of Canada's Valet API and the Federal Reserve's series
 * of the US Treasury's par yields, one dataset for each publisher, and the
 * bundle they join. No answer is seeded here: each publisher's answers come
 * from the snapshot tools/pack_public_history.py writes, and the official
 * adapter replays them through its own parser and the ingest, so no copy of a
 * cache ever writes a fixing.
 *
 * The values are cached copies held to spare the publishers' API calls. They
 * are not published onward and they are not redistributed; a bundle that
 * carries them is read only where the publishers' terms have been accepted:
 * the read of a cache's answers is refused until they are.
 *
 * This script is idempotent.
 */

-- =============================================================================
-- Methodology Registration
-- =============================================================================

DO $$
BEGIN
    PERFORM ores_dq_methodologies_upsert_fn(ores_utility_system_tenant_id_fn(),
        'European Central Bank reference rates via Frankfurter',
        'The European Central Bank''s published daily euro reference rates, as Frankfurter republishes them. The values are the publisher''s own, cached so that an environment reads them once instead of asking for the same years on every run.',
        'ECB euro reference rates (https://www.ecb.europa.eu/stats/policy_and_exchange_rates/euro_reference_exchange_rates/html/index.en.html), read through https://api.frankfurter.dev/v2/providers/ecb/rates with base EUR',
        'One value per currency and business day, in the order the publisher states them.'
    );

    PERFORM ores_dq_methodologies_upsert_fn(ores_utility_system_tenant_id_fn(),
        'International Monetary Fund exchange rates via Frankfurter',
        'The International Monetary Fund''s published exchange rates, as Frankfurter republishes them. The values are the publisher''s own, cached so that an environment reads them once instead of asking for the same years on every run.',
        'IMF representative exchange rates (https://www.imf.org/external/np/fin/ert/GUI/Pages/CountryDataBase.aspx), read through https://api.frankfurter.dev/v2/providers/imf/rates with base USD',
        'One value per currency and business day, in the order the publisher states them.'
    );

    PERFORM ores_dq_methodologies_upsert_fn(ores_utility_system_tenant_id_fn(),
        'Bank of Canada exchange rates via Valet',
        'The Bank of Canada''s published daily exchange rates, as its Valet API states them, each in the pair the Bank names. The answers are the publisher''s own, cached so that an environment reads them once instead of asking for the same years on every run.',
        'Bank of Canada daily exchange rates (https://www.bankofcanada.ca/rates/exchange/daily-exchange-rates/), read through https://www.bankofcanada.ca/valet/observations/<the series of the boc-fx source>/json',
        'One value per currency and business day, in the order the publisher states them.'
    );

    PERFORM ores_dq_methodologies_upsert_fn(ores_utility_system_tenant_id_fn(),
        'Central Bank of the Republic of Türkiye exchange rates via Frankfurter',
        'The Central Bank of the Republic of Türkiye''s published exchange rates, as Frankfurter republishes them. The values are the publisher''s own, cached so that an environment reads them once instead of asking for the same years on every run.',
        'TCMB indicative forex rates (https://evds2.tcmb.gov.tr/), read through https://api.frankfurter.dev/v2/providers/tcmb/rates with base TRY',
        'One value per currency and business day, in the order the publisher states them.'
    );

    PERFORM ores_dq_methodologies_upsert_fn(ores_utility_system_tenant_id_fn(),
        'US Treasury par yields via the Federal Reserve',
        'The US Treasury''s daily constant maturity par yields, as the Federal Reserve Economic Data service states them, one series a term. The answer is the supplier''s own, cached so that an environment reads it once instead of asking for the same years on every run.',
        'Daily Treasury par yield curve rates (https://home.treasury.gov/resource-center/data-chart-center/interest-rates), read through https://fred.stlouisfed.org/graph/fredgraph.csv for the series of the ustreasury-par-yield source',
        'One value per term and business day, in percent, in the order the supplier states them.'
    );
END $$;

-- =============================================================================
-- Catalog and Subject Area Registration
-- =============================================================================

DO $$
BEGIN
    PERFORM ores_dq_catalogs_upsert_fn(ores_utility_system_tenant_id_fn(),
        'Public History Cache',
        'Public fixings history cached from its publishers so that an environment replays it instead of reading the same years on every run.',
        'OreStudio Development Team'
    );

    PERFORM ores_dq_subject_areas_upsert_fn(ores_utility_system_tenant_id_fn(),
        'Market Data',
        'Public History',
        'The public fixings history cached from its publishers.'
    );
END $$;

-- =============================================================================
-- Dataset Registration
-- =============================================================================

-- The as_of_date each dataset is registered with below is a placeholder: the
-- horizon these datasets publish is read from the rows they describe, by
-- marketdata_public_history_horizon_populate.sql, which runs once the
-- publishers' artefact files have written them. A cache that states a horizon
-- no row reaches back to is the state that page exists to prevent, so the
-- value here is never the last word.

DO $$
BEGIN
    PERFORM ores_dq_datasets_upsert_fn(ores_utility_system_tenant_id_fn(),
        'marketdata.public_history_ecb',
        'Public History Cache',
        'Public History',
        'Market Data',
        'NONE',
        'Primary',
        'Actual',
        'Raw',
        'European Central Bank reference rates via Frankfurter',
        'Public History: ECB',
        'The public fixings history of the European Central Bank that Frankfurter republishes, kept as the publisher sent its answers, so that an environment replays them instead of reading them from the publisher again.',
        'FRANKFURTER',
        'Cached values only: they spare the publisher''s API calls and are not published onward. Reading them requires the publisher''s terms to be accepted.',
        date '2026-12-02',
        null,
        'cached_answers'
    );

    PERFORM ores_dq_datasets_upsert_fn(ores_utility_system_tenant_id_fn(),
        'marketdata.public_history_imf',
        'Public History Cache',
        'Public History',
        'Market Data',
        'NONE',
        'Primary',
        'Actual',
        'Raw',
        'International Monetary Fund exchange rates via Frankfurter',
        'Public History: IMF',
        'The public fixings history of the International Monetary Fund that Frankfurter republishes, kept as the publisher sent its answers, so that an environment replays them instead of reading them from the publisher again.',
        'FRANKFURTER',
        'Cached values only: they spare the publisher''s API calls and are not published onward. Reading them requires the publisher''s terms to be accepted.',
        date '2026-12-02',
        null,
        'cached_answers'
    );

    PERFORM ores_dq_datasets_upsert_fn(ores_utility_system_tenant_id_fn(),
        'marketdata.public_history_boc',
        'Public History Cache',
        'Public History',
        'Market Data',
        'NONE',
        'Primary',
        'Actual',
        'Raw',
        'Bank of Canada exchange rates via Valet',
        'Public History: BoC',
        'The Bank of Canada''s answers from its Valet API, kept as the Bank sent them, so that an environment replays them instead of reading them from the publisher again.',
        'BOC_VALET',
        'Cached values only: they spare the publisher''s API calls and are not published onward. Reading them requires the publisher''s terms to be accepted.',
        date '2026-12-02',
        null,
        'cached_answers'
    );

    PERFORM ores_dq_datasets_upsert_fn(ores_utility_system_tenant_id_fn(),
        'marketdata.public_history_tcmb',
        'Public History Cache',
        'Public History',
        'Market Data',
        'NONE',
        'Primary',
        'Actual',
        'Raw',
        'Central Bank of the Republic of Türkiye exchange rates via Frankfurter',
        'Public History: TCMB',
        'The public fixings history of the Central Bank of the Republic of Türkiye that Frankfurter republishes, kept as the publisher sent its answers, so that an environment replays them instead of reading them from the publisher again.',
        'FRANKFURTER',
        'Cached values only: they spare the publisher''s API calls and are not published onward. Reading them requires the publisher''s terms to be accepted.',
        date '2026-12-02',
        null,
        'cached_answers'
    );

    PERFORM ores_dq_datasets_upsert_fn(ores_utility_system_tenant_id_fn(),
        'marketdata.public_history_ustreasury',
        'Public History Cache',
        'Public History',
        'Market Data',
        'NONE',
        'Primary',
        'Actual',
        'Raw',
        'US Treasury par yields via the Federal Reserve',
        'Public History: US Treasury',
        'The Federal Reserve''s answer for the US Treasury''s par yield curve, kept as the Fed sent it, so that an environment replays it instead of reading it from the supplier again.',
        'FRED',
        'Cached values only: they spare the publisher''s API calls and are not published onward. Reading them requires the publisher''s terms to be accepted.',
        date '2026-12-02',
        null,
        'cached_answers'
    );
END $$;

-- =============================================================================
-- Licence Links
--
-- Each dataset names the licence of the publisher whose values it carries. The
-- link is what the read of a cache checks; the free-text licence_info below is derived
-- from it rather than stated twice, so the two cannot disagree.
-- =============================================================================

insert into ores_dq_dataset_licences_tbl (
    tenant_id, licence_code, dataset_code, display_order, version,
    modified_by, performed_by, change_reason_code, change_commentary)
values
    (ores_utility_system_tenant_id_fn(), 'ecb', 'marketdata.public_history_ecb', 1, 0,
     current_user, current_user, 'system.initial_load', 'Initial population of the cache licence links'),
    (ores_utility_system_tenant_id_fn(), 'imf', 'marketdata.public_history_imf', 1, 0,
     current_user, current_user, 'system.initial_load', 'Initial population of the cache licence links'),
    (ores_utility_system_tenant_id_fn(), 'boc', 'marketdata.public_history_boc', 1, 0,
     current_user, current_user, 'system.initial_load', 'Initial population of the cache licence links'),
    (ores_utility_system_tenant_id_fn(), 'tcmb', 'marketdata.public_history_tcmb', 1, 0,
     current_user, current_user, 'system.initial_load', 'Initial population of the cache licence links'),
    (ores_utility_system_tenant_id_fn(), 'ustreasury', 'marketdata.public_history_ustreasury', 1, 0,
     current_user, current_user, 'system.initial_load', 'Initial population of the cache licence links')
on conflict (tenant_id, licence_code, dataset_code)
where valid_to = ores_utility_infinity_timestamp_fn()
do nothing;

update ores_dq_datasets_tbl d
set license_info = 'Licence: ' || l.name || ' (' || l.code || '). Terms: ' || l.terms_url
        || '. Cached to spare the publisher''s API calls and not published onward.'
from ores_dq_dataset_licences_tbl dl
join ores_dq_licences_tbl l
  on l.code = dl.licence_code
 and l.valid_to = ores_utility_infinity_timestamp_fn()
where dl.dataset_code = d.code
  and dl.valid_to = ores_utility_infinity_timestamp_fn()
  and d.tenant_id = ores_utility_system_tenant_id_fn()
  and d.valid_to = ores_utility_infinity_timestamp_fn()
  and d.code in ('marketdata.public_history_ecb', 'marketdata.public_history_imf',
                 'marketdata.public_history_boc', 'marketdata.public_history_tcmb',
                 'marketdata.public_history_ustreasury');

-- =============================================================================
-- Bundle Registration
--
-- The bundle groups the cached publishers so their licences are credited
-- together. Its members name no target, so nothing installs it: the official
-- adapter reads each member's answers, after the publisher's terms have been
-- accepted.
-- =============================================================================

DO $$
BEGIN
    PERFORM ores_dq_dataset_bundles_upsert_fn(ores_utility_system_tenant_id_fn(),
        'historical_frankfurter_cached',
        'Historical Frankfurter Cached',
        'tenant',
        'The publishers'' answers the official adapter replays instead of asking for the same years again, kept to spare their API calls. They are not published onward, and a member is read only where its publisher''s terms have been accepted.'
    );

    PERFORM ores_dq_dataset_bundle_members_upsert_fn(ores_utility_system_tenant_id_fn(),
        'historical_frankfurter_cached', 'marketdata.public_history_ecb', 1, false);
    PERFORM ores_dq_dataset_bundle_members_upsert_fn(ores_utility_system_tenant_id_fn(),
        'historical_frankfurter_cached', 'marketdata.public_history_imf', 2, false);
    PERFORM ores_dq_dataset_bundle_members_upsert_fn(ores_utility_system_tenant_id_fn(),
        'historical_frankfurter_cached', 'marketdata.public_history_boc', 3, false);
    PERFORM ores_dq_dataset_bundle_members_upsert_fn(ores_utility_system_tenant_id_fn(),
        'historical_frankfurter_cached', 'marketdata.public_history_tcmb', 4, false);
    PERFORM ores_dq_dataset_bundle_members_upsert_fn(ores_utility_system_tenant_id_fn(),
        'historical_frankfurter_cached', 'marketdata.public_history_ustreasury', 5, false);
END $$;
