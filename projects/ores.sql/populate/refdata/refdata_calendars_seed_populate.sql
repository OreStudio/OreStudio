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
 * Calendars Seed Population Script
 *
 * Registers the refdata.calendars dataset and seeds its DQ artefact table
 * with the calendar set the platform adopts: the QuantLib calendars and
 * US.FOMC. The dataset is the one writer of ores_refdata_calendars_tbl:
 * the bring-up publishes this dataset into the system tenant, and no
 * populate script inserts the rows.
 *
 * Execution order: depends on refdata.calendar_types being registered
 * first (soft dependency only -- calendar_type/country_code are free-text
 * columns here, not FKs; the target table's own insert trigger validates
 * them once published).
 *
 * refdata.calendars also declares a *formal* dependency on iso.countries:
 * every row's country_code (including the ZZ sentinel for supranational
 * calendars like TARGET) must resolve against the target tenant's own
 * ores_refdata_countries_tbl at publish time -- see
 * ores_refdata_calendars_insert_fn(). Without this dependency edge, bundle
 * publish's dependency-graph resolution (publication_service::
 * resolve_publication_order()) has no way to know calendars must publish
 * after countries, and may order them either way.
 *
 * This script is idempotent.
 */

-- =============================================================================
-- Dataset Registration
-- =============================================================================

DO $$
BEGIN
    PERFORM ores_dq_datasets_upsert_fn(ores_utility_system_tenant_id_fn(),
        'refdata.calendars',
        'Calendar Reference Data',
        'Calendars',
        'Reference Data',
        'NONE',
        'Primary',
        'Actual',
        'Raw',
        'OreStudio Code Generation Methodology',
        'Calendars',
        'ORE/QuantLib calendar reference data: business-day/holiday calendars, financial-centre calendars, and central-bank meeting calendars.',
        'ORESTUDIO',
        'Seed data for the calendars Librarian bundle',
        current_date,
        'Internal Use Only',
        'calendars'
    );

    PERFORM ores_dq_dataset_dependencies_upsert_fn(ores_utility_system_tenant_id_fn(),
        'refdata.calendars',
        'iso.countries',
        'country_reference'
    );
END $$;

-- =============================================================================
-- Artefact Seed Data
-- =============================================================================

DO $$
declare
    v_dataset_id uuid;
    v_tenant_id uuid := ores_utility_system_tenant_id_fn();
    v_count integer := 0;
    v_flags_dataset_id uuid;
    v_eu_image_id uuid;
begin
    select id into v_dataset_id
    from ores_dq_datasets_tbl
    where tenant_id = v_tenant_id
      and code = 'refdata.calendars'
      and valid_to = ores_utility_infinity_timestamp_fn();

    if v_dataset_id is null then
        raise exception 'Dataset not found: refdata.calendars';
    end if;

    -- Clear existing rows for this dataset (idempotency)
    delete from ores_dq_calendars_artefact_tbl
    where dataset_id = v_dataset_id;

    insert into ores_dq_calendars_artefact_tbl (
        dataset_id, tenant_id, code, version, name, calendar_type, country_code,
        ore_name
    )
    values
        -- Supranational
        (v_dataset_id, v_tenant_id, 'TARGET', 0, 'TARGET (Euro area)', 'public_holiday', 'ZZ', 'TARGET'),
        (v_dataset_id, v_tenant_id, 'WeekendsOnly', 0, 'Weekends Only', 'public_holiday', 'ZZ', 'WeekendsOnly'),
        -- Single-market national calendars
        (v_dataset_id, v_tenant_id, 'Argentina', 0, 'Argentina', 'public_holiday', 'AR', 'ARS'),
        (v_dataset_id, v_tenant_id, 'Australia', 0, 'Australia', 'public_holiday', 'AU', 'Australia'),
        (v_dataset_id, v_tenant_id, 'Austria', 0, 'Austria', 'public_holiday', 'AT', 'Austria'),
        (v_dataset_id, v_tenant_id, 'Botswana', 0, 'Botswana', 'public_holiday', 'BW', 'BWP'),
        (v_dataset_id, v_tenant_id, 'Brazil', 0, 'Brazil', 'public_holiday', 'BR', 'BRL'),
        (v_dataset_id, v_tenant_id, 'Chile', 0, 'Chile', 'public_holiday', 'CL', 'CLP'),
        (v_dataset_id, v_tenant_id, 'CzechRepublic', 0, 'Czech Republic', 'public_holiday', 'CZ', 'CZK'),
        (v_dataset_id, v_tenant_id, 'Denmark', 0, 'Denmark', 'public_holiday', 'DK', 'Denmark'),
        (v_dataset_id, v_tenant_id, 'Finland', 0, 'Finland', 'public_holiday', 'FI', 'FI'),
        (v_dataset_id, v_tenant_id, 'France', 0, 'France', 'public_holiday', 'FR', null),
        (v_dataset_id, v_tenant_id, 'HongKong', 0, 'Hong Kong', 'public_holiday', 'HK', 'HKD'),
        (v_dataset_id, v_tenant_id, 'Hungary', 0, 'Hungary', 'public_holiday', 'HU', 'HUF'),
        (v_dataset_id, v_tenant_id, 'Iceland', 0, 'Iceland', 'public_holiday', 'IS', 'ISK'),
        (v_dataset_id, v_tenant_id, 'India', 0, 'India (National Stock Exchange)', 'financial_centre', 'IN', 'INR'),
        (v_dataset_id, v_tenant_id, 'Italy', 0, 'Italy', 'public_holiday', 'IT', 'IT'),
        (v_dataset_id, v_tenant_id, 'Japan', 0, 'Japan', 'public_holiday', 'JP', 'Japan'),
        (v_dataset_id, v_tenant_id, 'Mexico', 0, 'Mexico', 'public_holiday', 'MX', 'MXN'),
        (v_dataset_id, v_tenant_id, 'NewZealand', 0, 'New Zealand', 'public_holiday', 'NZ', 'NZD'),
        (v_dataset_id, v_tenant_id, 'Norway', 0, 'Norway', 'public_holiday', 'NO', 'Norway'),
        (v_dataset_id, v_tenant_id, 'Poland', 0, 'Poland', 'public_holiday', 'PL', 'PLN'),
        (v_dataset_id, v_tenant_id, 'Romania', 0, 'Romania', 'public_holiday', 'RO', 'RON'),
        (v_dataset_id, v_tenant_id, 'Russia', 0, 'Russia', 'public_holiday', 'RU', 'RUB'),
        (v_dataset_id, v_tenant_id, 'SaudiArabia', 0, 'Saudi Arabia', 'public_holiday', 'SA', 'SAR'),
        (v_dataset_id, v_tenant_id, 'Singapore', 0, 'Singapore', 'public_holiday', 'SG', 'SGD'),
        (v_dataset_id, v_tenant_id, 'Slovakia', 0, 'Slovakia', 'public_holiday', 'SK', null),
        (v_dataset_id, v_tenant_id, 'SouthAfrica', 0, 'South Africa', 'public_holiday', 'ZA', 'ZAR'),
        (v_dataset_id, v_tenant_id, 'Sweden', 0, 'Sweden', 'public_holiday', 'SE', 'Sweden'),
        (v_dataset_id, v_tenant_id, 'Switzerland', 0, 'Switzerland', 'public_holiday', 'CH', 'Switzerland'),
        (v_dataset_id, v_tenant_id, 'Taiwan', 0, 'Taiwan', 'public_holiday', 'TW', 'TWD'),
        (v_dataset_id, v_tenant_id, 'Thailand', 0, 'Thailand', 'public_holiday', 'TH', 'THB'),
        (v_dataset_id, v_tenant_id, 'Turkey', 0, 'Turkey', 'public_holiday', 'TR', 'TRY'),
        (v_dataset_id, v_tenant_id, 'Ukraine', 0, 'Ukraine', 'public_holiday', 'UA', 'UAH'),
        -- United States (Market enum)
        (v_dataset_id, v_tenant_id, 'UnitedStates.Settlement', 0, 'United States (Settlement)', 'public_holiday', 'US', 'USD'),
        (v_dataset_id, v_tenant_id, 'UnitedStates.NYSE', 0, 'United States (NYSE)', 'financial_centre', 'US', 'XNYS'),
        (v_dataset_id, v_tenant_id, 'UnitedStates.GovernmentBond', 0, 'United States (Government Bond)', 'financial_centre', 'US', 'US-GOV'),
        (v_dataset_id, v_tenant_id, 'UnitedStates.NERC', 0, 'United States (NERC)', 'financial_centre', 'US', 'US-NERC'),
        (v_dataset_id, v_tenant_id, 'UnitedStates.LiborImpact', 0, 'United States (Libor Impact)', 'financial_centre', 'US', 'US with Libor impact'),
        (v_dataset_id, v_tenant_id, 'UnitedStates.FederalReserve', 0, 'United States (Federal Reserve)', 'financial_centre', 'US', 'US-FED'),
        (v_dataset_id, v_tenant_id, 'UnitedStates.SOFR', 0, 'United States (SOFR)', 'financial_centre', 'US', 'US-SOFR'),
        -- United Kingdom (Market enum)
        (v_dataset_id, v_tenant_id, 'UnitedKingdom.Settlement', 0, 'United Kingdom (Settlement)', 'public_holiday', 'GB', 'GBP'),
        (v_dataset_id, v_tenant_id, 'UnitedKingdom.Exchange', 0, 'United Kingdom (Exchange)', 'financial_centre', 'GB', 'XLON'),
        (v_dataset_id, v_tenant_id, 'UnitedKingdom.Metals', 0, 'United Kingdom (Metals)', 'financial_centre', 'GB', 'XLME'),
        -- China (Market enum)
        (v_dataset_id, v_tenant_id, 'China.SSE', 0, 'China (Shanghai Stock Exchange)', 'financial_centre', 'CN', 'CNY'),
        (v_dataset_id, v_tenant_id, 'China.IB', 0, 'China (Interbank)', 'financial_centre', 'CN', 'CN-IB'),
        -- Germany (Market enum)
        (v_dataset_id, v_tenant_id, 'Germany.Settlement', 0, 'Germany (Settlement)', 'public_holiday', 'DE', 'DE'),
        (v_dataset_id, v_tenant_id, 'Germany.FrankfurtStockExchange', 0, 'Germany (Frankfurt Stock Exchange)', 'financial_centre', 'DE', 'XFRA'),
        (v_dataset_id, v_tenant_id, 'Germany.Xetra', 0, 'Germany (Xetra)', 'financial_centre', 'DE', 'XETR'),
        (v_dataset_id, v_tenant_id, 'Germany.Eurex', 0, 'Germany (Eurex)', 'financial_centre', 'DE', 'ECAG'),
        (v_dataset_id, v_tenant_id, 'Germany.Euwax', 0, 'Germany (Euwax)', 'financial_centre', 'DE', 'EUWA'),
        -- Canada (Market enum)
        (v_dataset_id, v_tenant_id, 'Canada.Settlement', 0, 'Canada (Settlement)', 'public_holiday', 'CA', 'CAD'),
        (v_dataset_id, v_tenant_id, 'Canada.TSX', 0, 'Canada (Toronto Stock Exchange)', 'financial_centre', 'CA', 'XTSE'),
        -- South Korea (Market enum)
        (v_dataset_id, v_tenant_id, 'SouthKorea.Settlement', 0, 'South Korea (Settlement)', 'public_holiday', 'KR', 'KRW'),
        (v_dataset_id, v_tenant_id, 'SouthKorea.KRX', 0, 'South Korea (Korea Exchange)', 'financial_centre', 'KR', 'XKRX'),
        -- Indonesia (Market enum)
        (v_dataset_id, v_tenant_id, 'Indonesia.BEJ', 0, 'Indonesia (Jakarta SE, legacy BEJ)', 'financial_centre', 'ID', 'IDR'),
        (v_dataset_id, v_tenant_id, 'Indonesia.JSX', 0, 'Indonesia (Jakarta SE, legacy JSX)', 'financial_centre', 'ID', 'XJKT'),
        (v_dataset_id, v_tenant_id, 'Indonesia.IDX', 0, 'Indonesia (Indonesia Stock Exchange)', 'financial_centre', 'ID', 'IDR'),
        -- Israel (Market enum)
        (v_dataset_id, v_tenant_id, 'Israel.Settlement', 0, 'Israel (Settlement)', 'public_holiday', 'IL', 'ILS'),
        (v_dataset_id, v_tenant_id, 'Israel.TASE', 0, 'Israel (Tel-Aviv Stock Exchange)', 'financial_centre', 'IL', 'ILS'),
        (v_dataset_id, v_tenant_id, 'Israel.Telbor', 0, 'Israel (Telbor fixing)', 'financial_centre', 'IL', 'Telbor'),
        -- Calendars ORE builds from QuantExt or from its own amendments. The
        -- platform seeds no holidays for them yet, so their holidays are the
        -- ones ORE holds.
        (v_dataset_id, v_tenant_id, 'CME', 0, 'CME Group exchanges', 'financial_centre', 'US', 'CME'),
        (v_dataset_id, v_tenant_id, 'ICE.FuturesUS', 0, 'ICE Futures U.S.', 'financial_centre', 'US', 'ICE_FuturesUS'),
        (v_dataset_id, v_tenant_id, 'ICE.FuturesUS_1', 0, 'ICE Futures U.S. (variant 1)', 'financial_centre', 'US', 'ICE_FuturesUS_1'),
        (v_dataset_id, v_tenant_id, 'ICE.FuturesEU', 0, 'ICE Futures Europe', 'financial_centre', 'GB', 'ICE_FuturesEU'),
        (v_dataset_id, v_tenant_id, 'Colombia', 0, 'Colombia', 'public_holiday', 'CO', 'COP'),
        (v_dataset_id, v_tenant_id, 'Malaysia', 0, 'Malaysia', 'public_holiday', 'MY', 'MYR'),
        (v_dataset_id, v_tenant_id, 'Mauritius', 0, 'Mauritius', 'public_holiday', 'MU', 'MUR'),
        (v_dataset_id, v_tenant_id, 'Philippines', 0, 'Philippines', 'public_holiday', 'PH', 'PHP'),
        (v_dataset_id, v_tenant_id, 'UnitedArabEmirates', 0, 'United Arab Emirates', 'public_holiday', 'AE', 'AED'),
        (v_dataset_id, v_tenant_id, 'IslamicWeekendsOnly', 0, 'Islamic Weekends Only (Friday and Saturday)', 'public_holiday', 'ZZ', 'IslamicWeekendsOnly'),
        -- ORE-native calendars: the FOMC meeting calendar, whose meeting
        -- dates the refdata.calendar_events dataset publishes
        (v_dataset_id, v_tenant_id, 'US.FOMC', 0, 'US Federal Reserve (FOMC meeting calendar)', 'central_bank_meeting', 'US', null);
    get diagnostics v_count = row_count;


    -- A supranational calendar has no country to take a flag from, so the
    -- publish reads the image stored here. TARGET carries the European Union
    -- flag, the one the euro carries; the national calendars take their
    -- country's flag on the screen and carry none here.
    select id into v_flags_dataset_id
    from ores_dq_datasets_tbl
    where name = 'Country Flag Images'
      and subject_area_name = 'Country Flags'
      and domain_name = 'Reference Data'
      and valid_to = ores_utility_infinity_timestamp_fn();

    if v_flags_dataset_id is not null then
        select image_id into v_eu_image_id
        from ores_dq_images_artefact_tbl
        where dataset_id = v_flags_dataset_id
          and key = 'eu';
    end if;

    if v_eu_image_id is null then
        raise warning 'Flag image (eu) not found - TARGET will have no flag';
    else
        update ores_dq_calendars_artefact_tbl
        set image_id = v_eu_image_id
        where dataset_id = v_dataset_id
          and code = 'TARGET';
    end if;


    raise debug 'Successfully populated % calendars for dataset: refdata.calendars', v_count;
end $$;

-- =============================================================================
-- Summary
-- =============================================================================

\echo ''
\echo '--- DQ Calendars Summary ---'

select 'Total DQ Calendars' as metric, count(*) as count
from ores_dq_calendars_artefact_tbl;
