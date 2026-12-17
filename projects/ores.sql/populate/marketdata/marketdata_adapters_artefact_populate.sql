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
 * Market Data Adapters DQ Dataset
 *
 * Registers the marketdata.adapters dataset and stages the adapter modules the
 * release provides. An adapter is code; a person configures a session of it and
 * then the feeds that come off the session. The dataset is a member of the
 * system_core bundle, so the system provisioning step publishes it into the
 * system tenant through ores_marketdata_publish_adapters_from_dq_fn. Every
 * tenant reads the rows and only the system tenant writes them.
 *
 * This script is idempotent: it replaces the dataset's artefact rows.
 */

\echo '--- DQ Dataset: Market Data Adapters ---'

DO $$
BEGIN
    PERFORM ores_dq_datasets_upsert_fn(ores_utility_system_tenant_id_fn(),
        'marketdata.adapters',
        'Market Data',
        'Connectivity',
        'Reference Data',
        'NONE',
        'Primary',
        'Actual',
        'Raw',
        'OreStudio Code Generation Methodology',
        'Market Data Adapters',
        'The adapter modules the release defines: the code that reads a supplier service, the asset classes and services it can serve, and the configuration a session of it must state. A row is a definition; whether this installation has the module is what its announce confirms. The release defines three: Frankfurter for public daily rates, the synthetic simulator, and the derived source of FX volatility quotes.',
        'ORESTUDIO',
        'The adapter catalogue a session is configured from',
        current_date,
        'Internal Use Only',
        'adapters'
    );
END $$;

\echo '--- DQ Artefact: Market Data Adapters ---'

do $$
declare
    v_dataset_id uuid;
begin
    select id into v_dataset_id
    from ores_dq_datasets_tbl
    where code = 'marketdata.adapters'
      and valid_to = ores_utility_infinity_timestamp_fn();

    if v_dataset_id is null then
        raise exception 'Dataset marketdata.adapters not found.';
    end if;

    delete from ores_dq_adapters_artefact_tbl
    where dataset_id = v_dataset_id;

    insert into ores_dq_adapters_artefact_tbl (
        dataset_id, tenant_id, code, version, name, module_version, description,
        process, asset_classes, services, configuration_schema, display_order
    ) values
        (v_dataset_id, ores_utility_system_tenant_id_fn(), 'frankfurter', 0,
         'Frankfurter', '0.0.29',
         'Reads the daily rates Frankfurter serves and sends them as fixings.',
         'ores.marketdata.official', 'fx', 'end_of_day,reference',
         '{"url":{"type":"url","required":false,"default":"https://api.frankfurter.dev"},"backfill_days":{"type":"int","required":false,"default":400},"poll_minutes":{"type":"int","required":false,"default":60}}',
         10),
        (v_dataset_id, ores_utility_system_tenant_id_fn(), 'nyfed', 0,
         'New York Fed', '0.0.29',
         'Reads the reference rates of the New York Fed markets API and sends them as fixings.',
         'ores.marketdata.official', 'ir', 'end_of_day,reference',
         '{"url":{"type":"url","required":false,"default":"https://markets.newyorkfed.org"},"backfill_days":{"type":"int","required":false,"default":400},"poll_minutes":{"type":"int","required":false,"default":60}}',
         11),
        (v_dataset_id, ores_utility_system_tenant_id_fn(), 'ecb_portal', 0,
         'ECB Data Portal', '0.0.29',
         'Reads a series of the ECB Data Portal and sends its observations as fixings.',
         'ores.marketdata.official', 'ir', 'end_of_day,reference',
         '{"url":{"type":"url","required":false,"default":"https://data-api.ecb.europa.eu"},"backfill_days":{"type":"int","required":false,"default":400},"poll_minutes":{"type":"int","required":false,"default":60}}',
         12),
        (v_dataset_id, ores_utility_system_tenant_id_fn(), 'boe_iadb', 0,
         'Bank of England database', '0.0.29',
         'Reads a series of the Bank of England statistical database and sends its values as fixings.',
         'ores.marketdata.official', 'ir', 'end_of_day,reference',
         '{"url":{"type":"url","required":false,"default":"https://www.bankofengland.co.uk"},"backfill_days":{"type":"int","required":false,"default":400},"poll_minutes":{"type":"int","required":false,"default":60}}',
         13),
        (v_dataset_id, ores_utility_system_tenant_id_fn(), 'boc_valet', 0,
         'Bank of Canada Valet', '0.0.29',
         'Reads a series of the Bank of Canada Valet API and sends its observations as fixings.',
         'ores.marketdata.official', 'ir', 'end_of_day,reference',
         '{"url":{"type":"url","required":false,"default":"https://www.bankofcanada.ca"},"backfill_days":{"type":"int","required":false,"default":400},"poll_minutes":{"type":"int","required":false,"default":60}}',
         14),
        (v_dataset_id, ores_utility_system_tenant_id_fn(), 'boc_valet_fx', 0,
         'Bank of Canada Valet exchange rates', '0.0.29',
         'Reads one or more exchange rate series of the Bank of Canada Valet API and sends each rate under the pair the Bank states.',
         'ores.marketdata.official', 'fx', 'end_of_day,reference',
         '{"url":{"type":"url","required":false,"default":"https://www.bankofcanada.ca"},"backfill_days":{"type":"int","required":false,"default":400},"poll_minutes":{"type":"int","required":false,"default":60}}',
         16),
        (v_dataset_id, ores_utility_system_tenant_id_fn(), 'boj_stat', 0,
         'Bank of Japan time-series statistics', '0.0.29',
         'Reads a series of the Bank of Japan time-series API and sends its values as fixings.',
         'ores.marketdata.official', 'ir', 'end_of_day,reference',
         '{"url":{"type":"url","required":false,"default":"https://www.stat-search.boj.or.jp"},"backfill_days":{"type":"int","required":false,"default":400},"poll_minutes":{"type":"int","required":false,"default":60}}',
         15),
        (v_dataset_id, ores_utility_system_tenant_id_fn(), 'nb_sdmx', 0,
         'Norges Bank SDMX', '0.0.29',
         'Reads a series of the Norges Bank SDMX API and sends its observations as fixings.',
         'ores.marketdata.official', 'ir', 'end_of_day,reference',
         '{"url":{"type":"url","required":false,"default":"https://data.norges-bank.no"},"backfill_days":{"type":"int","required":false,"default":400},"poll_minutes":{"type":"int","required":false,"default":60}}',
         16),
        (v_dataset_id, ores_utility_system_tenant_id_fn(), 'riksbank_swestr', 0,
         'Riksbank SWESTR', '0.0.29',
         'Reads a series of the Riksbank SWESTR API and sends its rates as fixings.',
         'ores.marketdata.official', 'ir', 'end_of_day,reference',
         '{"url":{"type":"url","required":false,"default":"https://api.riksbank.se"},"backfill_days":{"type":"int","required":false,"default":400},"poll_minutes":{"type":"int","required":false,"default":60}}',
         17),
        (v_dataset_id, ores_utility_system_tenant_id_fn(), 'rba_table', 0,
         'RBA statistical tables', '0.0.29',
         'Reads a series of an RBA statistical table and sends its rates as fixings.',
         'ores.marketdata.official', 'ir', 'end_of_day,reference',
         '{"url":{"type":"url","required":false,"default":"https://www.rba.gov.au"},"backfill_days":{"type":"int","required":false,"default":400},"poll_minutes":{"type":"int","required":false,"default":60}}',
         18),
        (v_dataset_id, ores_utility_system_tenant_id_fn(), 'bcb_sgs', 0,
         'BCB SGS', '0.0.29',
         'Reads a series of the Banco Central do Brasil SGS API and sends its rates as fixings.',
         'ores.marketdata.official', 'ir', 'end_of_day,reference',
         '{"url":{"type":"url","required":false,"default":"https://api.bcb.gov.br"},"backfill_days":{"type":"int","required":false,"default":400},"poll_minutes":{"type":"int","required":false,"default":60}}',
         19),
        (v_dataset_id, ores_utility_system_tenant_id_fn(), 'banxico_sie', 0,
         'Banxico SIE', '0.0.29',
         'Reads a series of the Banco de Mexico SIE API and sends its rates as fixings.',
         'ores.marketdata.official', 'ir', 'end_of_day,reference',
         '{"url":{"type":"url","required":false,"default":"https://www.banxico.org.mx"},"backfill_days":{"type":"int","required":false,"default":400},"poll_minutes":{"type":"int","required":false,"default":60}}',
         20),
        (v_dataset_id, ores_utility_system_tenant_id_fn(), 'bcch_bde', 0,
         'BCCh BDE', '0.0.29',
         'Reads a series of the Banco Central de Chile BDE web service and sends its rates as fixings.',
         'ores.marketdata.official', 'ir', 'end_of_day,reference',
         '{"url":{"type":"url","required":false,"default":"https://si3.bcentral.cl"},"backfill_days":{"type":"int","required":false,"default":400},"poll_minutes":{"type":"int","required":false,"default":60}}',
         21),
        (v_dataset_id, ores_utility_system_tenant_id_fn(), 'cnb_czeonia', 0,
         'CNB CZEONIA', '0.0.29',
         'Reads CZEONIA from the yearly files of the Czech National Bank and sends its rates as fixings.',
         'ores.marketdata.official', 'ir', 'end_of_day,reference',
         '{"url":{"type":"url","required":false,"default":"https://www.cnb.cz"},"backfill_days":{"type":"int","required":false,"default":400},"poll_minutes":{"type":"int","required":false,"default":60}}',
         22),
        (v_dataset_id, ores_utility_system_tenant_id_fn(), 'mas_dir', 0,
         'MAS domestic interest rates', '0.0.29',
         'Reads SORA from the domestic interest rates page of the Monetary Authority of Singapore and sends its rates as fixings.',
         'ores.marketdata.official', 'ir', 'end_of_day,reference',
         '{"url":{"type":"url","required":false,"default":"https://eservices.mas.gov.sg"},"backfill_days":{"type":"int","required":false,"default":400},"poll_minutes":{"type":"int","required":false,"default":60}}',
         23),
        (v_dataset_id, ores_utility_system_tenant_id_fn(), 'treasury_par_yield', 0,
         'US Treasury par yield curve', '0.0.31',
         'Reads every term of the US Treasury''s daily par yield curve and sends each yield as a constant maturity bond fixing.',
         'ores.marketdata.official', 'ir', 'end_of_day,reference',
         '{"url":{"type":"url","required":false,"default":"https://home.treasury.gov"},"format":{"type":"string","required":false,"default":"csv"},"backfill_days":{"type":"int","required":false,"default":3650},"poll_minutes":{"type":"int","required":false,"default":60}}',
         24),
        (v_dataset_id, ores_utility_system_tenant_id_fn(), 'fred_cmt', 0,
         'Federal Reserve constant maturity rates', '0.0.31',
         'Reads the daily Treasury constant maturity rates the Federal Reserve states and sends each rate as a constant maturity bond fixing.',
         'ores.marketdata.official', 'ir', 'end_of_day,reference',
         '{"url":{"type":"url","required":false,"default":"https://fred.stlouisfed.org"},"backfill_days":{"type":"int","required":false,"default":13515},"poll_minutes":{"type":"int","required":false,"default":60}}',
         25),
        (v_dataset_id, ores_utility_system_tenant_id_fn(), 'synthetic', 0,
         'Synthetic simulator', '0.0.29',
         'Runs the synthetic generators the runner authors and sends their ticks.',
         'ores.synthetic.service', 'fx,ir', 'real_time', '{}',
         20),
        (v_dataset_id, ores_utility_system_tenant_id_fn(), 'derived', 0,
         'Derived FX volatility', '0.0.29',
         'Infers the ATM, risk reversal and butterfly quotes of FX pairs from their stored fixings, once a day.',
         'ores.synthetic.service', 'fx', 'end_of_day', '{}',
         30);
end $$;

-- Summary
select 'dq_adapters_artefact' as entity, count(*) as count
from ores_dq_adapters_artefact_tbl;
