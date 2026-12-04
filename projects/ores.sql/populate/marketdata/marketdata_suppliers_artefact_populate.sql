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
 * Market Data Suppliers DQ Dataset
 *
 * Registers the marketdata.suppliers dataset and stages the delivery parties a
 * session connects to. A supplier is not the publisher: Frankfurter delivers
 * the ECB's data, and the ECB is the publisher. The dataset is a member of the
 * system_core bundle, so the system provisioning step publishes it into the
 * system tenant through ores_marketdata_publish_suppliers_from_dq_fn. Every
 * tenant reads the rows and only the system tenant writes them.
 *
 * This script is idempotent: it replaces the dataset's artefact rows.
 */

\echo '--- DQ Dataset: Market Data Suppliers ---'

DO $$
BEGIN
    PERFORM ores_dq_datasets_upsert_fn(ores_utility_system_tenant_id_fn(),
        'marketdata.suppliers',
        'Market Data',
        'Connectivity',
        'Reference Data',
        'NONE',
        'Primary',
        'Actual',
        'Raw',
        'OreStudio Code Generation Methodology',
        'Market Data Suppliers',
        'The delivery parties a session connects to. The release holds two: Frankfurter, an aggregator that delivers many publishers'' daily rates, and the platform''s own simulator. A supplier is where the data comes from, not who owns it.',
        'ORESTUDIO',
        'The supplier catalogue a session is configured against',
        current_date,
        'Internal Use Only',
        'suppliers'
    );
END $$;

\echo '--- DQ Artefact: Market Data Suppliers ---'

do $$
declare
    v_dataset_id uuid;
begin
    select id into v_dataset_id
    from ores_dq_datasets_tbl
    where code = 'marketdata.suppliers'
      and valid_to = ores_utility_infinity_timestamp_fn();

    if v_dataset_id is null then
        raise exception 'Dataset marketdata.suppliers not found.';
    end if;

    delete from ores_dq_suppliers_artefact_tbl
    where dataset_id = v_dataset_id;

    insert into ores_dq_suppliers_artefact_tbl (
        dataset_id, tenant_id, code, version, name, kind, description,
        contract_reference, support, display_order
    ) values
        (v_dataset_id, ores_utility_system_tenant_id_fn(), 'frankfurter', 0,
         'Frankfurter', 'aggregator',
         'An open service that republishes many publishers'' daily rates over one endpoint.',
         '', 'community', 10),
        (v_dataset_id, ores_utility_system_tenant_id_fn(), 'nyfed', 0,
         'Federal Reserve Bank of New York', 'authority',
         'The administrator of SOFR, which publishes its reference rates through its markets API.',
         '', 'public', 11),
        (v_dataset_id, ores_utility_system_tenant_id_fn(), 'ecb', 0,
         'European Central Bank', 'authority',
         'The administrator of €STR, which publishes its statistics through the ECB Data Portal.',
         '', 'public', 12),
        (v_dataset_id, ores_utility_system_tenant_id_fn(), 'boe', 0,
         'Bank of England', 'authority',
         'The administrator of SONIA, which publishes it through its statistical database.',
         '', 'public', 13),
        (v_dataset_id, ores_utility_system_tenant_id_fn(), 'boc', 0,
         'Bank of Canada', 'authority',
         'The administrator of CORRA, which publishes it through its Valet API.',
         '', 'public', 14),
        (v_dataset_id, ores_utility_system_tenant_id_fn(), 'boj', 0,
         'Bank of Japan', 'authority',
         'The administrator of the uncollateralised overnight call rate (TONA), which publishes it through its time-series statistics API.',
         '', 'public', 15),
        (v_dataset_id, ores_utility_system_tenant_id_fn(), 'norgesbank', 0,
         'Norges Bank', 'authority',
         'The administrator of NOWA, which publishes it through its SDMX API.',
         '', 'public', 16),
        (v_dataset_id, ores_utility_system_tenant_id_fn(), 'riksbank', 0,
         'Sveriges Riksbank', 'authority',
         'The administrator of SWESTR, which publishes it through its SWESTR API.',
         '', 'public', 17),
        (v_dataset_id, ores_utility_system_tenant_id_fn(), 'rba', 0,
         'Reserve Bank of Australia', 'authority',
         'The administrator of AONIA, which publishes it in its statistical table F1.',
         '', 'public', 18),
        (v_dataset_id, ores_utility_system_tenant_id_fn(), 'bcb', 0,
         'Banco Central do Brasil', 'authority',
         'The publisher of the CDI, which B3 computes, through its SGS API.',
         '', 'public', 19),
        (v_dataset_id, ores_utility_system_tenant_id_fn(), 'banxico', 0,
         'Banco de Mexico', 'authority',
         'The publisher of the TIIE de Fondeo, through its SIE API.',
         '', 'public', 20),
        (v_dataset_id, ores_utility_system_tenant_id_fn(), 'bcch', 0,
         'Banco Central de Chile', 'authority',
         'The publisher of the average overnight interbank rate, on which the Camara index is built, through its BDE web service.',
         '', 'public', 21),
        (v_dataset_id, ores_utility_system_tenant_id_fn(), 'cnb', 0,
         'Czech National Bank', 'authority',
         'The publisher of CZEONIA, the overnight rate of the Czech crown, through its yearly files.',
         '', 'public', 22),
        (v_dataset_id, ores_utility_system_tenant_id_fn(), 'mas', 0,
         'Monetary Authority of Singapore', 'authority',
         'The publisher of SORA, the overnight rate of the Singapore dollar, through its domestic interest rates page.',
         '', 'public', 23),
        (v_dataset_id, ores_utility_system_tenant_id_fn(), 'ustreasury', 0,
         'US Department of the Treasury', 'authority',
         'The publisher of the daily par yield curve of US Treasury securities, from 1 month to 30 years. The Fed states the same rates as daily series, which is where the platform reads them.',
         '', 'public', 24),
        (v_dataset_id, ores_utility_system_tenant_id_fn(), 'fred', 0,
         'Federal Reserve Economic Data', 'aggregator',
         'The Federal Reserve Bank of St. Louis service that states the Treasury constant maturity rates as daily series, from 1962.',
         '', 'public', 25),
        (v_dataset_id, ores_utility_system_tenant_id_fn(), 'synthetic', 0,
         'Synthetic simulator', 'internal',
         'The simulator the synthetic runner drives.', '', 'platform team', 20),
        (v_dataset_id, ores_utility_system_tenant_id_fn(), 'derived', 0,
         'Derived source', 'internal',
         'Our own computation over the fixings the store already holds; it fetches nothing.',
         '', 'platform team', 30);
end $$;

-- Summary
select 'dq_suppliers_artefact' as entity, count(*) as count
from ores_dq_suppliers_artefact_tbl;
