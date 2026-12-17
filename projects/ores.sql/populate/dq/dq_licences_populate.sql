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
 * Licence Population Script
 *
 * Seeds the licences the platform's published values come under, one for each
 * public publisher whose values an environment stores. Each row names the
 * authority whose record decides whether it is accepted, and the code that
 * authority knows it by, so the refusal reads the publisher's own acceptance
 * rather than a copy.
 *
 * The terms URL and the credit are the publisher's own, and are the same ones
 * the provider row states. A licence is the terms of the values; a provider is
 * what supplies them, and one may change without the other.
 *
 * This script is idempotent.
 */

\echo '--- Licences ---'

insert into ores_dq_licences_tbl (
    tenant_id, code, version, name, description, terms_url, credit,
    acceptance_authority, acceptance_code,
    modified_by, performed_by, change_reason_code, change_commentary
)
values
    (ores_utility_system_tenant_id_fn(), 'ecb', 0,
     'European Central Bank reference rates',
     'The euro foreign exchange reference rates, published each business day at about 16:00 CET.',
     'https://www.ecb.europa.eu/services/using-our-site/disclaimer/html/index.en.html',
     'Source: ECB statistics',
     'marketdata', 'ecb',
     current_user, current_user, 'system.initial_load', 'Initial population of licences'),
    (ores_utility_system_tenant_id_fn(), 'imf', 0,
     'International Monetary Fund exchange rates',
     'The representative exchange rates against the US dollar. Commercial reuse needs the IMF''s permission.',
     'https://www.imf.org/en/about/copyright-and-terms',
     'Source: International Monetary Fund',
     'marketdata', 'imf',
     current_user, current_user, 'system.initial_load', 'Initial population of licences'),
    (ores_utility_system_tenant_id_fn(), 'boc', 0,
     'Bank of Canada exchange rates',
     'The indicative exchange rates against the Canadian dollar, published each business day.',
     'https://www.bankofcanada.ca/terms/',
     'Source: Bank of Canada',
     'marketdata', 'boc',
     current_user, current_user, 'system.initial_load', 'Initial population of licences'),
    (ores_utility_system_tenant_id_fn(), 'tcmb', 0,
     'Central Bank of the Republic of Türkiye exchange rates',
     'The indicative exchange rates against the Turkish lira. Commercial use needs the bank''s permission.',
     'https://www.tcmb.gov.tr/wps/wcm/connect/EN/TCMB+EN/Bottom+Menu/Other/Disclaimer',
     'Source: Central Bank of the Republic of Türkiye',
     'marketdata', 'tcmb',
     current_user, current_user, 'system.initial_load', 'Initial population of licences'),
    (ores_utility_system_tenant_id_fn(), 'ustreasury', 0,
     'US Treasury par yields from the Federal Reserve',
     'The daily constant maturity par yields of US Treasury securities, as the Federal Reserve Economic Data service states them.',
     'https://fred.stlouisfed.org/docs/api/terms_of_use.html',
     'Source: US Department of the Treasury. Read from the Federal Reserve Economic Data service.',
     'marketdata', 'ustreasury',
     current_user, current_user, 'system.initial_load', 'Initial population of licences')
on conflict (tenant_id, code)
where valid_to = ores_utility_infinity_timestamp_fn()
do nothing;

select 'ore_dq_licences' as entity, count(*) as count
from ores_dq_licences_tbl
where valid_to = ores_utility_infinity_timestamp_fn();
