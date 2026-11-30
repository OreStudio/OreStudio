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
 * pgTAP tests for the cut codes and the fixings they name.
 *
 * A cut code the catalogue offers states the fixing source it fixes at, so the
 * catalogue must not offer a cut the store cannot value: every cut's source is
 * a source the fixing catalogue mints an item for. The converse holds too, so
 * the two lists are one: a WM/R source the catalogue mints belongs to a cut
 * code, and no source is staged for a cut that does not exist.
 *
 * The pairs' default cuts are what stages the items, so a cut with no pair
 * would mint nothing. That is what this test catches, and it is why the count
 * is asserted as well: seven cuts, seven sources.
 */

begin;
select plan(3);

-- 1. Every cut the catalogue offers names a source the fixing catalogue mints.
select is(
    (select count(*)
     from ores_refdata_cut_codes_tbl k
     where k.tenant_id = ores_utility_system_tenant_id_fn()
       and k.valid_to = ores_utility_infinity_timestamp_fn()
       and k.fixing_source_code is not null
       and not exists (
           select 1
           from ores_marketdata_market_data_mappings_tbl m
           where m.tenant_id = ores_utility_system_tenant_id_fn()
             and m.valid_to = ores_utility_infinity_timestamp_fn()
             and m.oresmd_uri like '%source=' || k.fixing_source_code || '&%'
       )),
    0::bigint,
    'every cut code names a source the fixing catalogue mints an item for');

-- 2. Every WM/R source the catalogue mints belongs to a cut code.
select is(
    (select count(distinct substring(m.oresmd_uri from 'source=([^&]+)'))
     from ores_marketdata_market_data_mappings_tbl m
     join ores_marketdata_market_data_vendor_instruments_tbl v
       on v.tenant_id = m.tenant_id and v.id = m.vendor_instrument_id
      and v.valid_to = ores_utility_infinity_timestamp_fn()
     where m.tenant_id = ores_utility_system_tenant_id_fn()
       and m.valid_to = ores_utility_infinity_timestamp_fn()
       and v.id_scheme = 'wmr_cut'
       and not exists (
           select 1
           from ores_refdata_cut_codes_tbl k
           where k.tenant_id = ores_utility_system_tenant_id_fn()
             and k.valid_to = ores_utility_infinity_timestamp_fn()
             and k.fixing_source_code = substring(m.oresmd_uri from 'source=([^&]+)')
       )),
    0::bigint,
    'every WM/R source the catalogue mints belongs to a cut code');

-- 3. The count the seed makes: seven cuts, each with its source.
select is(
    (select count(*)
     from ores_refdata_cut_codes_tbl k
     where k.tenant_id = ores_utility_system_tenant_id_fn()
       and k.valid_to = ores_utility_infinity_timestamp_fn()
       and k.fixing_source_code is not null),
    7::bigint,
    'the catalogue offers seven WM/R cuts, and each names a source');

select * from finish();
rollback;
