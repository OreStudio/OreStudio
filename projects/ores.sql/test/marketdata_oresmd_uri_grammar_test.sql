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
 * pgTAP tests for the oresmd columns of the market data store.
 *
 * The check has two halves and this file holds both. The grammar is the
 * codec's, and one function states it, so the function's refusals are asserted
 * once each, rule by rule. The wiring is per column -- a column is refused only
 * when its table's insert trigger calls that function -- so each column the
 * store validates has a case of its own here, and the column that carries none
 * is asserted absent rather than left unmentioned.
 *
 * market_observations is the one column with no check: the table is the ticks
 * hypertable, a row is written for every tick of every feed, and the check would
 * run on that hot path for an address the ingest composes in process from the
 * codec's own writer. Its rows cannot carry an address the codec did not write.
 *
 * Reading a trigger's body is not enough to prove a column is guarded: the body
 * can name the validator and pass it the wrong arguments, and the table then
 * refuses every write. The coordinate table holds no tenant, which gives its
 * call a shape of its own, so its two cases insert a row rather than read it,
 * and one case reads every trigger in the store to assert that each rendered
 * call names a signature that exists.
 */

begin;
select plan(21);

-- 1 to 8. Every column whose table validates it names the validator in its trigger.
select ok(
    exists (select 1 from pg_trigger t
            where t.tgname = 'ores_marketdata_market_series_insert_trg'
              and pg_get_functiondef(t.tgfoid) like '%ores_marketdata_validate_oresmd_uri_fn%'),
    'the series insert trigger validates oresmd_uri');

select ok(
    exists (select 1 from pg_trigger t
            where t.tgname = 'ores_marketdata_market_data_mappings_insert_trg'
              and pg_get_functiondef(t.tgfoid) like '%ores_marketdata_validate_oresmd_uri_fn%'),
    'the mappings insert trigger validates oresmd_uri');

select ok(
    exists (select 1 from pg_trigger t
            where t.tgname = 'ores_marketdata_tick_coords_insert_trg'
              and pg_get_functiondef(t.tgfoid) like '%ores_marketdata_validate_oresmd_uri_fn%'),
    'the tick coords insert trigger validates oresmd_uri');

select ok(
    exists (select 1 from pg_trigger t
            where t.tgname = 'ores_marketdata_composites_insert_trg'
              and pg_get_functiondef(t.tgfoid) like '%ores_marketdata_validate_oresmd_uri_fn%'),
    'the composites insert trigger validates oresmd_uri');

select ok(
    exists (select 1 from pg_trigger t
            where t.tgname = 'ores_marketdata_composite_inputs_insert_trg'
              and pg_get_functiondef(t.tgfoid) like '%ores_marketdata_validate_oresmd_uri_fn%'),
    'the composite inputs insert trigger validates oresmd_uri');

select ok(
    exists (select 1 from pg_trigger t
            where t.tgname = 'ores_marketdata_delivery_counts_insert_trg'
              and pg_get_functiondef(t.tgfoid) like '%ores_marketdata_validate_oresmd_uri_fn%'),
    'the delivery counts insert trigger validates oresmd_uri');

select ok(
    exists (select 1 from pg_trigger t
            where t.tgname = 'ores_marketdata_demand_intervals_insert_trg'
              and pg_get_functiondef(t.tgfoid) like '%ores_marketdata_validate_oresmd_uri_fn%'),
    'the demand intervals insert trigger validates oresmd_uri');

select ok(
    exists (select 1 from pg_trigger t
            where t.tgname = 'ores_marketdata_observation_lineages_insert_trg'
              and pg_get_functiondef(t.tgfoid) like '%ores_marketdata_validate_oresmd_uri_fn%'),
    'the observation lineages insert trigger validates oresmd_uri');

-- 9. The observation table carries none, for the reason the header states.
select ok(
    not exists (select 1 from pg_trigger t
                where t.tgname = 'ores_marketdata_market_observations_insert_trg'
                  and pg_get_functiondef(t.tgfoid) like '%ores_marketdata_validate_oresmd_uri_fn%'),
    'the observations table carries no grammar check, so a tick pays none');

-- 10. The address the codec writes is accepted, in each of its three forms.
select is(
    (select count(*)
     from (values
         ('oresmd://fx/EUR?type=quote&instrument=fx_spot&quote=rate&ccy=USD'),
         ('oresmd://ir/USD?type=series&instrument=zero&quote=rate&curve_id=USD.OIS&day_counter=A360'),
         ('oresmd://fx/EUR?type=fixing&index=fx&source=ECB&ccy=USD')) as v(uri)
     where ores_marketdata_validate_oresmd_uri_fn(ores_utility_system_tenant_id_fn(), v.uri)
           = v.uri),
    3::bigint,
    'the forms the codec writes are accepted: a quote, a series and a fixing');

-- 11 to 15. The grammar refuses what the codec cannot spell.
select throws_like(
    $$select ores_marketdata_validate_oresmd_uri_fn(ores_utility_system_tenant_id_fn(), 'not-a-uri')$$,
    '%Invalid oresmd URI%',
    'a value that is no address is refused');

select throws_like(
    $$select ores_marketdata_validate_oresmd_uri_fn(ores_utility_system_tenant_id_fn(), 'oresmd://xx/EUR?type=quote&instrument=fx_spot&quote=rate')$$,
    '%The asset class xx%',
    'an asset class the codec does not write is refused');

select throws_like(
    $$select ores_marketdata_validate_oresmd_uri_fn(ores_utility_system_tenant_id_fn(), 'oresmd://fx/EUR?type=quote&quote=rate')$$,
    '%needs its instrument and its quote%',
    'a quote with no instrument is refused');

select throws_like(
    $$select ores_marketdata_validate_oresmd_uri_fn(ores_utility_system_tenant_id_fn(), 'oresmd://fx/EUR?type=quote&instrument=fx_spot&quote=')$$,
    '%carries a key and a value%',
    'a key with no value is refused');

select throws_like(
    $$select ores_marketdata_validate_oresmd_uri_fn(ores_utility_system_tenant_id_fn(), 'oresmd://fx/EUR?type=quote&instrument=fx_spot&quote=rate&quote=rate')$$,
    '%repeats quote%',
    'a repeated key is refused');

-- 16 and 17. The coordinate table holds no tenant, so its trigger calls the
-- one-argument form. A body that names the validator says nothing about whether
-- the call resolves, so these two exercise it.
insert into ores_marketdata_tick_coords_tbl (stream_id, coord, oresmd_uri)
values ('00000000-0000-0000-0000-00000000c0de'::uuid, 1,
        'oresmd://fx/USD?type=quote&instrument=fx_spot&quote=rate&ccy=PLN');

select is(
    (select count(*)::int from ores_marketdata_tick_coords_tbl
     where stream_id = '00000000-0000-0000-0000-00000000c0de'::uuid),
    1,
    'a coordinate of a table that holds no tenant is accepted, so its call resolves');

select throws_like(
    $$insert into ores_marketdata_tick_coords_tbl (stream_id, coord, oresmd_uri)
      values ('00000000-0000-0000-0000-00000000c0df'::uuid, 1, 'not-a-uri')$$,
    '%Invalid oresmd URI%',
    'the same trigger refuses an address the codec cannot spell');

-- 18 and 19. A rendered call has to resolve. This is the shape of the defect
-- that shipped a one-argument call against a two-argument function, and it
-- covers every table that calls the grammar rather than one at a time.
select is(
    (select count(*)::int from pg_proc
      where proname = 'ores_marketdata_validate_oresmd_uri_fn'
        and pronargs in (1, 2)),
    2,
    'the grammar answers both call shapes the templates render');

select is(
    (select count(*)::int
       from pg_trigger t
      where pg_get_functiondef(t.tgfoid) like '%ores_marketdata_validate_oresmd_uri_fn(%'
        and not (
            (pg_get_functiondef(t.tgfoid) ~ 'ores_marketdata_validate_oresmd_uri_fn\(NEW\.tenant_id, NEW\.[a-z_]+\)'
             and exists (select 1 from pg_proc f
                          where f.proname = 'ores_marketdata_validate_oresmd_uri_fn'
                            and f.pronargs = 2))
         or (pg_get_functiondef(t.tgfoid) ~ 'ores_marketdata_validate_oresmd_uri_fn\(NEW\.[a-z_]+\)'
             and exists (select 1 from pg_proc f
                          where f.proname = 'ores_marketdata_validate_oresmd_uri_fn'
                            and f.pronargs = 1)))),
    0,
    'every rendered call names a signature that exists, so no table refuses every write');

-- 20. A call can resolve and still hand the validator the wrong column, which
-- no per-column case catches when it reads the trigger rather than inserting.
select is(
    (select count(*)::int
       from pg_trigger t
      where pg_get_functiondef(t.tgfoid) like '%ores_marketdata_validate_oresmd_uri_fn(%'
        and not (pg_get_functiondef(t.tgfoid) ~
                 'ores_marketdata_validate_oresmd_uri_fn\(NEW\.(tenant_id, NEW\.)?(oresmd_uri|spot_oresmd_uri|fixing_uri|datum_uri)\)')),
    0,
    'every trigger hands the grammar a column that holds an address');

-- 21. The schema names four query keys that end in a digit -- index1, index2,
-- imm1 and imm2 -- so a key rule that refused a digit refused addresses the
-- writer produces. The codec's own sample corpus carries index2.
select is(
    ores_marketdata_validate_oresmd_uri_fn(ores_utility_system_tenant_id_fn(),
        'oresmd://correlation/FX-GENERIC-GBP-USD?type=series&instrument=correlation&quote=rate&index2=FX-GENERIC-EUR-USD'),
    'oresmd://correlation/FX-GENERIC-GBP-USD?type=series&instrument=correlation&quote=rate&index2=FX-GENERIC-EUR-USD',
    'a key the codec writes with a digit in it is accepted');

select * from finish();
rollback;
