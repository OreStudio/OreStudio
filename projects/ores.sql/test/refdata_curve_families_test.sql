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
 * ANY WARRANTY; without even the implied warranty of MERCHANTABILITY or
 * FITNESS FOR A PARTICULAR PURPOSE. See the GNU General Public License for more
 * details.
 *
 * You should have received a copy of the GNU General Public License along with
 * this program; if not, write to the Free Software Foundation, Inc., 51
 * Franklin Street, Fifth Floor, Boston, MA 02110-1301, USA.
 *
 */

/**
 * pgTAP tests for the funding basis a curve blueprint states.
 *
 * A family is the set of curves that share one discounting anchor, keyed by the
 * currency and the funding basis that anchor discounts for. The blueprint states
 * the basis, so the shape refuses a blueprint that states none, and the insert
 * trigger holds every member to its anchor's currency and basis.
 *
 * Five rules follow, and the assertions below cover them:
 *
 * - a blueprint states a basis of the fixed vocabulary, and an empty or unknown
 *   one is refused by the shape;
 * - a projection that names an anchor of another basis is refused, because it
 *   would be a member of a family whose anchor it does not read;
 * - a projection that names an anchor of another currency is refused for the
 *   same reason;
 * - a referenced anchor cannot move to another basis, because its members would
 *   be left in a family whose anchor they do not read;
 * - the read of a family, by currency and basis, returns its anchor and its
 *   members and the rows of another basis of the same currency are not in it;
 * - a USD or onshore anchor names the foreign anchor it is placed against, and
 *   no other blueprint names one, so the shape refuses either mismatch;
 * - the foreign anchor is an OIS anchor of another currency, and of USD for a
 *   USD anchor, and the index curve is an OIS anchor of the same currency.
 *
 * Run as ORES_TEST_DB_USER: pg_prove -d <database> test/refdata_curve_families_test.sql
 */

begin;

select plan(16);

select set_config('app.current_tenant_id', ores_utility_system_tenant_id_fn()::text, true);

create temp table t_party on commit drop as
select ores_iam_account_parties_system_party_id_fn(ores_utility_system_tenant_id_fn()) as id;

-- One blueprint, written the way every writer writes one, so each fixture below
-- names only what its assertion is about.
create or replace function pg_temp.blueprint(p_id uuid,
                                             p_name text,
                                             p_currency text,
                                             p_basis text,
                                             p_role text,
                                             p_anchor uuid,
                                             p_series uuid,
                                             p_foreign uuid default null,
                                             p_index uuid default null) returns void
language sql as $$
    insert into ores_refdata_ir_curve_bootstrap_configs_tbl (
        id, tenant_id, version, output_series_id, party_id, name, currency_code, index_tenor,
        curve_family_role, funding_basis_code, discount_curve_config_id,
        foreign_anchor_config_id, index_curve_config_id, interpolation_method,
        day_count_convention, tenor_convention_code, split_tenor_code,
        modified_by, performed_by, change_reason_code, change_commentary)
    select p_id, ores_utility_system_tenant_id_fn(), 0, p_series, t.id, p_name, p_currency, '1D',
        p_role, p_basis, p_anchor, p_foreign, p_index, 'LOG_LINEAR_DISCOUNT',
        'A360', 'RATES_SPOT_FORWARD', '30Y',
        current_user, current_user, 'system.new_record', 'Curve family pgTAP fixture'
    from pg_temp.t_party t
$$;

-- Two families of one currency, a family of another currency, the USD family a
-- USD-collateral anchor is placed against, and a family of a jurisdiction whose
-- cash is restricted. Each anchor is followed by a projection that discounts off
-- it.
select pg_temp.blueprint('00000000-0000-0000-0000-00000000a001', 'TST-OIS', 'TST', 'OIS',
    'FUNDING', null, '00000000-0000-0000-0000-00000000b001');
select pg_temp.blueprint('00000000-0000-0000-0000-00000000a00b', 'USD-OIS-TST', 'USD', 'OIS',
    'FUNDING', null, '00000000-0000-0000-0000-00000000b00b');
select pg_temp.blueprint('00000000-0000-0000-0000-00000000a002', 'TST-USD', 'TST', 'USD',
    'FUNDING', null, '00000000-0000-0000-0000-00000000b002',
    '00000000-0000-0000-0000-00000000a00b', '00000000-0000-0000-0000-00000000a001');
select pg_temp.blueprint('00000000-0000-0000-0000-00000000a003', 'TS2-OIS', 'TS2', 'OIS',
    'FUNDING', null, '00000000-0000-0000-0000-00000000b003');
select pg_temp.blueprint('00000000-0000-0000-0000-00000000a006', 'TST-OS-KR', 'TST', 'ONSHORE-KR',
    'FUNDING', null, '00000000-0000-0000-0000-00000000b006',
    '00000000-0000-0000-0000-00000000a003');
select pg_temp.blueprint('00000000-0000-0000-0000-00000000a004', 'TST-OIS-3M', 'TST', 'OIS',
    'PROJECTION', '00000000-0000-0000-0000-00000000a001', '00000000-0000-0000-0000-00000000b004');
select pg_temp.blueprint('00000000-0000-0000-0000-00000000a005', 'TST-USD-3M', 'TST', 'USD',
    'PROJECTION', '00000000-0000-0000-0000-00000000a002', '00000000-0000-0000-0000-00000000b005');

select throws_ok(
    $$select pg_temp.blueprint('00000000-0000-0000-0000-00000000a007', 'TST-NO-BASIS', 'TST', '',
        'FUNDING', null, '00000000-0000-0000-0000-00000000b007')$$,
    '23514',
    null,
    'a funding blueprint that states no basis is refused');

select throws_ok(
    $$select pg_temp.blueprint('00000000-0000-0000-0000-00000000a008', 'TST-LIBOR', 'TST', 'LIBOR',
        'FUNDING', null, '00000000-0000-0000-0000-00000000b008')$$,
    '23514',
    null,
    'a funding blueprint that states a basis outside the vocabulary is refused');

select is(
    (select count(*)::int from ores_refdata_ir_curve_bootstrap_configs_tbl
      where id = '00000000-0000-0000-0000-00000000a006'
        and valid_to = ores_utility_infinity_timestamp_fn()),
    1,
    'a funding blueprint of a restricted jurisdiction states its offshore basis');

select throws_ok(
    $$select pg_temp.blueprint('00000000-0000-0000-0000-00000000a009', 'TST-CROSS-BASIS', 'TST',
        'OIS', 'PROJECTION', '00000000-0000-0000-0000-00000000a002',
        '00000000-0000-0000-0000-00000000b009')$$,
    '23503',
    null,
    'a projection that names an anchor of another basis is refused');

select throws_ok(
    $$select pg_temp.blueprint('00000000-0000-0000-0000-00000000a00a', 'TST-CROSS-CCY', 'TST',
        'OIS', 'PROJECTION', '00000000-0000-0000-0000-00000000a003',
        '00000000-0000-0000-0000-00000000b00a')$$,
    '23503',
    null,
    'a projection that names an anchor of another currency is refused');

select throws_ok(
    $$select pg_temp.blueprint('00000000-0000-0000-0000-00000000a00c', 'TST-USD-BARE', 'TS2',
        'USD', 'FUNDING', null, '00000000-0000-0000-0000-00000000b00c')$$,
    '23514',
    null,
    'a USD anchor that names no foreign anchor is refused');

select throws_ok(
    $$select pg_temp.blueprint('00000000-0000-0000-0000-00000000a00d', 'TS2-OIS-PLACED', 'TS2',
        'OIS', 'FUNDING', null, '00000000-0000-0000-0000-00000000b00d',
        '00000000-0000-0000-0000-00000000a00b')$$,
    '23514',
    null,
    'an OIS anchor that names a foreign anchor is refused');

select throws_ok(
    $$select pg_temp.blueprint('00000000-0000-0000-0000-00000000a00e', 'TS2-USD-OFF-TST', 'TS2',
        'USD', 'FUNDING', null, '00000000-0000-0000-0000-00000000b00e',
        '00000000-0000-0000-0000-00000000a001')$$,
    '23503',
    null,
    'a USD anchor placed against a curve of another currency than USD is refused');

select throws_ok(
    $$select pg_temp.blueprint('00000000-0000-0000-0000-00000000a00f', 'TS2-USD-CROSS-INDEX',
        'TS2', 'USD', 'FUNDING', null, '00000000-0000-0000-0000-00000000b00f',
        '00000000-0000-0000-0000-00000000a00b', '00000000-0000-0000-0000-00000000a001')$$,
    '23503',
    null,
    'an index curve of another currency is refused');

select throws_ok(
    $$select pg_temp.blueprint('00000000-0000-0000-0000-00000000a010', 'TS2-OIS-INDEXED', 'TS2',
        'OIS', 'FUNDING', null, '00000000-0000-0000-0000-00000000b010', null,
        '00000000-0000-0000-0000-00000000a003')$$,
    '23514',
    null,
    'an index curve without a foreign anchor is refused');

select is(
    (select (foreign_anchor_config_id, index_curve_config_id)::text
       from ores_refdata_ir_curve_bootstrap_configs_tbl
      where id = '00000000-0000-0000-0000-00000000a002'
        and valid_to = ores_utility_infinity_timestamp_fn()),
    '(00000000-0000-0000-0000-00000000a00b,00000000-0000-0000-0000-00000000a001)',
    'a USD anchor states the USD curve it is placed against and its own index curve');

-- A same-transaction rewrite of a row is a replace, which a transaction asks
-- for explicitly. The reverse guard is only reachable that way, since a new
-- row of an existing id is otherwise refused as a create.
select ores_utility_allow_version_replace_fn();

select throws_ok(
    $$select pg_temp.blueprint('00000000-0000-0000-0000-00000000a001', 'TST-OIS', 'TST',
        'UNSECURED', 'FUNDING', null, '00000000-0000-0000-0000-00000000b001')$$,
    '23503',
    null,
    'a referenced anchor cannot move to another basis');

select throws_ok(
    $$select pg_temp.blueprint('00000000-0000-0000-0000-00000000a00b', 'USD-OIS-TST', 'USD',
        'UNSECURED', 'FUNDING', null, '00000000-0000-0000-0000-00000000b00b')$$,
    '23503',
    null,
    'an anchor another anchor is placed against cannot move to another basis');

select is(
    (select funding_basis_code from ores_refdata_ir_curve_bootstrap_configs_tbl
      where id = '00000000-0000-0000-0000-00000000a001'
        and valid_to = ores_utility_infinity_timestamp_fn()),
    'OIS',
    'the refused move leaves the anchor on the basis its members read');

select is(
    (select array_agg(name order by curve_family_role, name)
       from ores_refdata_ir_curve_bootstrap_configs_tbl
      where currency_code = 'TST'
        and funding_basis_code = 'OIS'
        and valid_to = ores_utility_infinity_timestamp_fn()),
    array['TST-OIS', 'TST-OIS-3M'],
    'the read of a family by currency and basis returns its anchor and its members');

select is(
    (select array_agg(name order by curve_family_role, name)
       from ores_refdata_ir_curve_bootstrap_configs_tbl
      where currency_code = 'TST'
        and funding_basis_code = 'USD'
        and valid_to = ores_utility_infinity_timestamp_fn()),
    array['TST-USD', 'TST-USD-3M'],
    'the same currency read under another basis returns that other family');

select * from finish();

rollback;
