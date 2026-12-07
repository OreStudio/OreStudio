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
 * pgTAP tests for the claim a curve blueprint makes on its output series.
 *
 * A blueprint and its output series are one act, and the series says so: the
 * derivation kind is the bootstrap, and the config is the blueprint that built
 * it. =ores_marketdata_claim_bootstrap_output_fn= is the only statement of that
 * rule, so a series an application creates is claimed as it is created rather
 * than on its first republish.
 *
 * Four rules follow, and all are asserted here:
 *
 * - a blueprint claims a series that still states that it was observed, and
 *   answers the series it claimed;
 * - the series then states the kind, the config and the config's version;
 * - a second claim answers nothing, so the rule is safe to reach twice;
 * - a series that already states another derivation is left as it is, because
 *   something that knew better than the default claimed it.
 *
 * Run with: pg_prove -d <database> test/marketdata_blueprint_claim_output_test.sql
 */

begin;

select plan(4);

select set_config('app.current_tenant_id', ores_utility_system_tenant_id_fn()::text, true);

-- A party holds both series. The system party is seeded, so the fixture names no
-- tenant of its own and rolls back with the transaction.
create temp table t_party on commit drop as
select ores_iam_account_parties_system_party_id_fn(ores_utility_system_tenant_id_fn()) as id;

insert into ores_marketdata_market_series_tbl (
    id, tenant_id, version, party_id, oresmd_uri, series_subclass, probability_measure, provider_code,
    derivation_kind, derivation_config_id, derivation_config_version,
    modified_by, performed_by, change_reason_code, change_commentary)
select '00000000-0000-0000-0000-0000000f9001', ores_utility_system_tenant_id_fn(), 0,
    id, 'oresmd://ir/TST?type=series&instrument=ir_swap&quote=rate&fwd_start=0D',
    'yield', 'physical', 'ore', 'OBSERVED', ores_utility_nil_uuid_fn(), 0,
    current_user, current_user, 'system.new_record', 'Blueprint claim pgTAP fixture'
from t_party;

insert into ores_marketdata_market_series_tbl (
    id, tenant_id, version, party_id, oresmd_uri, series_subclass, probability_measure, provider_code,
    derivation_kind, derivation_config_id, derivation_config_version,
    modified_by, performed_by, change_reason_code, change_commentary)
select '00000000-0000-0000-0000-0000000f9002', ores_utility_system_tenant_id_fn(), 0,
    id, 'oresmd://ir/TST?type=series&instrument=ir_swap&quote=rate&fwd_start=1D',
    'yield', 'physical', 'ore', 'FX_VOL_DERIVATION', '00000000-0000-0000-0000-0000000f9ff1', 1,
    current_user, current_user, 'system.new_record', 'Blueprint claim pgTAP fixture'
from t_party;

insert into ores_refdata_ir_curve_bootstrap_configs_tbl (
    id, tenant_id, version, output_series_id, party_id, name, currency_code, index_tenor,
    curve_family_role, funding_basis_code, discount_curve_config_id, interpolation_method,
    day_count_convention, tenor_convention_code, split_tenor_code,
    modified_by, performed_by, change_reason_code, change_commentary)
select '00000000-0000-0000-0000-0000000f9001', ores_utility_system_tenant_id_fn(), 0,
    '00000000-0000-0000-0000-0000000f9001', id, 'TST-PGTAP-FUNDING', 'TST', '1D',
    'FUNDING', 'OIS', null, 'LOG_LINEAR_DISCOUNT',
    'A360', 'RATES_SPOT_FORWARD', '30Y',
    current_user, current_user, 'system.new_record', 'Blueprint claim pgTAP fixture'
from t_party;

insert into ores_refdata_ir_curve_bootstrap_configs_tbl (
    id, tenant_id, version, output_series_id, party_id, name, currency_code, index_tenor,
    curve_family_role, funding_basis_code, discount_curve_config_id, interpolation_method,
    day_count_convention, tenor_convention_code, split_tenor_code,
    modified_by, performed_by, change_reason_code, change_commentary)
select '00000000-0000-0000-0000-0000000f9002', ores_utility_system_tenant_id_fn(), 0,
    '00000000-0000-0000-0000-0000000f9002', id, 'TST-PGTAP-DERIVED', 'TST', '1D',
    'FUNDING', 'OIS', null, 'LOG_LINEAR_DISCOUNT',
    'A360', 'RATES_SPOT_FORWARD', '30Y',
    current_user, current_user, 'system.new_record', 'Blueprint claim pgTAP fixture'
from t_party;

select is(
    ores_marketdata_claim_bootstrap_output_fn('00000000-0000-0000-0000-0000000f9001'),
    '00000000-0000-0000-0000-0000000f9001'::uuid,
    'a blueprint claims the output series that still states it was observed');

select is(
    (select s.derivation_kind || '|' || s.derivation_config_id::text || '|' ||
            s.derivation_config_version::text
       from ores_marketdata_market_series_tbl s
      where s.id = '00000000-0000-0000-0000-0000000f9001'),
    'IR_CURVE_BOOTSTRAP|00000000-0000-0000-0000-0000000f9001|' ||
        (select version::text from ores_refdata_ir_curve_bootstrap_configs_tbl
          where id = '00000000-0000-0000-0000-0000000f9001'),
    'the series states the kind, the config and the version the config holds');

select is(
    ores_marketdata_claim_bootstrap_output_fn('00000000-0000-0000-0000-0000000f9001'),
    null::uuid,
    'a second claim answers nothing, so the rule is safe to reach twice');

select is(
    ores_marketdata_claim_bootstrap_output_fn('00000000-0000-0000-0000-0000000f9002'),
    null::uuid,
    'a series that states another derivation is left as it is');

select * from finish();

rollback;
