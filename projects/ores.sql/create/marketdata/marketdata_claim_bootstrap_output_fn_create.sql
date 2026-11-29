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

-- =============================================================================
-- A blueprint's output series states the bootstrap that made it
-- =============================================================================

-- A curve is bootstrapped from its blueprint, and the curve's output series says
-- so: the derivation kind is IR_CURVE_BOOTSTRAP and the config is the blueprint
-- that built it. Nothing wrote that when a blueprint was created in the
-- application, so a series created beside it read OBSERVED until the republish
-- service stamped it on its first republish, and a record that named the
-- blueprint disagreed with the series it named.
--
-- The write belongs here rather than in the service that creates the blueprint:
-- the series is marketdata's table and the blueprint is refdata's, so the
-- blueprint's writer holds no privilege on it. This function is the one crossing,
-- and it is the statement of the rule for every writer of a blueprint: the seed,
-- the shell, the provisioning step and the service all reach it.
--
-- It claims a series that states OBSERVED and no other. A series that already
-- states a derivation was claimed by something that knew better than its own
-- default, and the store's change record says what.

-- compass:except(entity_writes/sql_writer) expires=2027-05-18 approver=marco reason=a blueprint and its output series are one act, and the series is the other component's table
create or replace function ores_marketdata_claim_bootstrap_output_fn(
    p_config_id uuid
) returns uuid
language plpgsql
security definer
as $$
declare
    v_tenant  uuid;
    v_series  uuid;
    v_version integer;
    v_name    text;
begin
    select c.tenant_id, c.output_series_id, c.version, c.name
      into v_tenant, v_series, v_version, v_name
      from ores_refdata_ir_curve_bootstrap_configs_tbl c
     where c.id = p_config_id
       and c.valid_to = ores_utility_infinity_timestamp_fn();

    if not found or v_series is null then
        return null;
    end if;

    update ores_marketdata_market_series_tbl s
       set derivation_kind = 'IR_CURVE_BOOTSTRAP',
           derivation_config_id = p_config_id,
           derivation_config_version = v_version,
           modified_by = current_user,
           performed_by = current_user,
           change_reason_code = 'system.derived_series',
           change_commentary = 'Claimed by the blueprint ' || v_name ||
                               ' when the curve was created'
     where s.id = v_series
       and s.tenant_id = v_tenant
       and s.valid_to = ores_utility_infinity_timestamp_fn()
       and s.derivation_kind = 'OBSERVED';

    if not found then
        return null;
    end if;

    return v_series;
end;
$$;

comment on function ores_marketdata_claim_bootstrap_output_fn(uuid) is
'Stamps the output series of an IR curve bootstrap config as IR_CURVE_BOOTSTRAP, naming the config and its version, when the series still states that it was observed. Answers the series id it claimed, or null when there was nothing to claim.';

grant execute on function ores_marketdata_claim_bootstrap_output_fn(uuid) to :rw_role;
