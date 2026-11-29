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
 * The Derivation of a Curve's Output Series
 *
 * A curve is bootstrapped, and its output series says so: =derivation_kind= is
 * =IR_CURVE_BOOTSTRAP= and =derivation_config_id= names the refdata blueprint and
 * version that built it. The rule is stated once, in
 * =ores_marketdata_claim_bootstrap_output_fn=, which every writer of a blueprint
 * calls: a series created in the application is claimed as it is created, and the
 * seed reaches the same function rather than restating the update.
 *
 * This script claims the output series of every seeded blueprint once the
 * blueprints exist, so a fresh installation states the derivation before anything
 * runs. A series already claimed is left as it is: its kind and its config are the
 * same, and its own change record says what claimed it.
 *
 * One kind names one table: =IR_CURVE_BOOTSTRAP= resolves to
 * =ores_refdata_ir_curve_bootstrap_configs_tbl=. A rate compounded from an
 * overnight curve is =IR_TERM_FIXING=, which resolves to the synthetic generation
 * config; see marketdata_market_series_computed_fixings_populate.sql.
 *
 * This script is idempotent. populate.sql states the heading this step prints.
 */

do $$
declare
    v_claimed bigint;
begin
    select count(ores_marketdata_claim_bootstrap_output_fn(c.id))
      into v_claimed
      from ores_refdata_ir_curve_bootstrap_configs_tbl c
     where c.valid_to = ores_utility_infinity_timestamp_fn();

    raise notice 'Claimed the output series of % curve blueprint(s)', v_claimed;
end;
$$;

-- Summary
select 'curve_output_series' as entity, count(*) as count
from ores_marketdata_market_series_tbl
where valid_to = ores_utility_infinity_timestamp_fn()
  and derivation_kind = 'IR_CURVE_BOOTSTRAP'
  and oresmd_uri like 'oresmd://ir/%instrument=discount%';
