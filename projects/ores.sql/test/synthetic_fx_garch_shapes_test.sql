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
 * The authored GJR-GARCH shapes of the FX spot artefacts stay stationary under
 * any mixture a feed runs, taken as a share of a day's variance on down days
 * from 0.4 to 0.6. Persistence is linear in that share, so the two ends cover
 * the range.
 */

begin;

select plan(2);

select is(
    (select count(*)::int
     from ores_dq_fx_spot_generation_configs_artefact_tbl a
     cross join (values (0.4::double precision), (0.6)) as m(p_minus)
     where a.variance_model = 'gjr_garch'
       and not (a.garch_alpha + a.garch_beta + a.garch_gamma * m.p_minus < 1)),
    0,
    'every authored short run is stationary for a down-day share from 0.4 to 0.6');

select is(
    (select count(*)::int
     from ores_dq_fx_spot_generation_configs_artefact_tbl a
     cross join (values (0.4::double precision), (0.6)) as m(p_minus)
     where a.variance_model = 'gjr_garch'
       and a.garch_long_run_persistence is not null
       and not (a.garch_long_run_persistence > a.garch_alpha + a.garch_beta + a.garch_gamma * m.p_minus
                and a.garch_long_run_persistence < 1
                and a.garch_long_run_reaction >= 0)),
    0,
    'every authored long-run level is slower than its short run and reacts, for a down-day share from 0.4 to 0.6');

select * from finish();

rollback;
