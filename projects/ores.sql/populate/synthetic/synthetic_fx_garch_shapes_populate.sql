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
 * Synthetic FX GJR-GARCH Authored Shapes Population Script
 *
 * Sets the authored variance shape of every GJR-GARCH FX spot artefact row of a
 * pair the Federal Reserve H.10 release fixes. Each shape is the fit a
 * calibration run makes, fit_variance at p_minus one half, of the pair's daily
 * H.10 returns from 2000-01-03 to 2026-07-10: two components where the long-run
 * level earns its two parameters, one otherwise. The evidence script
 * h10_returns.py, under the story "Fix the foundations of synthetic
 * volatility", writes those returns. A pair H.10 does not fix keeps the column
 * defaults. The publish installs a two-component shape with its starting level
 * ratio at one, so a feed's long-run level starts at the long-run variance.
 * Each shape must stay stationary under the share of a day's variance that
 * falls on down days of the mixture a feed runs, from 0.4 to 0.6;
 * synthetic_fx_garch_shapes_test.sql checks it.
 *
 * Execution order: after every populate that stages FX spot artefact rows.
 *
 * This script is idempotent.
 */

update ores_dq_fx_spot_generation_configs_artefact_tbl a
set garch_alpha = s.alpha,
    garch_gamma = s.gamma,
    garch_beta = s.beta,
    garch_long_run_persistence = s.long_run_persistence,
    garch_long_run_reaction = s.long_run_reaction
from (values
    ('EUR', 'USD', 0.0262,  0.0117, 0.9647, null::double precision, null::double precision),
    ('GBP', 'USD', 0.0144,  0.0253, 0.9068, 0.9934, 0.0347),
    ('AUD', 'USD', 0.0000,  0.0337, 0.9502, 0.9949, 0.0333),
    ('NZD', 'USD', 0.0000,  0.0375, 0.9388, 0.9966, 0.0203),
    ('USD', 'CAD', 0.0414, -0.0414, 0.9523, 0.9979, 0.0248),
    ('USD', 'CHF', 0.0530, -0.0299, 0.9549, null, null),
    ('USD', 'DKK', 0.0390, -0.0103, 0.9628, null, null),
    ('USD', 'INR', 0.0916, -0.0262, 0.9155, null, null),
    ('USD', 'JPY', 0.0000,  0.0558, 0.8668, 0.9964, 0.0251),
    ('USD', 'MXN', 0.1693, -0.1693, 0.7652, 0.9970, 0.0397),
    ('USD', 'NOK', 0.0565, -0.0565, 0.8288, 0.9946, 0.0299),
    ('USD', 'SEK', 0.0425, -0.0110, 0.9556, null, null),
    ('USD', 'ZAR', 0.0939, -0.0939, 0.8197, 0.9954, 0.0305)
) as s(base, quote, alpha, gamma, beta, long_run_persistence, long_run_reaction)
where a.base_currency_code = s.base
  and a.quote_currency_code = s.quote
  and a.variance_model = 'gjr_garch';
