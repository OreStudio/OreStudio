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
 * Derivation Method Notes Population Script
 *
 * One note for each derivation kind a value can be stamped with, so the insert
 * trigger of ores_marketdata_market_series_tbl accepts every derived series the
 * seeds and the feeds write. A kind whose stamped version is the method's own,
 * FX_VOL_DERIVATION and IR_VOL_DERIVATION, has a note at that version. A kind
 * whose stamped version is a blueprint's or a config's has one note at version
 * 0, which stands for every config version.
 *
 * A note states the limits; the knowledge page it names states the method.
 * Runs after the derivation kinds, whose codes the trigger validates.
 */

set schema 'public';

insert into ores_refdata_derivation_method_notes_tbl (
    tenant_id, derivation_kind, method_version, version, name,
    assumptions, fits, does_not_fit, initialisation, knowledge_page,
    modified_by, performed_by, change_reason_code, change_commentary
)
values
    (ores_utility_system_tenant_id_fn(), 'IR_CURVE_BOOTSTRAP', 0, 0,
     'Curve bootstrap',
     'The curve passes through every instrument quote its blueprint names, one pillar for each quote, solved in maturity order. Between pillars the blueprint''s interpolation decides the curve, not the market.',
     'Discounting and projecting cash flows at and between the pillars, and the sensitivities to the quotes the curve reads.',
     'Any shape between pillars that the quotes do not determine, and any maturity past the last pillar. A missing or stale quote moves its whole segment.',
     'The curve reads the instrument quotes its pillars name, as the subscribed sources published them at the as-of time. Simulated quotes come from the synthetic market, whose generation the knowledge page links to.',
     'doc/knowledge/architecture/bootstrapping_a_curve_from_quotes_to_a_published_set.org',
     current_user, current_user, 'system.initial_load', 'Initial population of derivation method notes'),
    (ores_utility_system_tenant_id_fn(), 'CRM_DERIVATION', 0, 0,
     'Cross-rates triangulation',
     'A derived rate is the product or the ratio of the driver rates on its path through the matrix. The drivers are the only quotes; no derived rate has a market of its own.',
     'A rate for every pair that agrees with its drivers, with no triangular arbitrage among the published rates.',
     'A cross whose own market trades away from its legs. A derived rate carries the timing and the errors of every driver on its path.',
     'The drivers are the spot quotes the cross-rates matrix names, as the subscribed sources published them. Simulated drivers come from the synthetic spot feeds.',
     'doc/knowledge/domain/cross_rates_matrix.org',
     current_user, current_user, 'system.initial_load', 'Initial population of derivation method notes'),
    (ores_utility_system_tenant_id_fn(), 'FX_VOL_DERIVATION', 1, 0,
     'FX volatility from fixings, version 1',
     'The level is the realised volatility of the pair''s daily log returns over a window as long as the expiry, under the physical measure with no risk premium. The smile is a Gram-Charlier expansion of the returns'' skew and kurtosis, shrunk toward a prior. The spot stands in for the forward.',
     'A plausible at-the-money level and smile direction for each pair and expiry, continuous in the history.',
     'Implied volatility: the level carries no volatility risk premium, so it sits below a traded market on average. A forward-delta quote at a long expiry, because the spot ignores the rate differential. An expiry longer than the history.',
     'The returns are the pair''s daily reference fixings, or a cross of two euro legs where the pair has none. The fixings are public reference rates.',
     'doc/knowledge/architecture/derivation_of_fx_volatility_quotes_from_historical_fixings.org',
     current_user, current_user, 'system.initial_load', 'Initial population of derivation method notes'),
    (ores_utility_system_tenant_id_fn(), 'FX_VOL_SURFACE_CALIBRATION', 0, 0,
     'FX volatility surface calibration',
     'The blueprint''s smile model is fitted to the FX option quotes its pillars name, at each expiry, and interpolated in total variance between expiries. A fit that breaks a no-arbitrage check is refused.',
     'A volatility at any strike and expiry inside the quoted range that agrees with the quotes to the fit''s residual.',
     'Strikes and expiries outside the quoted ladder, where the model and not the quotes decides the volatility. The surface is only as good as the quotes it read.',
     'The quotes are those the subscribed sources published at the as-of time. Simulated quotes are the synthetic contributors'' noisy views of a latent surface that starts at its pair''s spot volatility.',
     'doc/knowledge/architecture/constructing_a_volatility_surface_from_quotes_to_a_published_set.org',
     current_user, current_user, 'system.initial_load', 'Initial population of derivation method notes'),
    (ores_utility_system_tenant_id_fn(), 'IR_TERM_FIXING', 0, 0,
     'Term rate from the overnight curve',
     'A term fixing is the overnight rate compounded forward over the term on the currency''s overnight curve, or the overnight rate plus the spread its index states.',
     'A term index consistent with the overnight curve the same run published, for fixing and projection.',
     'A term rate with a credit or liquidity premium of its own, which a real term benchmark carries and this construction does not.',
     'The overnight curve is the one the same generation config produced. Its laws are the synthetic market''s, whose generation the knowledge page links to.',
     'doc/knowledge/architecture/synthetic_generation_of_fixings.org',
     current_user, current_user, 'system.initial_load', 'Initial population of derivation method notes'),
    (ores_utility_system_tenant_id_fn(), 'IR_VOL_DERIVATION', 5, 0,
     'Swaption volatility from a rate history, version 5',
     'The level is the realised normal volatility of each term''s rate, projected to the expiry by the curve''s short-rate model and lifted by an authored risk premium of a tenth. The smile is a normal SABR with an authored rho of -0.2 and nu of 0.4, pinned to that level.',
     'A coherent at-the-money cube and a smile that passes the butterfly and calendar checks, continuous in the history.',
     'A market surface: the premium and the wings are assumptions, not estimates. A cell whose smile breaks a check is refused rather than repaired. Co-terminal consistency is measured and reported, not enforced.',
     'Each term''s history is the public per-term rate fixings of the currency. The curve model and its mean reversion are those of the currency''s synthetic curve.',
     'doc/knowledge/domain/deriving_realistic_swaption_quotes_from_a_rate_history.org',
     current_user, current_user, 'system.initial_load', 'Initial population of derivation method notes'),
    (ores_utility_system_tenant_id_fn(), 'IR_VOL_SURFACE_CALIBRATION', 0, 0,
     'Interest rate volatility surface calibration',
     'The blueprint''s smile model is fitted to the swaption quotes its grid names, at each expiry and term. A fit that breaks a no-arbitrage check is refused.',
     'A volatility at any strike inside the quoted ladder, for each expiry and term the grid names.',
     'Strikes, expiries and terms outside the quoted grid. The surface is only as good as the quotes it read: a surface fitted to derived quotes inherits their limits.',
     'The quotes are those the blueprint''s source published at the as-of time: the synthetic contributors'' views of a latent surface, or the derived swaption quotes.',
     'doc/knowledge/architecture/constructing_a_volatility_surface_from_quotes_to_a_published_set.org',
     current_user, current_user, 'system.initial_load', 'Initial population of derivation method notes')
on conflict (tenant_id, derivation_kind, method_version)
where valid_to = ores_utility_infinity_timestamp_fn()
do nothing;

-- Summary
select 'refdata_derivation_method_notes' as entity, count(*) as count
from ores_refdata_derivation_method_notes_tbl;
