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
 * Approval Kinds Population Script
 *
 * Seeds the kinds of approval request. Each kind names the permission a
 * decider needs, so this script runs after the IAM permissions. This script is
 * idempotent.
 *
 * A role request carries a review window, because an administrator who never
 * answers asks the member to wait forever. The inbox closes it when a decider
 * reaches for it, and again on its own sweep, so a queue nobody opens does not
 * rot either.
 *
 * An operational authorisation request does not expire: an unreleased trade is
 * a risk that a timeout must not hide. It allows a hold and asks for a comment
 * on every decision, as the operational authorisation queue does.
 *
 * A market data publish is decided by Market Risk, one person, inside a
 * two-week window: a candidate that nobody answers leaves the desk pricing from
 * the published set, which is the safe failure. The three publish kinds carry
 * the same decision, hold, expiry and count, because a wrong set is wrong in the
 * same way whatever kind it is: an IR curve, an FX forward set and an FX
 * volatility surface. None names an apply workflow, because the trader applies
 * an approved request through the market data service's own operations.
 *
 * Every kind asks one person, and every kind says through =auto_approval_code=
 * which raises close without one. The three market data publish kinds do: the
 * installation's own curves are bootstrapped, and its own forward sets and
 * surfaces computed, from the quotes its own feeds publish, which is no
 * person's judgement. So a raise in the system tenant closes at once, and a
 * raise in any other tenant -- a desk's candidate, and the tenant's own
 * party's set no less -- waits for Market Risk. A fresh environment therefore
 * holds each set published with no person acting, and a desk still asks before
 * it prices from a set of its own.
 *
 * A curve withdrawal is decided by Market Risk, as a publish is, because taking
 * a curve out of use is the same risk decision read backwards. It does not
 * expire: a withdrawal nobody answers leaves a wrong set in use, so the ask must
 * stay visible rather than close in silence. It names no apply workflow either:
 * the market data service applies it through marketdata.v1.ops.withdraw_curve.
 *
 * A cut authorisation is decided by the function its occasion belongs to, so
 * the two kinds name different deciders: the end of day one is decided by
 * Finance, because Finance signs off data the firm produced, and the
 * verification one by Market Risk, because testing the firm's own marks is that
 * function's. Neither names a raise permission: the cut kind that points here is
 * what states the occasion, and the reporting service gates the take. Both
 * allow a hold, because an asker may be told "not yet", and neither expires
 * silently: an unanswered cut authorisation leaves no body in use, and the run
 * that looked for it says so. Neither names an apply workflow: the reporting
 * service stamps the cut as a role grant is stamped, by reconciliation.
 *
 * An engine run settings change is decided by the parts the kind names, one for
 * each number-changing group of settings, so the kind's own decide permission
 * reaches none of its deciders and is the Market Risk one because that function
 * owns the numbers. It names the apply workflow the reporting service registers,
 * because a proposal nobody applies leaves the version in force as it was and
 * the person who asked waiting.
 *
 * The maker and checker pair is per kind. The market data kinds name a raise
 * permission, and each names the code its own service's operations already
 * check: marketdata::curve_bootstrap:publish for the curve, the forward set and
 * the curve withdrawal, and marketdata::fx_vol_surface:publish for the surface.
 * A withdrawal is raised by the account that may publish the kind, as the
 * withdrawal journey states, so each names its publish's code. Every other kind
 * names none, which keeps the rule it had: the raise is the owning component's
 * to gate.
 *
 * A party fixing is stated by Operations and authorised by Operations, and the
 * request's own rule keeps the two apart: the person who decides is not the
 * person who asked. It names a raise permission, so the maker's half is the
 * kind's and not the screen's. It asks for a comment on an approval, because
 * the person who authorises a value the platform did not observe says why they
 * accept it. It does not expire: a day that waits for its fixing is a trade
 * that does not settle, and a timeout must not hide it. It names no apply
 * workflow and nothing applies it: the fixing is in force while its request is
 * approved, so reversing the approval takes it out of force in the same act.
 * No policy closes it without a person, in any tenant.
 *
 * A sign-up names no raise permission either: the registration raises it as it
 * writes the waiting account, so the door that admitted the person is the gate.
 * It names no apply workflow, because the apply is a person's act on the person's
 * page — the parties and the roles are chosen there, and a workflow could not
 * choose them. The decision permission is the one that act already requires.
 *
 * An engine comparison sign-off is decided by Market Risk, which owns the
 * numbers a new engine moves. Only the person who started the comparison may
 * raise it, which the reporting service checks, so the request's own rule keeps
 * that person from signing it off. It allows a hold and asks for a comment on
 * an approval, because the signer states why the unexpected differences are
 * acceptable. It does not expire: an engine nobody signs off stays unadopted,
 * and the ask must stay visible. It names no apply workflow: the approval is the
 * record, and the engine is adopted by moving a default or a pin.
 */

\echo '--- Approval Kinds ---'

insert into ores_inbox_approval_kinds_tbl (
    tenant_id, code, version, name, description, decide_permission_code,
    raise_permission_code,
    allows_hold, comment_on_approve, expires_after_days, apply_workflow_type,
    apply_window_hours, approvals_required, auto_approval_code, display_order,
    modified_by, performed_by, change_reason_code, change_commentary
) values
    (ores_utility_system_tenant_id_fn(), 'iam.role_grant', 0, 'Role request',
     'A person asks to be given a role', 'iam::roles:assign',
     null,
     false, false, 14, null, null, 1, 'none', 10,
     current_user, current_user, 'system.initial_load', 'Initial population of approval kinds'),
    (ores_utility_system_tenant_id_fn(), 'iam.account_signup', 0, 'Sign-up request',
     'A person signed in through a provider and waits for an account decision',
     'iam::accounts:update',
     null,
     false, false, 14, null, null, 1, 'none', 20,
     current_user, current_user, 'system.initial_load', 'Initial population of approval kinds'),
    (ores_utility_system_tenant_id_fn(), 'iam.write_by_agent', 0, 'Agent write',
     'An LLM agent asks to make a write for its person, who approves it first',
     'iam::agent_grants:create',
     null,
     false, false, 7, null, null, 1, 'none', 15,
     current_user, current_user, 'system.initial_load', 'Initial population of approval kinds'),
    (ores_utility_system_tenant_id_fn(), 'refdata.book_change', 0, 'Book change',
     'A person proposes changes to books', 'inbox::approvals:decide_operations',
     null,
     false, false, 14, 'book_apply_workflow', 24, 1, 'none', 20,
     current_user, current_user, 'system.initial_load', 'Initial population of approval kinds'),
    (ores_utility_system_tenant_id_fn(), 'refdata.portfolio_change', 0, 'Portfolio change',
     'A person proposes changes to portfolios', 'inbox::approvals:decide_operations',
     null,
     false, false, 14, 'portfolio_apply_workflow', 24, 1, 'none', 25,
     current_user, current_user, 'system.initial_load', 'Initial population of approval kinds'),
    (ores_utility_system_tenant_id_fn(), 'refdata.counterparty_change', 0, 'Counterparty change',
     'A person proposes changes to counterparties, their identifiers and the parties that may trade with them',
     'inbox::approvals:decide_operations',
     null,
     false, false, 14, 'counterparty_apply_workflow', 24, 1, 'none', 30,
     current_user, current_user, 'system.initial_load', 'Initial population of approval kinds'),
    (ores_utility_system_tenant_id_fn(), 'marketdata.curve_publish', 0, 'Curve publish',
     'A trader asks for a candidate curve to become the one the desk prices from',
     'inbox::approvals:decide_market_risk',
     'marketdata::curve_bootstrap:publish',
     true, false, 14, null, null, 1, 'system_tenant', 50,
     current_user, current_user, 'system.initial_load', 'Initial population of approval kinds'),
    (ores_utility_system_tenant_id_fn(), 'marketdata.fx_forward_publish', 0, 'FX forward publish',
     'A trader asks for a party''s FX forward set of a pair to become the one the desk prices from',
     'inbox::approvals:decide_market_risk',
     'marketdata::curve_bootstrap:publish',
     true, false, 14, null, null, 1, 'system_tenant', 52,
     current_user, current_user, 'system.initial_load', 'Initial population of approval kinds'),
    (ores_utility_system_tenant_id_fn(), 'marketdata.fx_vol_surface_publish', 0, 'FX volatility surface publish',
     'A trader asks for a party''s calibrated FX volatility surface to become the one the desk prices from',
     'inbox::approvals:decide_market_risk',
     'marketdata::fx_vol_surface:publish',
     true, false, 14, null, null, 1, 'system_tenant', 53,
     current_user, current_user, 'system.initial_load', 'Initial population of approval kinds'),
    (ores_utility_system_tenant_id_fn(), 'marketdata.ir_vol_surface_publish', 0, 'Interest rate volatility surface publish',
     'A trader asks for a party''s calibrated interest rate volatility surface to become the one the desk prices from',
     'inbox::approvals:decide_market_risk',
     'marketdata::ir_vol_surface:publish',
     true, false, 14, null, null, 1, 'system_tenant', 54,
     current_user, current_user, 'system.initial_load', 'Initial population of approval kinds'),
    (ores_utility_system_tenant_id_fn(), 'marketdata.curve_withdrawal', 0, 'Curve withdrawal',
     'A trader asks for a published curve to be taken out of use, with the reason kept against the act',
     'inbox::approvals:decide_market_risk',
     'marketdata::curve_bootstrap:publish',
     true, false, null, null, null, 1, 'none', 51,
     current_user, current_user, 'system.initial_load', 'Initial population of approval kinds'),
    (ores_utility_system_tenant_id_fn(), 'marketdata.fx_forward_withdrawal', 0, 'FX forward set withdrawal',
     'A trader asks for a party''s published FX forward set to be taken out of use, with the reason kept against the act',
     'inbox::approvals:decide_market_risk',
     'marketdata::curve_bootstrap:publish',
     true, false, null, null, null, 1, 'none', 55,
     current_user, current_user, 'system.initial_load', 'Initial population of approval kinds'),
    (ores_utility_system_tenant_id_fn(), 'marketdata.fx_vol_surface_withdrawal', 0, 'FX volatility surface withdrawal',
     'A trader asks for a party''s published FX volatility surface to be taken out of use, with the reason kept against the act',
     'inbox::approvals:decide_market_risk',
     'marketdata::fx_vol_surface:publish',
     true, false, null, null, null, 1, 'none', 56,
     current_user, current_user, 'system.initial_load', 'Initial population of approval kinds'),
    (ores_utility_system_tenant_id_fn(), 'marketdata.party_fixing', 0, 'Party fixing',
     'Operations states the fixing a day requires, with its reason and explanation, for a second person to authorise',
     'inbox::approvals:decide_operations',
     'marketdata::party_fixings:state',
     false, true, null, null, null, 1, 'none', 57,
     current_user, current_user, 'system.initial_load', 'Initial population of approval kinds'),
    (ores_utility_system_tenant_id_fn(), 'marketdata.party_fixing_withdrawal', 0, 'Party fixing withdrawal',
     'Operations asks for an authorised party fixing to be taken out of force, with the reason kept against the act',
     'inbox::approvals:decide_operations',
     'marketdata::party_fixings:state',
     false, true, null, null, null, 1, 'none', 58,
     current_user, current_user, 'system.initial_load', 'Initial population of approval kinds'),
    (ores_utility_system_tenant_id_fn(), 'trading.operational_authorisation', 0, 'Operational authorisation',
     'Operations is asked to release a live trade',
     'inbox::approvals:decide_operations',
     null,
     true, true, null, null, null, 1, 'none', 40,
     current_user, current_user, 'system.initial_load', 'Initial population of approval kinds'),
    (ores_utility_system_tenant_id_fn(), 'reporting.eod_cut_authorisation', 0, 'End of day cut authorisation',
     'A person asks for a cut of an end of day occasion to become the body the firm signs off',
     'inbox::approvals:decide_finance',
     null,
     true, false, 14, null, null, 1, 'none', 61,
     current_user, current_user, 'system.initial_load', 'Initial population of approval kinds'),
    (ores_utility_system_tenant_id_fn(), 'reporting.ipv_cut_authorisation', 0, 'Verification cut authorisation',
     'A person asks for an independent price verification cut to become the body the firm tests its marks against',
     'inbox::approvals:decide_market_risk',
     null,
     true, false, 14, null, null, 1, 'none', 62,
     current_user, current_user, 'system.initial_load', 'Initial population of approval kinds'),
    (ores_utility_system_tenant_id_fn(), 'reporting.engine_settings_change', 0, 'Engine run settings change',
     'A person proposes a change to a group of engine run settings that moves the numbers a run computes',
     'inbox::approvals:decide_market_risk',
     null,
     true, false, 14, 'engine_settings_apply_workflow', 24, 1, 'none', 60,
     current_user, current_user, 'system.initial_load', 'Initial population of approval kinds'),
    (ores_utility_system_tenant_id_fn(), 'reporting.engine_comparison_signoff', 0, 'Engine comparison sign-off',
     'A person asks for the comparison of two engines on one data body to be signed off',
     'inbox::approvals:decide_market_risk',
     null,
     true, true, null, null, null, 1, 'none', 63,
     current_user, current_user, 'system.initial_load', 'Initial population of approval kinds')
on conflict (tenant_id, code)
where valid_to = ores_utility_infinity_timestamp_fn()
do nothing;
