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
 * Badge System Population Script
 *
 * Seeds the database with badge severities, code domains, badge definitions,
 * and badge mappings. This is the single source of truth for all badge
 * visual metadata, migrated from the hardcoded values in BadgeColors.hpp
 * and ColorConstants.hpp.
 *
 * This script is idempotent (uses upsert functions).
 *
 * Severity codes align with Bootstrap 5 contextual classes.
 */

DO $$
BEGIN
    -- =============================================================================
    -- Badge Severities
    -- =============================================================================

    -- --- Badge Severities ---

    PERFORM ores_dq_badge_severities_upsert_fn(ores_utility_system_tenant_id_fn(),
        'secondary', 'Secondary', 'Muted or neutral state. No special attention required.', 1);

    PERFORM ores_dq_badge_severities_upsert_fn(ores_utility_system_tenant_id_fn(),
        'info', 'Info', 'Informational state. General context, no action needed.', 2);

    PERFORM ores_dq_badge_severities_upsert_fn(ores_utility_system_tenant_id_fn(),
        'success', 'Success', 'Positive or active state. Everything is in order.', 3);

    PERFORM ores_dq_badge_severities_upsert_fn(ores_utility_system_tenant_id_fn(),
        'warning', 'Warning', 'Caution state. Attention may be required.', 4);

    PERFORM ores_dq_badge_severities_upsert_fn(ores_utility_system_tenant_id_fn(),
        'danger', 'Danger', 'Error or critical state. Immediate attention required.', 5);

    PERFORM ores_dq_badge_severities_upsert_fn(ores_utility_system_tenant_id_fn(),
        'primary', 'Primary', 'Highlighted or primary action state.', 6);

    -- =============================================================================
    -- Code Domains
    -- =============================================================================

    -- --- Code Domains ---

    PERFORM ores_dq_code_domains_upsert_fn(ores_utility_system_tenant_id_fn(),
        'party_status', 'Party Status',
        'Lifecycle status codes for party and counterparty records.', 1);

    PERFORM ores_dq_code_domains_upsert_fn(ores_utility_system_tenant_id_fn(),
        'calendar_type', 'Calendar Type',
        'Classification codes for calendar records (public holiday, central bank meeting, financial centre, data release, other).', 60);

    PERFORM ores_dq_code_domains_upsert_fn(ores_utility_system_tenant_id_fn(),
        'party_type', 'Party Type',
        'Classification codes for party and counterparty records.', 30);

    PERFORM ores_dq_code_domains_upsert_fn(ores_utility_system_tenant_id_fn(),
        'book_status', 'Book Status',
        'Lifecycle status codes for book records.', 2);

    PERFORM ores_dq_code_domains_upsert_fn(ores_utility_system_tenant_id_fn(),
        'regulatory_book_type', 'Regulatory Book Type',
        'Basel III/IV FRTB trading book / banking book classification a book carries.', 19);

    PERFORM ores_dq_code_domains_upsert_fn(ores_utility_system_tenant_id_fn(),
        'is_sweepable', 'Sweepable',
        'Spot-sweep eligibility flag for a book (Yes, No).', 27);

    PERFORM ores_dq_code_domains_upsert_fn(ores_utility_system_tenant_id_fn(),
        'portfolio_status', 'Portfolio Status',
        'Lifecycle status codes for portfolio records.', 3);

    PERFORM ores_dq_code_domains_upsert_fn(ores_utility_system_tenant_id_fn(),
        'portfolio_type', 'Portfolio Type',
        'Type codes for portfolio records (Virtual, Physical).', 4);

    PERFORM ores_dq_code_domains_upsert_fn(ores_utility_system_tenant_id_fn(),
        'book_type', 'Book Type',
        'Type codes for book records (Trading, Banking).', 5);

    PERFORM ores_dq_code_domains_upsert_fn(ores_utility_system_tenant_id_fn(),
        'login_status', 'Login Status',
        'Login activity status for user accounts (Never, Old, Recent, Online).', 6);

    PERFORM ores_dq_code_domains_upsert_fn(ores_utility_system_tenant_id_fn(),
        'account_locked', 'Account Locked',
        'Account lock status (Locked, Unlocked).', 7);

    PERFORM ores_dq_code_domains_upsert_fn(ores_utility_system_tenant_id_fn(),
        'compute_task_state', 'Compute Task State',
        'State codes for compute task records.', 8);

    PERFORM ores_dq_code_domains_upsert_fn(ores_utility_system_tenant_id_fn(),
        'compute_task_outcome', 'Compute Task Outcome',
        'Outcome codes for completed compute tasks.', 9);

    PERFORM ores_dq_code_domains_upsert_fn(ores_utility_system_tenant_id_fn(),
        'report_concurrency_policy', 'Report Concurrency Policy',
        'Concurrency policy codes for report definitions (Skip, Queue, Fail).', 10);

    PERFORM ores_dq_code_domains_upsert_fn(ores_utility_system_tenant_id_fn(),
        'report_fsm_state', 'Report FSM State',
        'FSM lifecycle state codes for report definitions.', 11);

    PERFORM ores_dq_code_domains_upsert_fn(ores_utility_system_tenant_id_fn(),
        'tenant_status', 'Tenant Status',
        'Lifecycle status codes for tenant records (bootstrapping, active, suspended, terminated).', 15);

    PERFORM ores_dq_code_domains_upsert_fn(ores_utility_system_tenant_id_fn(),
        'dq_origin', 'DQ Origin',
        'Data quality origin dimension codes.', 12);

    PERFORM ores_dq_code_domains_upsert_fn(ores_utility_system_tenant_id_fn(),
        'dq_nature', 'DQ Nature',
        'Data quality nature dimension codes.', 13);

    PERFORM ores_dq_code_domains_upsert_fn(ores_utility_system_tenant_id_fn(),
        'dq_treatment', 'DQ Treatment',
        'Data quality treatment dimension codes.', 14);

    -- =============================================================================
    -- Badge Definitions
    -- Colours migrated from ColorConstants.hpp and BadgeColors.hpp.
    -- text_colour is always #ffffff (white) for all current badges.
    -- =============================================================================

    -- --- Badge Definitions ---

    -- Reserved fallback: rendered by BadgeCache::fallback() whenever a
    -- badge_key/entity_code pair has no matching badge_mapping row, so the
    -- fallback is data-driven and shared by every client instead of each one
    -- hardcoding ColorConstants::badge_fallback. Same orange used by that
    -- former constant for visual continuity; display_order 0 keeps it first
    -- in any listing. Deliberately not reused by any real domain mapping
    -- below -- __unmapped__ must stay reserved so it never gets a
    -- legitimate meaning that would collide with the "no mapping found"
    -- signal.
    PERFORM ores_dq_badge_definitions_upsert_fn(ores_utility_system_tenant_id_fn(),
        '__unmapped__', 'Unmapped', 'Reserved fallback for a code with no matching badge_mapping row.',
        '#f97316', '#ffffff', 'warning', 'badge bg-warning', 0);

    -- Status: Active
    PERFORM ores_dq_badge_definitions_upsert_fn(ores_utility_system_tenant_id_fn(),
        'active', 'Active', 'Record is active and operational.',
        '#22c55e', '#ffffff', 'success', 'badge bg-success', 1);

    -- Status: Inactive / Closed
    PERFORM ores_dq_badge_definitions_upsert_fn(ores_utility_system_tenant_id_fn(),
        'inactive', 'Inactive', 'Record is inactive or not operational.',
        '#6b7280', '#ffffff', 'secondary', 'badge bg-secondary', 2);

    -- Status: Frozen
    PERFORM ores_dq_badge_definitions_upsert_fn(ores_utility_system_tenant_id_fn(),
        'frozen', 'Frozen', 'Record is frozen; no changes permitted.',
        '#eab308', '#ffffff', 'warning', 'badge bg-warning', 3);

    -- Status: Pending
    PERFORM ores_dq_badge_definitions_upsert_fn(ores_utility_system_tenant_id_fn(),
        'pending', 'Pending', 'Record is awaiting processing or approval.',
        '#3b82f6', '#ffffff', 'info', 'badge bg-info', 4);

    -- Entity type: Virtual / Portfolio
    PERFORM ores_dq_badge_definitions_upsert_fn(ores_utility_system_tenant_id_fn(),
        'type_virtual', 'Virtual', 'Entity is a virtual construct.',
        '#7c3aed', '#ffffff', 'primary', 'badge bg-primary', 5);

    -- Entity type: Physical / Trading
    PERFORM ores_dq_badge_definitions_upsert_fn(ores_utility_system_tenant_id_fn(),
        'type_physical', 'Physical', 'Entity is a physical construct.',
        '#3b82f6', '#ffffff', 'info', 'badge bg-info', 6);

    -- Login status: Online
    PERFORM ores_dq_badge_definitions_upsert_fn(ores_utility_system_tenant_id_fn(),
        'login_online', 'Online', 'User is currently logged in.',
        '#22c55e', '#ffffff', 'success', 'badge bg-success', 7);

    -- Login status: Recent
    PERFORM ores_dq_badge_definitions_upsert_fn(ores_utility_system_tenant_id_fn(),
        'login_recent', 'Recent', 'User logged in recently.',
        '#3b82f6', '#ffffff', 'info', 'badge bg-info', 8);

    -- Login status: Old
    PERFORM ores_dq_badge_definitions_upsert_fn(ores_utility_system_tenant_id_fn(),
        'login_old', 'Old', 'User has not logged in for a long time.',
        '#eab308', '#ffffff', 'warning', 'badge bg-warning', 9);

    -- Login status: Never
    PERFORM ores_dq_badge_definitions_upsert_fn(ores_utility_system_tenant_id_fn(),
        'login_never', 'Never', 'User has never logged in.',
        '#6b7280', '#ffffff', 'secondary', 'badge bg-secondary', 10);

    -- Account: Locked
    PERFORM ores_dq_badge_definitions_upsert_fn(ores_utility_system_tenant_id_fn(),
        'account_locked', 'Locked', 'Account is locked and cannot be used.',
        '#ef4444', '#ffffff', 'danger', 'badge bg-danger', 11);

    -- Account: Unlocked (positive state — gray is reserved for inactive/negative)
    PERFORM ores_dq_badge_definitions_upsert_fn(ores_utility_system_tenant_id_fn(),
        'account_unlocked', 'Unlocked', 'Account is unlocked and accessible.',
        '#22c55e', '#ffffff', 'success', 'badge bg-success', 12);

    -- Compute task outcome: Success
    PERFORM ores_dq_badge_definitions_upsert_fn(ores_utility_system_tenant_id_fn(),
        'outcome_success', 'Success', 'Task completed successfully.',
        '#22c55e', '#ffffff', 'success', 'badge bg-success', 13);

    -- Compute task outcome: Failed
    PERFORM ores_dq_badge_definitions_upsert_fn(ores_utility_system_tenant_id_fn(),
        'outcome_failed', 'Failed', 'Task failed to complete.',
        '#ef4444', '#ffffff', 'danger', 'badge bg-danger', 14);

    -- Compute task outcome: No Reply
    PERFORM ores_dq_badge_definitions_upsert_fn(ores_utility_system_tenant_id_fn(),
        'outcome_no_reply', 'No Reply', 'Task received no reply from worker.',
        '#eab308', '#ffffff', 'warning', 'badge bg-warning', 15);

    -- Compute task state: Running
    PERFORM ores_dq_badge_definitions_upsert_fn(ores_utility_system_tenant_id_fn(),
        'state_running', 'Running', 'Task is currently executing.',
        '#0ea5e9', '#ffffff', 'info', 'badge bg-info', 16);

    -- Compute task state: Done (completed — gray is reserved for inactive/negative)
    PERFORM ores_dq_badge_definitions_upsert_fn(ores_utility_system_tenant_id_fn(),
        'state_done', 'Done', 'Task has completed.',
        '#22c55e', '#ffffff', 'success', 'badge bg-success', 17);

    -- Concurrency policy: Skip
    PERFORM ores_dq_badge_definitions_upsert_fn(ores_utility_system_tenant_id_fn(),
        'policy_skip', 'Skip', 'Skip overlapping executions.',
        '#eab308', '#ffffff', 'warning', 'badge bg-warning', 18);

    -- Concurrency policy: Queue
    PERFORM ores_dq_badge_definitions_upsert_fn(ores_utility_system_tenant_id_fn(),
        'policy_queue', 'Queue', 'Queue overlapping executions.',
        '#3b82f6', '#ffffff', 'info', 'badge bg-info', 19);

    -- Concurrency policy: Fail
    PERFORM ores_dq_badge_definitions_upsert_fn(ores_utility_system_tenant_id_fn(),
        'policy_fail', 'Fail', 'Fail on overlapping executions.',
        '#ef4444', '#ffffff', 'danger', 'badge bg-danger', 20);

    -- Report FSM: Draft
    PERFORM ores_dq_badge_definitions_upsert_fn(ores_utility_system_tenant_id_fn(),
        'fsm_draft', 'Draft', 'Report definition is in draft state.',
        '#6b7280', '#ffffff', 'secondary', 'badge bg-secondary', 21);

    -- Report FSM: Active (reuses 'active' badge for consistency)
    -- (mapped via badge_mappings to existing 'active' badge)

    -- Report FSM: Suspended
    PERFORM ores_dq_badge_definitions_upsert_fn(ores_utility_system_tenant_id_fn(),
        'fsm_suspended', 'Suspended', 'Report definition is suspended.',
        '#eab308', '#ffffff', 'warning', 'badge bg-warning', 22);

    -- Archived (generic; shared by workspace, report definitions, etc.)
    PERFORM ores_dq_badge_definitions_upsert_fn(ores_utility_system_tenant_id_fn(),
        'archived', 'Archived', 'Record has been archived and is no longer active.',
        '#ef4444', '#ffffff', 'danger', 'badge bg-danger', 23);

    -- DQ Origin: Primary
    PERFORM ores_dq_badge_definitions_upsert_fn(ores_utility_system_tenant_id_fn(),
        'origin_primary', 'Primary', 'Data originates from a primary source.',
        '#3b82f6', '#ffffff', 'info', 'badge bg-info', 24);

    -- DQ Origin: Derived
    PERFORM ores_dq_badge_definitions_upsert_fn(ores_utility_system_tenant_id_fn(),
        'origin_derived', 'Derived', 'Data is derived from another source.',
        '#8b5cf6', '#ffffff', 'primary', 'badge bg-primary', 25);

    -- DQ Nature: Actual
    PERFORM ores_dq_badge_definitions_upsert_fn(ores_utility_system_tenant_id_fn(),
        'nature_actual', 'Actual', 'Real-world data.',
        '#22c55e', '#ffffff', 'success', 'badge bg-success', 26);

    -- DQ Nature: Estimated
    PERFORM ores_dq_badge_definitions_upsert_fn(ores_utility_system_tenant_id_fn(),
        'nature_estimated', 'Estimated', 'Data is an estimation.',
        '#eab308', '#ffffff', 'warning', 'badge bg-warning', 27);

    -- DQ Nature: Simulated
    PERFORM ores_dq_badge_definitions_upsert_fn(ores_utility_system_tenant_id_fn(),
        'nature_simulated', 'Simulated', 'Data is simulated.',
        '#ec4899', '#ffffff', 'primary', 'badge bg-primary', 28);

    -- DQ Treatment: Raw
    PERFORM ores_dq_badge_definitions_upsert_fn(ores_utility_system_tenant_id_fn(),
        'treatment_raw', 'Raw', 'Data has not been processed.',
        '#6b7280', '#ffffff', 'secondary', 'badge bg-secondary', 29);

    -- DQ Treatment: Cleaned
    PERFORM ores_dq_badge_definitions_upsert_fn(ores_utility_system_tenant_id_fn(),
        'treatment_cleaned', 'Cleaned', 'Data has been cleaned.',
        '#0ea5e9', '#ffffff', 'info', 'badge bg-info', 30);

    -- DQ Treatment: Enriched
    PERFORM ores_dq_badge_definitions_upsert_fn(ores_utility_system_tenant_id_fn(),
        'treatment_enriched', 'Enriched', 'Data has been enriched with additional context.',
        '#a855f7', '#ffffff', 'primary', 'badge bg-primary', 31);

    -- Tenant Status: Bootstrapping (provisioning wizards not yet run)
    PERFORM ores_dq_badge_definitions_upsert_fn(ores_utility_system_tenant_id_fn(),
        'tenant_bootstrapping', 'Bootstrapping', 'Tenant is awaiting initial provisioning wizard run.',
        '#0ea5e9', '#ffffff', 'info', 'badge bg-info', 32);

    -- Account Type: User
    PERFORM ores_dq_badge_definitions_upsert_fn(ores_utility_system_tenant_id_fn(),
        'account_type_user', 'User', 'Human user account.',
        '#3b82f6', '#ffffff', 'info', 'badge bg-info', 33);

    -- Account Type: Service (teal — gray is reserved for inactive/negative)
    PERFORM ores_dq_badge_definitions_upsert_fn(ores_utility_system_tenant_id_fn(),
        'account_type_service', 'Service', 'Service account for non-human processes.',
        '#14b8a6', '#ffffff', 'info', 'badge bg-info', 34);

    -- Account Type: Algorithm
    PERFORM ores_dq_badge_definitions_upsert_fn(ores_utility_system_tenant_id_fn(),
        'account_type_algorithm', 'Algorithm', 'Account for automated algorithms.',
        '#eab308', '#ffffff', 'warning', 'badge bg-warning', 35);

    -- Account Type: LLM
    PERFORM ores_dq_badge_definitions_upsert_fn(ores_utility_system_tenant_id_fn(),
        'account_type_llm', 'LLM', 'Account for Large Language Model agents.',
        '#7c3aed', '#ffffff', 'primary', 'badge bg-primary', 36);

    -- Currency pair classification: a purely descriptive liquidity tier,
    -- not a status -- deliberately NOT green/amber/red (RAG is reserved for
    -- genuine health/outcome/caution semantics; see ux_language.org rule 3).
    -- Dedicated (not shared with other domains) so this stays true even if
    -- an unrelated domain's badge colour changes later. Four clearly
    -- separated hues (blue/teal/violet/sky), not adjacent shades of the
    -- same hue (an earlier version used two violets that read as
    -- near-identical) and not pink (too close to red at this saturation).
    PERFORM ores_dq_badge_definitions_upsert_fn(ores_utility_system_tenant_id_fn(),
        'classification_major', 'Major', 'Major currency pair (most liquid tier).',
        '#3b82f6', '#ffffff', 'info', 'badge bg-info', 37);
    PERFORM ores_dq_badge_definitions_upsert_fn(ores_utility_system_tenant_id_fn(),
        'classification_minor', 'Minor', 'Minor currency pair (mid liquidity tier).',
        '#14b8a6', '#ffffff', 'info', 'badge bg-info', 38);
    PERFORM ores_dq_badge_definitions_upsert_fn(ores_utility_system_tenant_id_fn(),
        'classification_exotic', 'Exotic', 'Exotic currency pair (least liquid tier).',
        '#7c3aed', '#ffffff', 'primary', 'badge bg-primary', 39);
    PERFORM ores_dq_badge_definitions_upsert_fn(ores_utility_system_tenant_id_fn(),
        'classification_commodity', 'Commodity', 'Commodity-linked currency pair.',
        '#0ea5e9', '#ffffff', 'info', 'badge bg-info', 40);

    PERFORM ores_dq_badge_definitions_upsert_fn(ores_utility_system_tenant_id_fn(),
        'nature_fiat', 'Fiat', 'Government-issued currency not backed by a commodity.',
        '#3b82f6', '#ffffff', 'info', 'badge bg-info', 41);
    PERFORM ores_dq_badge_definitions_upsert_fn(ores_utility_system_tenant_id_fn(),
        'nature_commodity_currency', 'Commodity Currency', 'Currency backed by or representing a physical commodity.',
        '#eab308', '#ffffff', 'warning', 'badge bg-warning', 42);
    PERFORM ores_dq_badge_definitions_upsert_fn(ores_utility_system_tenant_id_fn(),
        'nature_synthetic', 'Synthetic', 'Artificially constructed currency or index.',
        '#8b5cf6', '#ffffff', 'primary', 'badge bg-primary', 43);
    PERFORM ores_dq_badge_definitions_upsert_fn(ores_utility_system_tenant_id_fn(),
        'nature_supranational', 'Supranational', 'Currency issued by a multi-national authority.',
        '#14b8a6', '#ffffff', 'info', 'badge bg-info', 44);

    PERFORM ores_dq_badge_definitions_upsert_fn(ores_utility_system_tenant_id_fn(),
        'calendar_type_public_holiday', 'Public Holiday', 'A business-day/holiday calendar for a country, currency, or supranational region.',
        '#3b82f6', '#ffffff', 'info', 'badge bg-info', 60);
    PERFORM ores_dq_badge_definitions_upsert_fn(ores_utility_system_tenant_id_fn(),
        'calendar_type_central_bank_meeting', 'Central Bank Meeting', 'A calendar of a central bank''s scheduled policy-meeting dates.',
        '#8b5cf6', '#ffffff', 'primary', 'badge bg-primary', 61);
    PERFORM ores_dq_badge_definitions_upsert_fn(ores_utility_system_tenant_id_fn(),
        'calendar_type_financial_centre', 'Financial Centre', 'A business-day calendar for a specific financial centre or exchange.',
        '#22c55e', '#ffffff', 'success', 'badge bg-success', 62);
    PERFORM ores_dq_badge_definitions_upsert_fn(ores_utility_system_tenant_id_fn(),
        'calendar_type_data_release', 'Data Release', 'A calendar of scheduled macroeconomic data release dates.',
        '#eab308', '#ffffff', 'warning', 'badge bg-warning', 63);
    PERFORM ores_dq_badge_definitions_upsert_fn(ores_utility_system_tenant_id_fn(),
        'calendar_type_other', 'Other', 'A calendar not classified under any other calendar type.',
        '#6b7280', '#ffffff', 'secondary', 'badge bg-secondary', 64);

    PERFORM ores_dq_badge_definitions_upsert_fn(ores_utility_system_tenant_id_fn(),
        'tier_g10', 'G10', 'Major currency with deep liquidity and tight spreads.',
        '#22c55e', '#ffffff', 'success', 'badge bg-success', 45);
    PERFORM ores_dq_badge_definitions_upsert_fn(ores_utility_system_tenant_id_fn(),
        'tier_emerging', 'Emerging', 'Currency from a developing economy with moderate liquidity.',
        '#3b82f6', '#ffffff', 'info', 'badge bg-info', 46);
    PERFORM ores_dq_badge_definitions_upsert_fn(ores_utility_system_tenant_id_fn(),
        'tier_exotic', 'Exotic Tier', 'Thinly traded currency with wide spreads.',
        '#7c3aed', '#ffffff', 'primary', 'badge bg-primary', 47);
    PERFORM ores_dq_badge_definitions_upsert_fn(ores_utility_system_tenant_id_fn(),
        'tier_frontier', 'Frontier', 'Currency from a frontier market with limited convertibility.',
        '#eab308', '#ffffff', 'warning', 'badge bg-warning', 48);
    PERFORM ores_dq_badge_definitions_upsert_fn(ores_utility_system_tenant_id_fn(),
        'tier_historical', 'Historical', 'Currency no longer in active use.',
        '#6b7280', '#ffffff', 'secondary', 'badge bg-secondary', 49);

    -- Book purpose type, business unit type, contact type, ledger feed
    -- type, leg type, purpose type, rounding type, tenor anchor: all
    -- purely descriptive classifications, not lifecycle/status codes --
    -- deliberately NOT green/amber/red (RAG is reserved for genuine
    -- status semantics; see ux_language.org rule 3). Uses the
    -- Blue/Teal/Violet/Purple/Fuchsia/Pink/Indigo/Sky/Slate
    -- "classification" family instead, cycled per domain. Gray is used
    -- only where the value genuinely means "none/no" (Test, the
    -- ledger_feed_type/tenor_anchor None/NONE values), consistent with
    -- gray's "inactive only" reservation (rule 1).
    PERFORM ores_dq_badge_definitions_upsert_fn(ores_utility_system_tenant_id_fn(),
        'book_purpose_type_funding', 'Funding', 'Book used for funding purposes.',
        '#3b82f6', '#ffffff', 'info', 'badge bg-info', 65);
    PERFORM ores_dq_badge_definitions_upsert_fn(ores_utility_system_tenant_id_fn(),
        'book_purpose_type_remittance_target', 'Remittance Target', 'Book that receives remitted balances.',
        '#14b8a6', '#ffffff', 'info', 'badge bg-info', 66);
    PERFORM ores_dq_badge_definitions_upsert_fn(ores_utility_system_tenant_id_fn(),
        'book_purpose_type_reserve', 'Reserve', 'Book holding reserve balances.',
        '#7c3aed', '#ffffff', 'primary', 'badge bg-primary', 67);
    PERFORM ores_dq_badge_definitions_upsert_fn(ores_utility_system_tenant_id_fn(),
        'book_purpose_type_sales', 'Sales', 'Book used for client sales activity.',
        '#8b5cf6', '#ffffff', 'primary', 'badge bg-primary', 68);
    PERFORM ores_dq_badge_definitions_upsert_fn(ores_utility_system_tenant_id_fn(),
        'book_purpose_type_sweep_target', 'Sweep Target', 'Book that receives spot-swept balances.',
        '#a855f7', '#ffffff', 'primary', 'badge bg-primary', 69);
    PERFORM ores_dq_badge_definitions_upsert_fn(ores_utility_system_tenant_id_fn(),
        'book_purpose_type_test', 'Test', 'Book used for testing, not production activity.',
        '#6b7280', '#ffffff', 'secondary', 'badge bg-secondary', 70);
    PERFORM ores_dq_badge_definitions_upsert_fn(ores_utility_system_tenant_id_fn(),
        'book_purpose_type_trading', 'Trading', 'Book used for trading activity.',
        '#ec4899', '#ffffff', 'primary', 'badge bg-primary', 71);
    PERFORM ores_dq_badge_definitions_upsert_fn(ores_utility_system_tenant_id_fn(),
        'book_purpose_type_wash', 'Wash', 'Book used for wash/internal offsetting trades.',
        '#6366f1', '#ffffff', 'primary', 'badge bg-primary', 72);
    PERFORM ores_dq_badge_definitions_upsert_fn(ores_utility_system_tenant_id_fn(),
        'book_purpose_type_write_off', 'Write-off', 'Book used to write off balances.',
        '#0ea5e9', '#ffffff', 'info', 'badge bg-info', 73);

    PERFORM ores_dq_badge_definitions_upsert_fn(ores_utility_system_tenant_id_fn(),
        'business_unit_type_branch', 'Branch', 'A geographic branch business unit.',
        '#3b82f6', '#ffffff', 'info', 'badge bg-info', 74);
    PERFORM ores_dq_badge_definitions_upsert_fn(ores_utility_system_tenant_id_fn(),
        'business_unit_type_business_area', 'Business Area', 'A broad business-area business unit.',
        '#14b8a6', '#ffffff', 'info', 'badge bg-info', 75);
    PERFORM ores_dq_badge_definitions_upsert_fn(ores_utility_system_tenant_id_fn(),
        'business_unit_type_cost_centre', 'Cost Centre', 'A cost-centre business unit.',
        '#7c3aed', '#ffffff', 'primary', 'badge bg-primary', 76);
    PERFORM ores_dq_badge_definitions_upsert_fn(ores_utility_system_tenant_id_fn(),
        'business_unit_type_desk', 'Desk', 'A trading-desk business unit.',
        '#8b5cf6', '#ffffff', 'primary', 'badge bg-primary', 77);
    PERFORM ores_dq_badge_definitions_upsert_fn(ores_utility_system_tenant_id_fn(),
        'business_unit_type_division', 'Division', 'A divisional business unit.',
        '#a855f7', '#ffffff', 'primary', 'badge bg-primary', 78);

    PERFORM ores_dq_badge_definitions_upsert_fn(ores_utility_system_tenant_id_fn(),
        'contact_type_billing', 'Billing', 'A billing contact.',
        '#3b82f6', '#ffffff', 'info', 'badge bg-info', 79);
    PERFORM ores_dq_badge_definitions_upsert_fn(ores_utility_system_tenant_id_fn(),
        'contact_type_legal', 'Legal', 'A legal contact.',
        '#14b8a6', '#ffffff', 'info', 'badge bg-info', 80);
    PERFORM ores_dq_badge_definitions_upsert_fn(ores_utility_system_tenant_id_fn(),
        'contact_type_operations', 'Operations', 'An operations contact.',
        '#7c3aed', '#ffffff', 'primary', 'badge bg-primary', 81);
    PERFORM ores_dq_badge_definitions_upsert_fn(ores_utility_system_tenant_id_fn(),
        'contact_type_settlement', 'Settlement', 'A settlement contact.',
        '#8b5cf6', '#ffffff', 'primary', 'badge bg-primary', 82);

    PERFORM ores_dq_badge_definitions_upsert_fn(ores_utility_system_tenant_id_fn(),
        'ledger_feed_type_automatic', 'Automatic', 'Ledger is fed automatically.',
        '#3b82f6', '#ffffff', 'info', 'badge bg-info', 83);
    PERFORM ores_dq_badge_definitions_upsert_fn(ores_utility_system_tenant_id_fn(),
        'ledger_feed_type_manual', 'Manual', 'Ledger is fed manually.',
        '#14b8a6', '#ffffff', 'info', 'badge bg-info', 84);
    PERFORM ores_dq_badge_definitions_upsert_fn(ores_utility_system_tenant_id_fn(),
        'ledger_feed_type_none', 'No Feed', 'Ledger has no feed configured.',
        '#6b7280', '#ffffff', 'secondary', 'badge bg-secondary', 85);

    PERFORM ores_dq_badge_definitions_upsert_fn(ores_utility_system_tenant_id_fn(),
        'valuation_route_grid', 'Grid', 'The engine values the book.',
        '#3b82f6', '#ffffff', 'info', 'badge bg-info', 142);
    PERFORM ores_dq_badge_definitions_upsert_fn(ores_utility_system_tenant_id_fn(),
        'valuation_route_manual', 'Manual Mark', 'The book is valued from an external mark.',
        '#f59e0b', '#ffffff', 'warning', 'badge bg-warning', 143);
    PERFORM ores_dq_badge_definitions_upsert_fn(ores_utility_system_tenant_id_fn(),
        'valuation_route_none', 'Not Valued', 'The book is not valued.',
        '#6b7280', '#ffffff', 'secondary', 'badge bg-secondary', 144);

    PERFORM ores_dq_badge_definitions_upsert_fn(ores_utility_system_tenant_id_fn(),
        'leg_type_asset_swap', 'Asset Swap', 'An asset swap trade leg.',
        '#3b82f6', '#ffffff', 'info', 'badge bg-info', 86);
    PERFORM ores_dq_badge_definitions_upsert_fn(ores_utility_system_tenant_id_fn(),
        'leg_type_cms', 'CMS', 'A constant maturity swap trade leg.',
        '#14b8a6', '#ffffff', 'info', 'badge bg-info', 87);
    PERFORM ores_dq_badge_definitions_upsert_fn(ores_utility_system_tenant_id_fn(),
        'leg_type_cms_spread', 'CMS Spread', 'A CMS spread trade leg.',
        '#7c3aed', '#ffffff', 'primary', 'badge bg-primary', 88);
    PERFORM ores_dq_badge_definitions_upsert_fn(ores_utility_system_tenant_id_fn(),
        'leg_type_cpi', 'CPI', 'A CPI-linked trade leg.',
        '#8b5cf6', '#ffffff', 'primary', 'badge bg-primary', 89);
    PERFORM ores_dq_badge_definitions_upsert_fn(ores_utility_system_tenant_id_fn(),
        'leg_type_digital_cms', 'Digital CMS', 'A digital CMS trade leg.',
        '#a855f7', '#ffffff', 'primary', 'badge bg-primary', 90);
    PERFORM ores_dq_badge_definitions_upsert_fn(ores_utility_system_tenant_id_fn(),
        'leg_type_fixed', 'Fixed', 'A fixed-rate trade leg.',
        '#ec4899', '#ffffff', 'primary', 'badge bg-primary', 91);
    PERFORM ores_dq_badge_definitions_upsert_fn(ores_utility_system_tenant_id_fn(),
        'leg_type_floating', 'Floating', 'A floating-rate trade leg.',
        '#6366f1', '#ffffff', 'primary', 'badge bg-primary', 92);
    PERFORM ores_dq_badge_definitions_upsert_fn(ores_utility_system_tenant_id_fn(),
        'leg_type_ois', 'OIS', 'An overnight index swap trade leg.',
        '#0ea5e9', '#ffffff', 'info', 'badge bg-info', 93);
    PERFORM ores_dq_badge_definitions_upsert_fn(ores_utility_system_tenant_id_fn(),
        'leg_type_yoy', 'YoY', 'A year-on-year inflation trade leg.',
        '#64748b', '#ffffff', 'secondary', 'badge bg-secondary', 94);
    -- ZeroCoupon reuses the CMS badge colour -- the classification
    -- family (9 hues) is one short of leg_type's 10 distinct values.
    PERFORM ores_dq_badge_definitions_upsert_fn(ores_utility_system_tenant_id_fn(),
        'leg_type_zero_coupon', 'Zero Coupon', 'A zero coupon trade leg.',
        '#14b8a6', '#ffffff', 'info', 'badge bg-info', 95);

    PERFORM ores_dq_badge_definitions_upsert_fn(ores_utility_system_tenant_id_fn(),
        'purpose_type_client_reporting', 'Client Reporting', 'Portfolio used for client-facing reporting.',
        '#3b82f6', '#ffffff', 'info', 'badge bg-info', 96);
    PERFORM ores_dq_badge_definitions_upsert_fn(ores_utility_system_tenant_id_fn(),
        'purpose_type_internal', 'Internal', 'Portfolio used for internal purposes.',
        '#14b8a6', '#ffffff', 'info', 'badge bg-info', 97);
    PERFORM ores_dq_badge_definitions_upsert_fn(ores_utility_system_tenant_id_fn(),
        'purpose_type_regulatory', 'Regulatory', 'Portfolio used for regulatory capital and compliance reporting.',
        '#7c3aed', '#ffffff', 'primary', 'badge bg-primary', 98);
    PERFORM ores_dq_badge_definitions_upsert_fn(ores_utility_system_tenant_id_fn(),
        'purpose_type_risk', 'Risk', 'Portfolio used for risk management purposes.',
        '#8b5cf6', '#ffffff', 'primary', 'badge bg-primary', 99);

    PERFORM ores_dq_badge_definitions_upsert_fn(ores_utility_system_tenant_id_fn(),
        'rounding_type_ceiling', 'Ceiling', 'Always rounds up to the next increment.',
        '#3b82f6', '#ffffff', 'info', 'badge bg-info', 100);
    PERFORM ores_dq_badge_definitions_upsert_fn(ores_utility_system_tenant_id_fn(),
        'rounding_type_closest', 'Closest', 'Rounds to the nearest increment.',
        '#14b8a6', '#ffffff', 'info', 'badge bg-info', 101);
    PERFORM ores_dq_badge_definitions_upsert_fn(ores_utility_system_tenant_id_fn(),
        'rounding_type_down', 'Down', 'Always rounds down to the previous increment.',
        '#7c3aed', '#ffffff', 'primary', 'badge bg-primary', 102);
    PERFORM ores_dq_badge_definitions_upsert_fn(ores_utility_system_tenant_id_fn(),
        'rounding_type_floor', 'Floor', 'Always rounds down to the floor increment.',
        '#8b5cf6', '#ffffff', 'primary', 'badge bg-primary', 103);
    PERFORM ores_dq_badge_definitions_upsert_fn(ores_utility_system_tenant_id_fn(),
        'rounding_type_up', 'Up', 'Always rounds up to the next increment.',
        '#a855f7', '#ffffff', 'primary', 'badge bg-primary', 104);

    PERFORM ores_dq_badge_definitions_upsert_fn(ores_utility_system_tenant_id_fn(),
        'tenor_anchor_imm_roll', 'IMM Roll', 'Tenor anchored to an IMM roll date.',
        '#3b82f6', '#ffffff', 'info', 'badge bg-info', 105);
    PERFORM ores_dq_badge_definitions_upsert_fn(ores_utility_system_tenant_id_fn(),
        'tenor_anchor_near_leg', 'Near Leg', 'Tenor anchored to the near leg of an FX swap.',
        '#14b8a6', '#ffffff', 'info', 'badge bg-info', 106);
    PERFORM ores_dq_badge_definitions_upsert_fn(ores_utility_system_tenant_id_fn(),
        'tenor_anchor_none', 'No Anchor', 'Tenor has no special anchor.',
        '#6b7280', '#ffffff', 'secondary', 'badge bg-secondary', 107);
    PERFORM ores_dq_badge_definitions_upsert_fn(ores_utility_system_tenant_id_fn(),
        'tenor_anchor_spot', 'Spot', 'Tenor anchored to the spot date.',
        '#7c3aed', '#ffffff', 'primary', 'badge bg-primary', 108);
    PERFORM ores_dq_badge_definitions_upsert_fn(ores_utility_system_tenant_id_fn(),
        'tenor_anchor_today', 'Today', 'Tenor anchored to today''s date.',
        '#8b5cf6', '#ffffff', 'primary', 'badge bg-primary', 109);
    PERFORM ores_dq_badge_definitions_upsert_fn(ores_utility_system_tenant_id_fn(),
        'tenor_anchor_tomorrow', 'Tomorrow', 'Tenor anchored to tomorrow''s date.',
        '#a855f7', '#ffffff', 'primary', 'badge bg-primary', 110);

    -- Tenant Types: the kind of tenant a roster row is
    PERFORM ores_dq_badge_definitions_upsert_fn(ores_utility_system_tenant_id_fn(),
        'tenant_type_system', 'System', 'The deployment''s own bookkeeping tenant.',
        '#475569', '#ffffff', 'secondary', 'badge bg-secondary', 111);
    PERFORM ores_dq_badge_definitions_upsert_fn(ores_utility_system_tenant_id_fn(),
        'tenant_type_production', 'Production', 'A real customer organisation with strict operational controls.',
        '#2563eb', '#ffffff', 'info', 'badge bg-info', 112);
    PERFORM ores_dq_badge_definitions_upsert_fn(ores_utility_system_tenant_id_fn(),
        'tenant_type_evaluation', 'Evaluation', 'A realistic environment for demos, QA and evaluation.',
        '#7c3aed', '#ffffff', 'primary', 'badge bg-primary', 113);
    PERFORM ores_dq_badge_definitions_upsert_fn(ores_utility_system_tenant_id_fn(),
        'tenant_type_automation', 'Automation', 'Automated test infrastructure, not a real tenant.',
        '#9ca3af', '#ffffff', 'secondary', 'badge bg-secondary', 114);

    -- The curve blueprint screens: the role a blueprint plays in its family,
    -- the method that joins its pillars, the day count it applies, the
    -- convention its pillars resolve their dates under, the instrument role of
    -- one pillar, and the state of a set published from it. The colours are the
    -- palette's own, and the role carries two of them because the value says
    -- which curve a curve depends on.
    PERFORM ores_dq_badge_definitions_upsert_fn(ores_utility_system_tenant_id_fn(),
        'curve_family_role_funding', 'Funding curve', 'The discounting anchor curve of its family. A badge name is unique per tenant, so this one says which kind of funding it is.',
        '#22c55e', '#ffffff', 'success', 'badge bg-success', 115);
    PERFORM ores_dq_badge_definitions_upsert_fn(ores_utility_system_tenant_id_fn(),
        'curve_family_role_projection', 'Projection curve', 'A dependent curve, discounted off a funding curve.',
        '#3b82f6', '#ffffff', 'info', 'badge bg-info', 116);
    PERFORM ores_dq_badge_definitions_upsert_fn(ores_utility_system_tenant_id_fn(),
        'interpolation_method_log_linear', 'Log-linear discount',
        'Interpolates the log of the discount factor between pillars.',
        '#7c3aed', '#ffffff', 'primary', 'badge bg-primary', 117);
    PERFORM ores_dq_badge_definitions_upsert_fn(ores_utility_system_tenant_id_fn(),
        'interpolation_method_flat_forward', 'Flat forward then log-linear',
        'A flat-forward short end to a split tenor, then log-linear beyond it.',
        '#7c3aed', '#ffffff', 'primary', 'badge bg-primary', 118);
    PERFORM ores_dq_badge_definitions_upsert_fn(ores_utility_system_tenant_id_fn(),
        'interpolation_method_cubic_spline', 'Cubic spline',
        'Interpolates with a cubic spline through the pillars.',
        '#7c3aed', '#ffffff', 'primary', 'badge bg-primary', 119);
    PERFORM ores_dq_badge_definitions_upsert_fn(ores_utility_system_tenant_id_fn(),
        'day_count_a360', 'A360', 'Actual/360, the convention of a USD overnight index.',
        '#6b7280', '#ffffff', 'secondary', 'badge bg-secondary', 120);
    PERFORM ores_dq_badge_definitions_upsert_fn(ores_utility_system_tenant_id_fn(),
        'day_count_a365', 'A365', 'Actual/365.',
        '#6b7280', '#ffffff', 'secondary', 'badge bg-secondary', 121);
    PERFORM ores_dq_badge_definitions_upsert_fn(ores_utility_system_tenant_id_fn(),
        'day_count_a365f', 'A365F', 'Actual/365 (fixed).',
        '#6b7280', '#ffffff', 'secondary', 'badge bg-secondary', 122);
    PERFORM ores_dq_badge_definitions_upsert_fn(ores_utility_system_tenant_id_fn(),
        'day_count_thirty_360', '30/360', 'Thirty days per month over three hundred and sixty.',
        '#6b7280', '#ffffff', 'secondary', 'badge bg-secondary', 123);
    PERFORM ores_dq_badge_definitions_upsert_fn(ores_utility_system_tenant_id_fn(),
        'tenor_convention_spot_forward', 'Rates, spot forward',
        'Pillars step by anchor offsets from the spot date.',
        '#0ea5e9', '#ffffff', 'info', 'badge bg-info', 124);
    PERFORM ores_dq_badge_definitions_upsert_fn(ores_utility_system_tenant_id_fn(),
        'tenor_convention_spot_fomc', 'Rates, spot FOMC',
        'Pillars step through a central-bank meeting schedule.',
        '#0ea5e9', '#ffffff', 'info', 'badge bg-info', 125);
    PERFORM ores_dq_badge_definitions_upsert_fn(ores_utility_system_tenant_id_fn(),
        'bootstrap_curve_role_deposit', 'Deposit', 'Bootstraps as a deposit: today, or spot, to its end tenor.',
        '#14b8a6', '#ffffff', 'info', 'badge bg-info', 126);
    PERFORM ores_dq_badge_definitions_upsert_fn(ores_utility_system_tenant_id_fn(),
        'bootstrap_curve_role_fra', 'FRA', 'Bootstraps as a forward rate agreement over its own period.',
        '#14b8a6', '#ffffff', 'info', 'badge bg-info', 127);
    PERFORM ores_dq_badge_definitions_upsert_fn(ores_utility_system_tenant_id_fn(),
        'bootstrap_curve_role_swap', 'Swap', 'Bootstraps as a swap from spot to its end tenor.',
        '#14b8a6', '#ffffff', 'info', 'badge bg-info', 128);
    PERFORM ores_dq_badge_definitions_upsert_fn(ores_utility_system_tenant_id_fn(),
        'bootstrap_curve_role_fx_forward', 'FX forward', 'Bootstraps as an FX forward: forward points place it against the foreign discount curve.',
        '#14b8a6', '#ffffff', 'info', 'badge bg-info', 140);
    PERFORM ores_dq_badge_definitions_upsert_fn(ores_utility_system_tenant_id_fn(),
        'bootstrap_curve_role_xccy_basis', 'Cross-currency basis', 'Bootstraps as a cross-currency basis swap against the foreign overnight rate flat.',
        '#14b8a6', '#ffffff', 'info', 'badge bg-info', 141);
    PERFORM ores_dq_badge_definitions_upsert_fn(ores_utility_system_tenant_id_fn(),
        'curve_publish_state_published', 'Published', 'The set a desk prices from.',
        '#22c55e', '#ffffff', 'success', 'badge bg-success', 129);
    PERFORM ores_dq_badge_definitions_upsert_fn(ores_utility_system_tenant_id_fn(),
        'curve_publish_state_withdrawn', 'Withdrawn', 'The set was taken out of use.',
        '#ef4444', '#ffffff', 'danger', 'badge bg-danger', 130);
    PERFORM ores_dq_badge_definitions_upsert_fn(ores_utility_system_tenant_id_fn(),
        'curve_publish_state_superseded', 'Superseded', 'A later set replaced this one.',
        '#6b7280', '#ffffff', 'secondary', 'badge bg-secondary', 131);

    PERFORM ores_dq_badge_definitions_upsert_fn(ores_utility_system_tenant_id_fn(),
        'cut_family_end_of_day', 'End of day',
        'The close of the day the report covers: the cut a firm reports from.',
        '#2563eb', '#ffffff', 'info', 'badge bg-info', 132);
    PERFORM ores_dq_badge_definitions_upsert_fn(ores_utility_system_tenant_id_fn(),
        'cut_family_start_of_day', 'Start of day',
        'The open of the day the report covers, taken before its business runs.',
        '#0ea5e9', '#ffffff', 'info', 'badge bg-info', 133);
    PERFORM ores_dq_badge_definitions_upsert_fn(ores_utility_system_tenant_id_fn(),
        'cut_family_verification', 'Verification',
        'A cut built on the close of a day, priced again to check that day''s numbers.',
        '#7c3aed', '#ffffff', 'primary', 'badge bg-primary', 134);
    PERFORM ores_dq_badge_definitions_upsert_fn(ores_utility_system_tenant_id_fn(),
        'cut_family_intraday', 'Intraday',
        'A cut taken during the day, at an instant a process names.',
        '#f59e0b', '#ffffff', 'warning', 'badge bg-warning', 135);
    PERFORM ores_dq_badge_definitions_upsert_fn(ores_utility_system_tenant_id_fn(),
        'cut_family_consumer', 'Consumer',
        'A cut minted by the run that consumes it, at the instant the run starts.',
        '#6b7280', '#ffffff', 'secondary', 'badge bg-secondary', 136);
    PERFORM ores_dq_badge_definitions_upsert_fn(ores_utility_system_tenant_id_fn(),
        'cut_values_official', 'Official',
        'The values a cut fixes are the ones the firm reports from.',
        '#475569', '#ffffff', 'secondary', 'badge bg-secondary', 137);
    PERFORM ores_dq_badge_definitions_upsert_fn(ores_utility_system_tenant_id_fn(),
        'cut_values_indicative', 'Indicative',
        'The values a cut fixes are indicative, and may move before an official cut fixes them.',
        '#eab308', '#ffffff', 'warning', 'badge bg-warning', 138);
    PERFORM ores_dq_badge_definitions_upsert_fn(ores_utility_system_tenant_id_fn(),
        'cut_authorisation_unsigned', 'No signature',
        'Nobody signs a cut of this kind, so a run may price from it as soon as it is taken.',
        '#6b7280', '#ffffff', 'secondary', 'badge bg-secondary', 139);

    -- =============================================================================
    -- Code Domains (workspace)
    -- =============================================================================

    PERFORM ores_dq_code_domains_upsert_fn(ores_utility_system_tenant_id_fn(),
        'workspace_status', 'Workspace Status',
        'Lifecycle status codes for workspace records.', 16);

    PERFORM ores_dq_code_domains_upsert_fn(ores_utility_system_tenant_id_fn(),
        'account_type', 'Account Type',
        'Classification of account types (user, service, algorithm, llm).', 17);

    PERFORM ores_dq_code_domains_upsert_fn(ores_utility_system_tenant_id_fn(),
        'account_online', 'Account Online',
        'Boolean online indicator for accounts (Yes, No).', 18);

    PERFORM ores_dq_code_domains_upsert_fn(ores_utility_system_tenant_id_fn(),
        'currency_pair_classification', 'Currency Pair Classification',
        'Liquidity classification codes for currency pairs (major, minor, exotic, commodity).', 21);

    PERFORM ores_dq_code_domains_upsert_fn(ores_utility_system_tenant_id_fn(),
        'currency_pair_convention_business_day_convention', 'Currency Pair Convention Business Day Convention',
        'Business day adjustment convention codes for currency pair conventions.', 22);

    PERFORM ores_dq_code_domains_upsert_fn(ores_utility_system_tenant_id_fn(),
        'currency_pair_convention_spot_relative', 'Currency Pair Convention Spot Relative',
        'Whether forward dates are generated relative to the spot date (Yes/No badge).', 23);

    PERFORM ores_dq_code_domains_upsert_fn(ores_utility_system_tenant_id_fn(),
        'currency_pair_convention_end_of_month', 'Currency Pair Convention End Of Month',
        'Whether end-of-month convention applies (Yes/No badge).', 24);

    PERFORM ores_dq_code_domains_upsert_fn(ores_utility_system_tenant_id_fn(),
        'monetary_nature', 'Monetary Nature',
        'Nature classification codes for currencies (fiat, commodity, synthetic, supranational).', 25);

    PERFORM ores_dq_code_domains_upsert_fn(ores_utility_system_tenant_id_fn(),
        'currency_market_tier', 'Currency Market Tier',
        'Liquidity tier classification codes for currencies (G10, emerging, exotic, frontier, historical).', 26);

    PERFORM ores_dq_code_domains_upsert_fn(ores_utility_system_tenant_id_fn(),
        'tenor_kind', 'Tenor Kind',
        'Whether a tenor is a fixed PERIOD duration or a convention-resolved SPECIAL label.', 27);

    PERFORM ores_dq_code_domains_upsert_fn(ores_utility_system_tenant_id_fn(),
        'tenor_unit', 'Tenor Unit',
        'Period unit for a tenor''s duration (day/week/month/year), or NONE for a SPECIAL tenor.', 28);

    PERFORM ores_dq_code_domains_upsert_fn(ores_utility_system_tenant_id_fn(),
        'crm_enabled', 'CRM Enabled',
        'Whether a CRM topology config, driver pair, or enabled derived pair is currently active (Yes/No badge); shared across all three crm_* entities.', 29);


    PERFORM ores_dq_code_domains_upsert_fn(ores_utility_system_tenant_id_fn(),
        'book_purpose_type', 'Book Purpose Type',
        'Purpose classification codes for book records (funding, remittance target, reserve, sales, sweep target, test, trading, wash, write-off).', 61);

    PERFORM ores_dq_code_domains_upsert_fn(ores_utility_system_tenant_id_fn(),
        'business_unit_type', 'Business Unit Type',
        'Classification codes for business unit records (branch, business area, cost centre, desk, division).', 62);

    PERFORM ores_dq_code_domains_upsert_fn(ores_utility_system_tenant_id_fn(),
        'contact_type', 'Contact Type',
        'Classification codes for party contact records (billing, legal, operations, settlement).', 63);

    PERFORM ores_dq_code_domains_upsert_fn(ores_utility_system_tenant_id_fn(),
        'ledger_feed_type', 'Ledger Feed Type',
        'Feed automation classification for ledger records (automatic, manual, none).', 64);

    PERFORM ores_dq_code_domains_upsert_fn(ores_utility_system_tenant_id_fn(),
        'valuation_route', 'Valuation Route',
        'How a book is valued (grid, manual, none).', 77);

    PERFORM ores_dq_code_domains_upsert_fn(ores_utility_system_tenant_id_fn(),
        'leg_type', 'Leg Type',
        'Classification codes for trade leg records (asset swap, CMS, CMS spread, CPI, digital CMS, fixed, floating, OIS, YoY, zero coupon).', 65);

    PERFORM ores_dq_code_domains_upsert_fn(ores_utility_system_tenant_id_fn(),
        'purpose_type', 'Purpose Type',
        'Purpose classification codes for portfolios (client reporting, internal, regulatory, risk).', 66);

    PERFORM ores_dq_code_domains_upsert_fn(ores_utility_system_tenant_id_fn(),
        'rounding_type', 'Rounding Type',
        'Rounding method classification codes for currencies (ceiling, closest, down, floor, up).', 67);

    PERFORM ores_dq_code_domains_upsert_fn(ores_utility_system_tenant_id_fn(),
        'tenor_anchor', 'Tenor Anchor',
        'Anchor classification codes for tenors (IMM roll, near leg, none, spot, today, tomorrow).', 68);

    PERFORM ores_dq_code_domains_upsert_fn(ores_utility_system_tenant_id_fn(),
        'curve_family_role', 'Curve Family Role',
        'Whether a curve blueprint anchors its family (FUNDING) or discounts off one (PROJECTION).', 69);

    PERFORM ores_dq_code_domains_upsert_fn(ores_utility_system_tenant_id_fn(),
        'interpolation_method', 'Interpolation Method',
        'The method that joins a curve blueprint''s pillars (log-linear discount, flat forward then log-linear, cubic spline).', 70);

    PERFORM ores_dq_code_domains_upsert_fn(ores_utility_system_tenant_id_fn(),
        'day_count_convention', 'Day Count Convention',
        'The day count a curve bootstrap applies per pillar (actual/360, actual/365, actual/365 fixed, 30/360).', 71);

    PERFORM ores_dq_code_domains_upsert_fn(ores_utility_system_tenant_id_fn(),
        'tenor_convention', 'Tenor Convention',
        'The convention a curve''s pillars resolve their dates under (spot forward, spot FOMC).', 72);

    PERFORM ores_dq_code_domains_upsert_fn(ores_utility_system_tenant_id_fn(),
        'bootstrap_curve_role', 'Bootstrap Curve Role',
        'The instrument role one curve pillar bootstraps as (deposit, FRA, swap).', 73);

    PERFORM ores_dq_code_domains_upsert_fn(ores_utility_system_tenant_id_fn(),
        'curve_publish_state', 'Curve Publish State',
        'The state of a curve set published from a blueprint (published, withdrawn, superseded).', 74);

    PERFORM ores_dq_code_domains_upsert_fn(ores_utility_system_tenant_id_fn(),
        'cut_family', 'Cut Family',
        'The family a cut kind belongs to (end of day, start of day, verification, intraday, consumer).', 75);

    PERFORM ores_dq_code_domains_upsert_fn(ores_utility_system_tenant_id_fn(),
        'cut_values', 'Cut Values',
        'Whether the values a cut fixes are official or indicative.', 76);

    PERFORM ores_dq_code_domains_upsert_fn(ores_utility_system_tenant_id_fn(),
        'cut_authorisation', 'Cut Authorisation',
        'Whether a cut kind raises an authorisation, and the words read where it raises none (unsigned).', 77);

    -- =============================================================================
    -- Badge Mappings
    -- =============================================================================

    -- --- Badge Mappings ---

    -- party_status: Active/Inactive/Suspended are the only codes in
    -- ores_refdata_party_statuses_tbl (refdata_party_statuses_populate.sql);
    -- Closed/Frozen/Pending were removed here as they didn't correspond to
    -- any real row and would never actually be selectable. Suspended
    -- reuses the warning-coloured 'frozen' definition as a semantic fit
    -- (temporarily blocked, may be reactivated).
    PERFORM ores_dq_badge_mappings_upsert_fn(ores_utility_system_tenant_id_fn(),
        'party_status', 'Active', 'active');
    PERFORM ores_dq_badge_mappings_upsert_fn(ores_utility_system_tenant_id_fn(),
        'party_status', 'Inactive', 'inactive');
    PERFORM ores_dq_badge_mappings_upsert_fn(ores_utility_system_tenant_id_fn(),
        'party_status', 'Suspended', 'frozen');

    -- party_type (reuses existing badge definitions as neutral-but-distinct
    -- colours purely for visual differentiation across the 8 codes in
    -- ores_refdata_party_types_tbl -- not to convey status, same pattern
    -- as tenor_unit above).
    PERFORM ores_dq_badge_mappings_upsert_fn(ores_utility_system_tenant_id_fn(),
        'party_type', 'Internal', 'account_type_service');
    PERFORM ores_dq_badge_mappings_upsert_fn(ores_utility_system_tenant_id_fn(),
        'party_type', 'Bank', 'classification_major');
    PERFORM ores_dq_badge_mappings_upsert_fn(ores_utility_system_tenant_id_fn(),
        'party_type', 'CorporateGroup', 'account_type_algorithm');
    PERFORM ores_dq_badge_mappings_upsert_fn(ores_utility_system_tenant_id_fn(),
        'party_type', 'HedgeFund', 'classification_exotic');
    PERFORM ores_dq_badge_mappings_upsert_fn(ores_utility_system_tenant_id_fn(),
        'party_type', 'Corporate', 'asset_class_bond');
    PERFORM ores_dq_badge_mappings_upsert_fn(ores_utility_system_tenant_id_fn(),
        'party_type', 'CentralBank', 'treatment_enriched');
    PERFORM ores_dq_badge_mappings_upsert_fn(ores_utility_system_tenant_id_fn(),
        'party_type', 'Exchange', 'state_running');
    PERFORM ores_dq_badge_mappings_upsert_fn(ores_utility_system_tenant_id_fn(),
        'party_type', 'Individual', 'nature_simulated');

    -- book_status: only Active/Closed/Frozen exist in
    -- ores_refdata_book_statuses_tbl (refdata_book_statuses_populate.sql);
    -- Inactive/Pending were removed here as they didn't correspond to any
    -- real row and would never actually be selectable.
    PERFORM ores_dq_badge_mappings_upsert_fn(ores_utility_system_tenant_id_fn(),
        'book_status', 'Active', 'active');
    PERFORM ores_dq_badge_mappings_upsert_fn(ores_utility_system_tenant_id_fn(),
        'book_status', 'Closed', 'inactive');
    PERFORM ores_dq_badge_mappings_upsert_fn(ores_utility_system_tenant_id_fn(),
        'book_status', 'Frozen', 'frozen');

    -- regulatory_book_type (reuses pending/inactive colours as a neutral
    -- distinct pair, same as elsewhere in this file)
    PERFORM ores_dq_badge_mappings_upsert_fn(ores_utility_system_tenant_id_fn(),
        'regulatory_book_type', 'Trading', 'pending');
    PERFORM ores_dq_badge_mappings_upsert_fn(ores_utility_system_tenant_id_fn(),
        'regulatory_book_type', 'Banking', 'inactive');

    -- is_sweepable: renders the boolean as a Yes/No badge, same
    -- true/false -> string("true")/string("false") the Qt model already
    -- emits for is_bool columns.
    PERFORM ores_dq_badge_mappings_upsert_fn(ores_utility_system_tenant_id_fn(),
        'is_sweepable', 'true', 'active');
    PERFORM ores_dq_badge_mappings_upsert_fn(ores_utility_system_tenant_id_fn(),
        'is_sweepable', 'false', 'inactive');

    -- portfolio_status
    PERFORM ores_dq_badge_mappings_upsert_fn(ores_utility_system_tenant_id_fn(),
        'portfolio_status', 'Active', 'active');
    PERFORM ores_dq_badge_mappings_upsert_fn(ores_utility_system_tenant_id_fn(),
        'portfolio_status', 'Inactive', 'inactive');
    PERFORM ores_dq_badge_mappings_upsert_fn(ores_utility_system_tenant_id_fn(),
        'portfolio_status', 'Closed', 'inactive');
    PERFORM ores_dq_badge_mappings_upsert_fn(ores_utility_system_tenant_id_fn(),
        'portfolio_status', 'Frozen', 'frozen');
    PERFORM ores_dq_badge_mappings_upsert_fn(ores_utility_system_tenant_id_fn(),
        'portfolio_status', 'Pending', 'pending');

    -- portfolio_type
    PERFORM ores_dq_badge_mappings_upsert_fn(ores_utility_system_tenant_id_fn(),
        'portfolio_type', 'Virtual', 'type_virtual');
    PERFORM ores_dq_badge_mappings_upsert_fn(ores_utility_system_tenant_id_fn(),
        'portfolio_type', 'Physical', 'type_physical');

    -- book_type
    PERFORM ores_dq_badge_mappings_upsert_fn(ores_utility_system_tenant_id_fn(),
        'book_type', 'Trading', 'type_virtual');
    PERFORM ores_dq_badge_mappings_upsert_fn(ores_utility_system_tenant_id_fn(),
        'book_type', 'Banking', 'type_physical');

    -- login_status
    PERFORM ores_dq_badge_mappings_upsert_fn(ores_utility_system_tenant_id_fn(),
        'login_status', 'Online', 'login_online');
    PERFORM ores_dq_badge_mappings_upsert_fn(ores_utility_system_tenant_id_fn(),
        'login_status', 'Recent', 'login_recent');
    PERFORM ores_dq_badge_mappings_upsert_fn(ores_utility_system_tenant_id_fn(),
        'login_status', 'Old', 'login_old');
    PERFORM ores_dq_badge_mappings_upsert_fn(ores_utility_system_tenant_id_fn(),
        'login_status', 'Never', 'login_never');

    -- account_locked
    PERFORM ores_dq_badge_mappings_upsert_fn(ores_utility_system_tenant_id_fn(),
        'account_locked', 'Locked', 'account_locked');
    PERFORM ores_dq_badge_mappings_upsert_fn(ores_utility_system_tenant_id_fn(),
        'account_locked', 'Unlocked', 'account_unlocked');

    -- account_online (boolean online indicator in the account detail
    -- dialog; No reuses 'inactive' — gray is correct for "not online")
    PERFORM ores_dq_badge_mappings_upsert_fn(ores_utility_system_tenant_id_fn(),
        'account_online', 'Yes', 'login_online');
    PERFORM ores_dq_badge_mappings_upsert_fn(ores_utility_system_tenant_id_fn(),
        'account_online', 'No', 'inactive');

    -- currency_pair_classification: a liquidity tier, not a status -- no
    -- RAG colours (see ux_language.org rule 3). Four dedicated,
    -- non-adjacent hues (blue/teal/violet/sky), one per tier -- see the
    -- classification_* definitions above.
    PERFORM ores_dq_badge_mappings_upsert_fn(ores_utility_system_tenant_id_fn(),
        'currency_pair_classification', 'major', 'classification_major');
    PERFORM ores_dq_badge_mappings_upsert_fn(ores_utility_system_tenant_id_fn(),
        'currency_pair_classification', 'minor', 'classification_minor');
    PERFORM ores_dq_badge_mappings_upsert_fn(ores_utility_system_tenant_id_fn(),
        'currency_pair_classification', 'exotic', 'classification_exotic');
    PERFORM ores_dq_badge_mappings_upsert_fn(ores_utility_system_tenant_id_fn(),
        'currency_pair_classification', 'commodity', 'classification_commodity');

    -- currency_pair_convention_business_day_convention
    PERFORM ores_dq_badge_mappings_upsert_fn(ores_utility_system_tenant_id_fn(),
        'currency_pair_convention_business_day_convention', 'Following', 'active');
    PERFORM ores_dq_badge_mappings_upsert_fn(ores_utility_system_tenant_id_fn(),
        'currency_pair_convention_business_day_convention', 'ModifiedFollowing', 'origin_primary');
    PERFORM ores_dq_badge_mappings_upsert_fn(ores_utility_system_tenant_id_fn(),
        'currency_pair_convention_business_day_convention', 'Preceding', 'nature_simulated');
    PERFORM ores_dq_badge_mappings_upsert_fn(ores_utility_system_tenant_id_fn(),
        'currency_pair_convention_business_day_convention', 'ModifiedPreceding', 'account_type_service');
    PERFORM ores_dq_badge_mappings_upsert_fn(ores_utility_system_tenant_id_fn(),
        'currency_pair_convention_business_day_convention', 'Unadjusted', 'inactive');
    PERFORM ores_dq_badge_mappings_upsert_fn(ores_utility_system_tenant_id_fn(),
        'currency_pair_convention_business_day_convention', 'HalfMonthModifiedFollowing', 'tenant_bootstrapping');
    PERFORM ores_dq_badge_mappings_upsert_fn(ores_utility_system_tenant_id_fn(),
        'currency_pair_convention_business_day_convention', 'Nearest', 'treatment_enriched');

    -- currency_pair_convention_spot_relative
    PERFORM ores_dq_badge_mappings_upsert_fn(ores_utility_system_tenant_id_fn(),
        'currency_pair_convention_spot_relative', 'Yes', 'login_online');
    PERFORM ores_dq_badge_mappings_upsert_fn(ores_utility_system_tenant_id_fn(),
        'currency_pair_convention_spot_relative', 'No', 'inactive');

    -- currency_pair_convention_end_of_month
    PERFORM ores_dq_badge_mappings_upsert_fn(ores_utility_system_tenant_id_fn(),
        'currency_pair_convention_end_of_month', 'Yes', 'login_online');
    PERFORM ores_dq_badge_mappings_upsert_fn(ores_utility_system_tenant_id_fn(),
        'currency_pair_convention_end_of_month', 'No', 'inactive');

    -- compute_task_outcome
    PERFORM ores_dq_badge_mappings_upsert_fn(ores_utility_system_tenant_id_fn(),
        'compute_task_outcome', 'Success', 'outcome_success');
    PERFORM ores_dq_badge_mappings_upsert_fn(ores_utility_system_tenant_id_fn(),
        'compute_task_outcome', 'Failed', 'outcome_failed');
    PERFORM ores_dq_badge_mappings_upsert_fn(ores_utility_system_tenant_id_fn(),
        'compute_task_outcome', 'No Reply', 'outcome_no_reply');
    PERFORM ores_dq_badge_mappings_upsert_fn(ores_utility_system_tenant_id_fn(),
        'compute_task_outcome', 'Pending', 'pending');

    -- compute_task_state
    PERFORM ores_dq_badge_mappings_upsert_fn(ores_utility_system_tenant_id_fn(),
        'compute_task_state', 'Running', 'state_running');
    PERFORM ores_dq_badge_mappings_upsert_fn(ores_utility_system_tenant_id_fn(),
        'compute_task_state', 'Unsent', 'pending');
    PERFORM ores_dq_badge_mappings_upsert_fn(ores_utility_system_tenant_id_fn(),
        'compute_task_state', 'Done', 'state_done');
    PERFORM ores_dq_badge_mappings_upsert_fn(ores_utility_system_tenant_id_fn(),
        'compute_task_state', 'Inactive', 'inactive');

    -- report_concurrency_policy
    PERFORM ores_dq_badge_mappings_upsert_fn(ores_utility_system_tenant_id_fn(),
        'report_concurrency_policy', 'Skip', 'policy_skip');
    PERFORM ores_dq_badge_mappings_upsert_fn(ores_utility_system_tenant_id_fn(),
        'report_concurrency_policy', 'Queue', 'policy_queue');
    PERFORM ores_dq_badge_mappings_upsert_fn(ores_utility_system_tenant_id_fn(),
        'report_concurrency_policy', 'Fail', 'policy_fail');

    -- report_fsm_state
    PERFORM ores_dq_badge_mappings_upsert_fn(ores_utility_system_tenant_id_fn(),
        'report_fsm_state', 'Active', 'active');
    PERFORM ores_dq_badge_mappings_upsert_fn(ores_utility_system_tenant_id_fn(),
        'report_fsm_state', 'Draft', 'fsm_draft');
    PERFORM ores_dq_badge_mappings_upsert_fn(ores_utility_system_tenant_id_fn(),
        'report_fsm_state', 'Suspended', 'fsm_suspended');
    PERFORM ores_dq_badge_mappings_upsert_fn(ores_utility_system_tenant_id_fn(),
        'report_fsm_state', 'Archived', 'archived');

    -- dq_origin
    PERFORM ores_dq_badge_mappings_upsert_fn(ores_utility_system_tenant_id_fn(),
        'dq_origin', 'Primary', 'origin_primary');
    PERFORM ores_dq_badge_mappings_upsert_fn(ores_utility_system_tenant_id_fn(),
        'dq_origin', 'Derived', 'origin_derived');

    -- dq_nature
    PERFORM ores_dq_badge_mappings_upsert_fn(ores_utility_system_tenant_id_fn(),
        'dq_nature', 'Actual', 'nature_actual');
    PERFORM ores_dq_badge_mappings_upsert_fn(ores_utility_system_tenant_id_fn(),
        'dq_nature', 'Estimated', 'nature_estimated');
    PERFORM ores_dq_badge_mappings_upsert_fn(ores_utility_system_tenant_id_fn(),
        'dq_nature', 'Simulated', 'nature_simulated');

    -- workspace_status
    PERFORM ores_dq_badge_mappings_upsert_fn(ores_utility_system_tenant_id_fn(),
        'workspace_status', 'active', 'active');
    PERFORM ores_dq_badge_mappings_upsert_fn(ores_utility_system_tenant_id_fn(),
        'workspace_status', 'archived', 'archived');

    -- tenant_status
    PERFORM ores_dq_badge_mappings_upsert_fn(ores_utility_system_tenant_id_fn(),
        'tenant_status', 'bootstrapping', 'tenant_bootstrapping');
    PERFORM ores_dq_badge_mappings_upsert_fn(ores_utility_system_tenant_id_fn(),
        'tenant_status', 'active', 'active');
    PERFORM ores_dq_badge_mappings_upsert_fn(ores_utility_system_tenant_id_fn(),
        'tenant_status', 'suspended', 'frozen');
    PERFORM ores_dq_badge_mappings_upsert_fn(ores_utility_system_tenant_id_fn(),
        'tenant_status', 'terminated', 'archived');

    -- dq_treatment
    PERFORM ores_dq_badge_mappings_upsert_fn(ores_utility_system_tenant_id_fn(),
        'dq_treatment', 'Raw', 'treatment_raw');
    PERFORM ores_dq_badge_mappings_upsert_fn(ores_utility_system_tenant_id_fn(),
        'dq_treatment', 'Cleaned', 'treatment_cleaned');
    PERFORM ores_dq_badge_mappings_upsert_fn(ores_utility_system_tenant_id_fn(),
        'dq_treatment', 'Enriched', 'treatment_enriched');

    -- account_type
    PERFORM ores_dq_badge_mappings_upsert_fn(ores_utility_system_tenant_id_fn(),
        'account_type', 'user', 'account_type_user');
    PERFORM ores_dq_badge_mappings_upsert_fn(ores_utility_system_tenant_id_fn(),
        'account_type', 'service', 'account_type_service');
    PERFORM ores_dq_badge_mappings_upsert_fn(ores_utility_system_tenant_id_fn(),
        'account_type', 'algorithm', 'account_type_algorithm');
    PERFORM ores_dq_badge_mappings_upsert_fn(ores_utility_system_tenant_id_fn(),
        'account_type', 'llm', 'account_type_llm');

    PERFORM ores_dq_badge_mappings_upsert_fn(ores_utility_system_tenant_id_fn(),
        'monetary_nature', 'fiat', 'nature_fiat');
    PERFORM ores_dq_badge_mappings_upsert_fn(ores_utility_system_tenant_id_fn(),
        'monetary_nature', 'commodity', 'nature_commodity_currency');
    PERFORM ores_dq_badge_mappings_upsert_fn(ores_utility_system_tenant_id_fn(),
        'monetary_nature', 'synthetic', 'nature_synthetic');
    PERFORM ores_dq_badge_mappings_upsert_fn(ores_utility_system_tenant_id_fn(),
        'monetary_nature', 'supranational', 'nature_supranational');

    PERFORM ores_dq_badge_mappings_upsert_fn(ores_utility_system_tenant_id_fn(),
        'currency_market_tier', 'g10', 'tier_g10');
    PERFORM ores_dq_badge_mappings_upsert_fn(ores_utility_system_tenant_id_fn(),
        'currency_market_tier', 'emerging', 'tier_emerging');
    PERFORM ores_dq_badge_mappings_upsert_fn(ores_utility_system_tenant_id_fn(),
        'currency_market_tier', 'exotic', 'tier_exotic');
    PERFORM ores_dq_badge_mappings_upsert_fn(ores_utility_system_tenant_id_fn(),
        'currency_market_tier', 'frontier', 'tier_frontier');
    PERFORM ores_dq_badge_mappings_upsert_fn(ores_utility_system_tenant_id_fn(),
        'currency_market_tier', 'historical', 'tier_historical');

    -- tenor_kind and tenor_unit own their badges. They used to borrow
    -- type_physical, type_virtual, origin_primary and three treatment
    -- lookups, which made "period" and "special" read as a physical/virtual
    -- distinction the domain does not have, and made a unit look like a
    -- provenance. A badge code is prefixed by the domain that owns it, so
    -- these are tenor_kind_* and tenor_unit_*.
    PERFORM ores_dq_badge_mappings_upsert_fn(ores_utility_system_tenant_id_fn(),
        'tenor_kind', 'PERIOD', 'tenor_kind_period');
    PERFORM ores_dq_badge_mappings_upsert_fn(ores_utility_system_tenant_id_fn(),
        'tenor_kind', 'SPECIAL', 'tenor_kind_special');

    PERFORM ores_dq_badge_mappings_upsert_fn(ores_utility_system_tenant_id_fn(),
        'tenor_unit', 'DAY', 'tenor_unit_day');
    PERFORM ores_dq_badge_mappings_upsert_fn(ores_utility_system_tenant_id_fn(),
        'tenor_unit', 'WEEK', 'tenor_unit_week');
    PERFORM ores_dq_badge_mappings_upsert_fn(ores_utility_system_tenant_id_fn(),
        'tenor_unit', 'MONTH', 'tenor_unit_month');
    PERFORM ores_dq_badge_mappings_upsert_fn(ores_utility_system_tenant_id_fn(),
        'tenor_unit', 'YEAR', 'tenor_unit_year');
    PERFORM ores_dq_badge_mappings_upsert_fn(ores_utility_system_tenant_id_fn(),
        'tenor_unit', 'NONE', 'tenor_unit_none');

    -- crm_enabled: renders the boolean as a Yes/No badge, shared by
    -- crm_topology_config, crm_driver_pair, and crm_enabled_derived_pair --
    -- same true/false -> string("true")/string("false") the Qt model
    -- already emits for is_bool columns, same convention as is_sweepable.
    PERFORM ores_dq_badge_mappings_upsert_fn(ores_utility_system_tenant_id_fn(),
        'crm_enabled', 'true', 'active');
    PERFORM ores_dq_badge_mappings_upsert_fn(ores_utility_system_tenant_id_fn(),
        'crm_enabled', 'false', 'inactive');


    -- calendar_type: shown on calendar's Type column.
    PERFORM ores_dq_badge_mappings_upsert_fn(ores_utility_system_tenant_id_fn(),
        'calendar_type', 'public_holiday', 'calendar_type_public_holiday');
    PERFORM ores_dq_badge_mappings_upsert_fn(ores_utility_system_tenant_id_fn(),
        'calendar_type', 'central_bank_meeting', 'calendar_type_central_bank_meeting');
    PERFORM ores_dq_badge_mappings_upsert_fn(ores_utility_system_tenant_id_fn(),
        'calendar_type', 'financial_centre', 'calendar_type_financial_centre');
    PERFORM ores_dq_badge_mappings_upsert_fn(ores_utility_system_tenant_id_fn(),
        'calendar_type', 'data_release', 'calendar_type_data_release');
    PERFORM ores_dq_badge_mappings_upsert_fn(ores_utility_system_tenant_id_fn(),
        'calendar_type', 'other', 'calendar_type_other');

    -- Note: payment_frequency.period_unit is badged with badge_key
    -- 'tenor_unit' (see the Qt model column config), reusing tenor_unit's
    -- own badge domain/mappings above rather than seeding a second set.

    -- book_purpose_type: shown on book's Purpose column.
    PERFORM ores_dq_badge_mappings_upsert_fn(ores_utility_system_tenant_id_fn(),
        'book_purpose_type', 'Funding', 'book_purpose_type_funding');
    PERFORM ores_dq_badge_mappings_upsert_fn(ores_utility_system_tenant_id_fn(),
        'book_purpose_type', 'RemittanceTarget', 'book_purpose_type_remittance_target');
    PERFORM ores_dq_badge_mappings_upsert_fn(ores_utility_system_tenant_id_fn(),
        'book_purpose_type', 'Reserve', 'book_purpose_type_reserve');
    PERFORM ores_dq_badge_mappings_upsert_fn(ores_utility_system_tenant_id_fn(),
        'book_purpose_type', 'Sales', 'book_purpose_type_sales');
    PERFORM ores_dq_badge_mappings_upsert_fn(ores_utility_system_tenant_id_fn(),
        'book_purpose_type', 'SweepTarget', 'book_purpose_type_sweep_target');
    PERFORM ores_dq_badge_mappings_upsert_fn(ores_utility_system_tenant_id_fn(),
        'book_purpose_type', 'Test', 'book_purpose_type_test');
    PERFORM ores_dq_badge_mappings_upsert_fn(ores_utility_system_tenant_id_fn(),
        'book_purpose_type', 'Trading', 'book_purpose_type_trading');
    PERFORM ores_dq_badge_mappings_upsert_fn(ores_utility_system_tenant_id_fn(),
        'book_purpose_type', 'Wash', 'book_purpose_type_wash');
    PERFORM ores_dq_badge_mappings_upsert_fn(ores_utility_system_tenant_id_fn(),
        'book_purpose_type', 'WriteOff', 'book_purpose_type_write_off');

    -- business_unit_type: shown on business_unit's Type column.
    PERFORM ores_dq_badge_mappings_upsert_fn(ores_utility_system_tenant_id_fn(),
        'business_unit_type', 'BRANCH', 'business_unit_type_branch');
    PERFORM ores_dq_badge_mappings_upsert_fn(ores_utility_system_tenant_id_fn(),
        'business_unit_type', 'BUSINESS_AREA', 'business_unit_type_business_area');
    PERFORM ores_dq_badge_mappings_upsert_fn(ores_utility_system_tenant_id_fn(),
        'business_unit_type', 'COST_CENTRE', 'business_unit_type_cost_centre');
    PERFORM ores_dq_badge_mappings_upsert_fn(ores_utility_system_tenant_id_fn(),
        'business_unit_type', 'DESK', 'business_unit_type_desk');
    PERFORM ores_dq_badge_mappings_upsert_fn(ores_utility_system_tenant_id_fn(),
        'business_unit_type', 'DIVISION', 'business_unit_type_division');

    -- contact_type: shown on party_contact_information's Type column.
    PERFORM ores_dq_badge_mappings_upsert_fn(ores_utility_system_tenant_id_fn(),
        'contact_type', 'Billing', 'contact_type_billing');
    PERFORM ores_dq_badge_mappings_upsert_fn(ores_utility_system_tenant_id_fn(),
        'contact_type', 'Legal', 'contact_type_legal');
    PERFORM ores_dq_badge_mappings_upsert_fn(ores_utility_system_tenant_id_fn(),
        'contact_type', 'Operations', 'contact_type_operations');
    PERFORM ores_dq_badge_mappings_upsert_fn(ores_utility_system_tenant_id_fn(),
        'contact_type', 'Settlement', 'contact_type_settlement');

    -- ledger_feed_type: shown on ledger's Feed column.
    PERFORM ores_dq_badge_mappings_upsert_fn(ores_utility_system_tenant_id_fn(),
        'ledger_feed_type', 'Automatic', 'ledger_feed_type_automatic');
    PERFORM ores_dq_badge_mappings_upsert_fn(ores_utility_system_tenant_id_fn(),
        'ledger_feed_type', 'Manual', 'ledger_feed_type_manual');
    PERFORM ores_dq_badge_mappings_upsert_fn(ores_utility_system_tenant_id_fn(),
        'ledger_feed_type', 'None', 'ledger_feed_type_none');

    -- valuation_route: shown on book's Valuation Route column.
    PERFORM ores_dq_badge_mappings_upsert_fn(ores_utility_system_tenant_id_fn(),
        'valuation_route', 'Grid', 'valuation_route_grid');
    PERFORM ores_dq_badge_mappings_upsert_fn(ores_utility_system_tenant_id_fn(),
        'valuation_route', 'Manual', 'valuation_route_manual');
    PERFORM ores_dq_badge_mappings_upsert_fn(ores_utility_system_tenant_id_fn(),
        'valuation_route', 'None', 'valuation_route_none');

    -- leg_type: shown on trade leg's Type column.
    PERFORM ores_dq_badge_mappings_upsert_fn(ores_utility_system_tenant_id_fn(),
        'leg_type', 'AssetSwap', 'leg_type_asset_swap');
    PERFORM ores_dq_badge_mappings_upsert_fn(ores_utility_system_tenant_id_fn(),
        'leg_type', 'CMS', 'leg_type_cms');
    PERFORM ores_dq_badge_mappings_upsert_fn(ores_utility_system_tenant_id_fn(),
        'leg_type', 'CMSSpread', 'leg_type_cms_spread');
    PERFORM ores_dq_badge_mappings_upsert_fn(ores_utility_system_tenant_id_fn(),
        'leg_type', 'CPI', 'leg_type_cpi');
    PERFORM ores_dq_badge_mappings_upsert_fn(ores_utility_system_tenant_id_fn(),
        'leg_type', 'DigitalCMS', 'leg_type_digital_cms');
    PERFORM ores_dq_badge_mappings_upsert_fn(ores_utility_system_tenant_id_fn(),
        'leg_type', 'Fixed', 'leg_type_fixed');
    PERFORM ores_dq_badge_mappings_upsert_fn(ores_utility_system_tenant_id_fn(),
        'leg_type', 'Floating', 'leg_type_floating');
    PERFORM ores_dq_badge_mappings_upsert_fn(ores_utility_system_tenant_id_fn(),
        'leg_type', 'OIS', 'leg_type_ois');
    PERFORM ores_dq_badge_mappings_upsert_fn(ores_utility_system_tenant_id_fn(),
        'leg_type', 'YoY', 'leg_type_yoy');
    PERFORM ores_dq_badge_mappings_upsert_fn(ores_utility_system_tenant_id_fn(),
        'leg_type', 'ZeroCoupon', 'leg_type_zero_coupon');

    -- purpose_type: shown on portfolio's Purpose column.
    PERFORM ores_dq_badge_mappings_upsert_fn(ores_utility_system_tenant_id_fn(),
        'purpose_type', 'ClientReporting', 'purpose_type_client_reporting');
    PERFORM ores_dq_badge_mappings_upsert_fn(ores_utility_system_tenant_id_fn(),
        'purpose_type', 'Internal', 'purpose_type_internal');
    PERFORM ores_dq_badge_mappings_upsert_fn(ores_utility_system_tenant_id_fn(),
        'purpose_type', 'Regulatory', 'purpose_type_regulatory');
    PERFORM ores_dq_badge_mappings_upsert_fn(ores_utility_system_tenant_id_fn(),
        'purpose_type', 'Risk', 'purpose_type_risk');

    -- rounding_type: shown on currency's Rounding Type field.
    PERFORM ores_dq_badge_mappings_upsert_fn(ores_utility_system_tenant_id_fn(),
        'rounding_type', 'Ceiling', 'rounding_type_ceiling');
    PERFORM ores_dq_badge_mappings_upsert_fn(ores_utility_system_tenant_id_fn(),
        'rounding_type', 'Closest', 'rounding_type_closest');
    PERFORM ores_dq_badge_mappings_upsert_fn(ores_utility_system_tenant_id_fn(),
        'rounding_type', 'Down', 'rounding_type_down');
    PERFORM ores_dq_badge_mappings_upsert_fn(ores_utility_system_tenant_id_fn(),
        'rounding_type', 'Floor', 'rounding_type_floor');
    PERFORM ores_dq_badge_mappings_upsert_fn(ores_utility_system_tenant_id_fn(),
        'rounding_type', 'Up', 'rounding_type_up');

    -- tenor_anchor: shown on tenor's Anchor column.
    PERFORM ores_dq_badge_mappings_upsert_fn(ores_utility_system_tenant_id_fn(),
        'tenor_anchor', 'IMM_ROLL', 'tenor_anchor_imm_roll');
    PERFORM ores_dq_badge_mappings_upsert_fn(ores_utility_system_tenant_id_fn(),
        'tenor_anchor', 'NEAR_LEG', 'tenor_anchor_near_leg');
    PERFORM ores_dq_badge_mappings_upsert_fn(ores_utility_system_tenant_id_fn(),
        'tenor_anchor', 'NONE', 'tenor_anchor_none');
    PERFORM ores_dq_badge_mappings_upsert_fn(ores_utility_system_tenant_id_fn(),
        'tenor_anchor', 'SPOT', 'tenor_anchor_spot');
    PERFORM ores_dq_badge_mappings_upsert_fn(ores_utility_system_tenant_id_fn(),
        'tenor_anchor', 'TODAY', 'tenor_anchor_today');
    PERFORM ores_dq_badge_mappings_upsert_fn(ores_utility_system_tenant_id_fn(),
        'tenor_anchor', 'TOMORROW', 'tenor_anchor_tomorrow');

    -- The curve blueprint screens. The curve family role is the one domain of
    -- the six whose codes are painted apart, because the value says which curve
    -- a curve depends on; the other five carry one colour each.
    PERFORM ores_dq_badge_mappings_upsert_fn(ores_utility_system_tenant_id_fn(),
        'curve_family_role', 'FUNDING', 'curve_family_role_funding');
    PERFORM ores_dq_badge_mappings_upsert_fn(ores_utility_system_tenant_id_fn(),
        'curve_family_role', 'PROJECTION', 'curve_family_role_projection');

    PERFORM ores_dq_badge_mappings_upsert_fn(ores_utility_system_tenant_id_fn(),
        'interpolation_method', 'LOG_LINEAR_DISCOUNT', 'interpolation_method_log_linear');
    PERFORM ores_dq_badge_mappings_upsert_fn(ores_utility_system_tenant_id_fn(),
        'interpolation_method', 'FLAT_FORWARD_THEN_LOG_LINEAR',
        'interpolation_method_flat_forward');
    PERFORM ores_dq_badge_mappings_upsert_fn(ores_utility_system_tenant_id_fn(),
        'interpolation_method', 'CUBIC_SPLINE', 'interpolation_method_cubic_spline');

    PERFORM ores_dq_badge_mappings_upsert_fn(ores_utility_system_tenant_id_fn(),
        'day_count_convention', 'A360', 'day_count_a360');
    PERFORM ores_dq_badge_mappings_upsert_fn(ores_utility_system_tenant_id_fn(),
        'day_count_convention', 'A365', 'day_count_a365');
    PERFORM ores_dq_badge_mappings_upsert_fn(ores_utility_system_tenant_id_fn(),
        'day_count_convention', 'A365F', 'day_count_a365f');
    PERFORM ores_dq_badge_mappings_upsert_fn(ores_utility_system_tenant_id_fn(),
        'day_count_convention', '30/360', 'day_count_thirty_360');

    PERFORM ores_dq_badge_mappings_upsert_fn(ores_utility_system_tenant_id_fn(),
        'tenor_convention', 'RATES_SPOT_FORWARD', 'tenor_convention_spot_forward');
    PERFORM ores_dq_badge_mappings_upsert_fn(ores_utility_system_tenant_id_fn(),
        'tenor_convention', 'RATES_SPOT_FOMC', 'tenor_convention_spot_fomc');

    PERFORM ores_dq_badge_mappings_upsert_fn(ores_utility_system_tenant_id_fn(),
        'bootstrap_curve_role', 'DEPOSIT', 'bootstrap_curve_role_deposit');
    PERFORM ores_dq_badge_mappings_upsert_fn(ores_utility_system_tenant_id_fn(),
        'bootstrap_curve_role', 'FRA', 'bootstrap_curve_role_fra');
    PERFORM ores_dq_badge_mappings_upsert_fn(ores_utility_system_tenant_id_fn(),
        'bootstrap_curve_role', 'SWAP', 'bootstrap_curve_role_swap');
    PERFORM ores_dq_badge_mappings_upsert_fn(ores_utility_system_tenant_id_fn(),
        'bootstrap_curve_role', 'FX_FORWARD', 'bootstrap_curve_role_fx_forward');
    PERFORM ores_dq_badge_mappings_upsert_fn(ores_utility_system_tenant_id_fn(),
        'bootstrap_curve_role', 'XCCY_BASIS', 'bootstrap_curve_role_xccy_basis');

    PERFORM ores_dq_badge_mappings_upsert_fn(ores_utility_system_tenant_id_fn(),
        'curve_publish_state', 'published', 'curve_publish_state_published');
    PERFORM ores_dq_badge_mappings_upsert_fn(ores_utility_system_tenant_id_fn(),
        'curve_publish_state', 'withdrawn', 'curve_publish_state_withdrawn');
    PERFORM ores_dq_badge_mappings_upsert_fn(ores_utility_system_tenant_id_fn(),
        'curve_publish_state', 'superseded', 'curve_publish_state_superseded');

    -- cut_family, cut_values and cut_authorisation: the words the cut type
    -- screens print. The codes are the reporting lookups' own, so a kind's
    -- family code and the value words a screen reads paint from one place.
    PERFORM ores_dq_badge_mappings_upsert_fn(ores_utility_system_tenant_id_fn(),
        'cut_family', 'end_of_day', 'cut_family_end_of_day');
    PERFORM ores_dq_badge_mappings_upsert_fn(ores_utility_system_tenant_id_fn(),
        'cut_family', 'start_of_day', 'cut_family_start_of_day');
    PERFORM ores_dq_badge_mappings_upsert_fn(ores_utility_system_tenant_id_fn(),
        'cut_family', 'verification', 'cut_family_verification');
    PERFORM ores_dq_badge_mappings_upsert_fn(ores_utility_system_tenant_id_fn(),
        'cut_family', 'intraday', 'cut_family_intraday');
    PERFORM ores_dq_badge_mappings_upsert_fn(ores_utility_system_tenant_id_fn(),
        'cut_family', 'consumer', 'cut_family_consumer');

    PERFORM ores_dq_badge_mappings_upsert_fn(ores_utility_system_tenant_id_fn(),
        'cut_values', 'official', 'cut_values_official');
    PERFORM ores_dq_badge_mappings_upsert_fn(ores_utility_system_tenant_id_fn(),
        'cut_values', 'indicative', 'cut_values_indicative');

    PERFORM ores_dq_badge_mappings_upsert_fn(ores_utility_system_tenant_id_fn(),
        'cut_authorisation', 'unsigned', 'cut_authorisation_unsigned');

    -- =============================================================================
    -- Summary
    -- =============================================================================
END $$;

\qecho '--- Summary ---'

select 'Badge Severities' as entity, count(*) as count
from ores_dq_badge_severities_tbl
where valid_to = ores_utility_infinity_timestamp_fn()
union all
select 'Code Domains', count(*)
from ores_dq_code_domains_tbl
where valid_to = ores_utility_infinity_timestamp_fn()
union all
select 'Badge Definitions', count(*)
from ores_dq_badge_definitions_tbl
where valid_to = ores_utility_infinity_timestamp_fn()
union all
select 'Badge Mappings', count(*)
from ores_dq_badge_mappings_tbl
where valid_to = ores_utility_infinity_timestamp_fn()
order by entity;
