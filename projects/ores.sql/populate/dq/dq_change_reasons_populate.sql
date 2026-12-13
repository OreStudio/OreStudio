/* -*- sql-product: postgres; tab-width: 4; indent-tabs-mode: nil -*-
 *
 * Copyright (C) 2025 Marco Craveiro <marco.craveiro@gmail.com>
 *
 * This program is free software; you can redistribute it and/or modify it under
 * the terms of the GNU General Public License as published by the Free Software
 * Foundation; either version 3 of the License, or (at your option) any later
 * version.
 *
 * This program is distributed in the hope that it will be useful, but WITHOUT
 * ANY WARRANTY; without even the implied warranty of MERCHANTABILITY or FITNESS
 * FOR A PARTICULAR PURPOSE. See the GNU General Public License for more details.
 *
 * You should have received a copy of the GNU General Public License along with
 * this program; if not, write to the Free Software Foundation, Inc., 51
 * Franklin Street, Fifth Floor, Boston, MA 02110-1301, USA.
 *
 */

/**
 * Change Reasons Population Script
 *
 * Seeds the database with change reason categories and change reasons.
 * This script is idempotent.
 *
 * Taxonomy is aligned with regulatory standards:
 * - BCBS 239 (Risk Data Aggregation)
 * - FRTB (Fundamental Review of the Trading Book)
 * - FINRA (Financial Industry Regulatory Authority)
 * - MiFID II (Markets in Financial Instruments Directive)
 *
 * Categories:
 * - system: Auto-assigned reasons (not user-selectable)
 *   - initial_load: System bootstrap or migration
 *   - new_record: Normal operational record creation (human or machine)
 *   - external_data_import: External vendor/file import (requires data lineage)
 * - common: Universal data quality reasons (BCBS 239 / FRTB aligned)
 * - trade: Trade lifecycle reasons (FINRA / MiFID II aligned)
 *
 * Reason code format: "category.reason_name"
 *
 * The upsert function signature is:
 *   ores_dq_change_reasons_upsert_fn(
 *       tenant_id, code, description, category_code,
 *       applies_to_new, applies_to_amend, applies_to_delete,
 *       requires_commentary, display_order)
 */

DO $$
BEGIN
    -- =============================================================================
    -- Change Reason Categories
    -- =============================================================================

    -- --- Change Reason Categories ---

    PERFORM ores_dq_change_reason_categories_upsert_fn(ores_utility_system_tenant_id_fn(),
        'system',
        'System-generated reasons for automatic operations (not user-selectable)'
    );

    PERFORM ores_dq_change_reason_categories_upsert_fn(ores_utility_system_tenant_id_fn(),
        'common',
        'Universal data quality reasons aligned with BCBS 239 and FRTB standards'
    );

    PERFORM ores_dq_change_reason_categories_upsert_fn(ores_utility_system_tenant_id_fn(),
        'trade',
        'Trade lifecycle reasons aligned with FINRA and MiFID II standards'
    );

    PERFORM ores_dq_change_reason_categories_upsert_fn(ores_utility_system_tenant_id_fn(),
        'access',
        'Why a person is given a role, in the words an administrator uses'
    );

    PERFORM ores_dq_change_reason_categories_upsert_fn(ores_utility_system_tenant_id_fn(),
        'fixing',
        'Why a party states a fixing of its own, in the words its operations use'
    );

    PERFORM ores_dq_change_reason_categories_upsert_fn(ores_utility_system_tenant_id_fn(),
        'surface',
        'Why a party resolves a finding of a volatility surface, in the words its traders use'
    );

    -- =============================================================================
    -- Change Reasons: System Category
    -- =============================================================================


    -- --- Change Reasons: System ---

    -- System reasons (auto-assigned, not user-selectable)
    PERFORM ores_dq_change_reasons_upsert_fn(ores_utility_system_tenant_id_fn(),
        'system.initial_load',
        'Initial system bootstrap or migration',
        'system',
        true,   -- applies to new
        false,  -- not for amend
        false,  -- not for delete
        false,  -- no commentary required
        0       -- display order
    );

    PERFORM ores_dq_change_reasons_upsert_fn(ores_utility_system_tenant_id_fn(),
        'system.new_record',
        'New record created during normal operations',
        'system',
        true,   -- applies to new
        false,  -- not for amend
        false,  -- not for delete
        false,  -- no commentary required
        10      -- display order
    );

    PERFORM ores_dq_change_reasons_upsert_fn(ores_utility_system_tenant_id_fn(),
        'system.update',
        'Existing record changed during normal operations',
        'system',
        false,  -- not for new
        true,   -- applies to amend
        false,  -- not for delete
        false,  -- no commentary required
        15      -- display order
    );

    PERFORM ores_dq_change_reasons_upsert_fn(ores_utility_system_tenant_id_fn(),
        'system.dispatch_failed',
        'A run could not be started, so it was failed without running',
        'system',
        false,  -- not for new
        true,   -- applies to amend
        false,  -- not for delete
        false,  -- no commentary required
        16      -- display order
    );

    PERFORM ores_dq_change_reasons_upsert_fn(ores_utility_system_tenant_id_fn(),
        'system.external_data_import',
        'External data import (requires data lineage)',
        'system',
        false,  -- not for new
        true,   -- applies to amend (imports can update existing records)
        false,  -- not for delete
        true,   -- commentary REQUIRED (data lineage)
        20      -- display order
    );

    PERFORM ores_dq_change_reasons_upsert_fn(ores_utility_system_tenant_id_fn(),
        'system.test',
        'Test data for automated testing',
        'system',
        true,   -- applies to new
        true,   -- applies to amend
        true,   -- applies to delete
        false,  -- no commentary required
        30      -- display order
    );

    PERFORM ores_dq_change_reasons_upsert_fn(ores_utility_system_tenant_id_fn(),
        'system.import',
        'Data imported via CLI import command',
        'system',
        true,   -- applies to new
        true,   -- applies to amend
        false,  -- not for delete
        false,  -- no commentary required
        40      -- display order
    );

    PERFORM ores_dq_change_reasons_upsert_fn(ores_utility_system_tenant_id_fn(),
        'system.calendar_materialisation',
        'Calendar dates (re)computed by the calendar materialisation service',
        'system',
        true,   -- applies to new
        true,   -- applies to amend (extending the materialised horizon)
        false,  -- not for delete
        false,  -- no commentary required
        45      -- display order
    );

    PERFORM ores_dq_change_reasons_upsert_fn(ores_utility_system_tenant_id_fn(),
        'system.tenant_terminated',
        'Tenant marked as terminated',
        'system',
        false,  -- not for new
        true,   -- applies to amend (termination is updating status)
        false,  -- not for delete
        false,  -- no commentary required
        50      -- display order
    );

    PERFORM ores_dq_change_reasons_upsert_fn(ores_utility_system_tenant_id_fn(),
        'system.admin_reset',
        'Data reset by system administrator for re-provisioning',
        'system',
        false,  -- not for new
        true,   -- applies to amend (reset modifies existing records)
        false,  -- not for delete
        false,  -- no commentary required
        60      -- display order
    );

    PERFORM ores_dq_change_reasons_upsert_fn(ores_utility_system_tenant_id_fn(),
        'system.derived_series',
        'A market_series claimed as a derived output on its first republish (e.g. IR curve bootstrap)',
        'system',
        false,  -- not for new
        true,   -- applies to amend (reclassifying an existing OBSERVED series)
        false,  -- not for delete
        false,  -- no commentary required
        65      -- display order
    );

    PERFORM ores_dq_change_reasons_upsert_fn(ores_utility_system_tenant_id_fn(),
        'system.curve_bootstrap',
        'Market observation and lineage rows written by an IR curve bootstrap republish',
        'system',
        true,   -- applies to new
        true,   -- applies to amend (a rerun over the same as_of version-bumps the lineage row)
        false,  -- not for delete
        false,  -- no commentary required
        66      -- display order
    );

    PERFORM ores_dq_change_reasons_upsert_fn(ores_utility_system_tenant_id_fn(),
        'system.calibration',
        'A calibration set a feed''s start level, its mixture or its variance from the public fixings',
        'system',
        true,   -- applies to new (a variance calibration stores its input and its fit)
        true,   -- applies to amend (a calibration is a new version of the feed config)
        false,  -- not for delete
        false,  -- no commentary required
        66      -- display order
    );

    PERFORM ores_dq_change_reasons_upsert_fn(ores_utility_system_tenant_id_fn(),
        'system.review',
        'A reviewer approved, rejected or superseded a variance calibration, or a feed was pointed at the approved one',
        'system',
        false,  -- not for new
        true,   -- applies to amend (a decision is a new version of the calibration or the feed config)
        false,  -- not for delete
        true,   -- commentary required (the reviewer''s reason)
        67      -- display order
    );

    PERFORM ores_dq_change_reasons_upsert_fn(ores_utility_system_tenant_id_fn(),
        'system.publication',
        'One act of publishing was recorded: the row states the party, the account that ran it and the instant it published at',
        'system',
        true,   -- for new (an act is a new row and never edited)
        false,  -- not for amend
        false,  -- not for delete
        false,  -- no commentary required
        67      -- display order
    );

    PERFORM ores_dq_change_reasons_upsert_fn(ores_utility_system_tenant_id_fn(),
        'system.build_message',
        'A message of an attempt to build a produced object was recorded: the row states the step, the severity and the text',
        'system',
        true,   -- for new (a message is a new row and never edited)
        false,  -- not for amend
        false,  -- not for delete
        false,  -- no commentary required
        67      -- display order
    );

    PERFORM ores_dq_change_reasons_upsert_fn(ores_utility_system_tenant_id_fn(),
        'system.curve_published',
        'A curve publish applied the approved set: the record stamps who published it and when',
        'system',
        false,  -- not for new
        true,   -- applies to amend (the stamp is a new version of the subject row)
        false,  -- not for delete
        false,  -- no commentary required
        67      -- display order
    );

    PERFORM ores_dq_change_reasons_upsert_fn(ores_utility_system_tenant_id_fn(),
        'system.fx_forward_published',
        'An FX forward publish applied the approved set: the record stamps who published it and when',
        'system',
        false,  -- not for new
        true,   -- applies to amend (the stamp is a new version of the subject row)
        false,  -- not for delete
        false,  -- no commentary required
        67      -- display order
    );

    PERFORM ores_dq_change_reasons_upsert_fn(ores_utility_system_tenant_id_fn(),
        'system.surface_calibration',
        'A calibration fitted an FX volatility surface blueprint to its quotes and wrote the candidate, its grid and its lineage',
        'system',
        true,   -- applies to new
        true,   -- applies to amend (a rerun at the same as-of is a new version)
        false,  -- not for delete
        false,  -- no commentary required
        67      -- display order
    );

    PERFORM ores_dq_change_reasons_upsert_fn(ores_utility_system_tenant_id_fn(),
        'system.curve_withdrawn',
        'A published curve was taken out of use: the record stamps the account, the instant and the reason',
        'system',
        false,  -- not for new
        true,   -- applies to amend (the end is a new version of the subject row)
        false,  -- not for delete
        false,  -- no commentary required
        68      -- display order
    );

    PERFORM ores_dq_change_reasons_upsert_fn(ores_utility_system_tenant_id_fn(),
        'system.curve_superseded',
        'A later published set replaced a published curve: the record links the successor request and its as-of',
        'system',
        false,  -- not for new
        true,   -- applies to amend (the link is a new version of the superseded row)
        false,  -- not for delete
        false,  -- no commentary required
        69      -- display order
    );

    PERFORM ores_dq_change_reasons_upsert_fn(ores_utility_system_tenant_id_fn(),
        'system.fx_forward_superseded',
        'A later published forward set replaced a published one: the record links the successor request and its as-of',
        'system',
        false,  -- not for new
        true,   -- applies to amend (the link is a new version of the superseded row)
        false,  -- not for delete
        false,  -- no commentary required
        69      -- display order
    );

    PERFORM ores_dq_change_reasons_upsert_fn(ores_utility_system_tenant_id_fn(),
        'system.surface_published',
        'A surface publish applied the approved calibration: the record stamps who published it and when',
        'system',
        false,  -- not for new
        true,   -- applies to amend (the stamp is a new version of the subject row)
        false,  -- not for delete
        false,  -- no commentary required
        70      -- display order
    );

    -- A withdrawal ends a published set without deleting it: the new version
    -- states the reason, the account and the request, and the set stays readable.
    PERFORM ores_dq_change_reasons_upsert_fn(ores_utility_system_tenant_id_fn(),
        'system.surface_withdrawn',
        'A published surface left use: the record stamps who withdrew it, when and why',
        'system',
        false,  -- not for new
        true,   -- applies to amend (the withdrawal is a new version of the subject row)
        false,  -- not for delete
        true,   -- the reason is required
        71      -- display order
    );

    PERFORM ores_dq_change_reasons_upsert_fn(ores_utility_system_tenant_id_fn(),
        'system.forward_withdrawn',
        'A published forward set left use: the record stamps who withdrew it, when and why',
        'system',
        false,  -- not for new
        true,   -- applies to amend
        false,  -- not for delete
        true,   -- the reason is required
        72      -- display order
    );

    PERFORM ores_dq_change_reasons_upsert_fn(ores_utility_system_tenant_id_fn(),
        'system.surface_superseded',
        'A later published surface replaced a published one: the record links the successor request and its as-of',
        'system',
        false,  -- not for new
        true,   -- applies to amend (the link is a new version of the superseded row)
        false,  -- not for delete
        false,  -- no commentary required
        71      -- display order
    );

    -- =============================================================================
    -- Change Reasons: Common Category (BCBS 239 / FRTB aligned)
    -- =============================================================================


    -- --- Change Reasons: Common (BCBS 239 / FRTB) ---

    PERFORM ores_dq_change_reasons_upsert_fn(ores_utility_system_tenant_id_fn(),
        'common.non_material_update',
        'Non-material update (Touch)',
        'common',
        false,  -- not for new
        true,   -- applies to amend
        false,  -- not for delete
        false,  -- commentary optional
        10
    );

    PERFORM ores_dq_change_reasons_upsert_fn(ores_utility_system_tenant_id_fn(),
        'common.rectification',
        'User/Booking Error',
        'common',
        false,  -- not for new
        true,   -- applies to amend
        true,   -- applies to delete
        false,  -- commentary optional
        20
    );

    PERFORM ores_dq_change_reasons_upsert_fn(ores_utility_system_tenant_id_fn(),
        'common.duplicate',
        'Duplicate Record',
        'common',
        false,  -- not for new
        false,  -- not for amend
        true,   -- applies to delete
        false,  -- commentary optional
        30
    );

    PERFORM ores_dq_change_reasons_upsert_fn(ores_utility_system_tenant_id_fn(),
        'common.stale_data',
        'Data not updated within required liquidity horizon',
        'common',
        false,  -- not for new
        true,   -- applies to amend
        true,   -- applies to delete
        false,  -- commentary optional
        40
    );

    PERFORM ores_dq_change_reasons_upsert_fn(ores_utility_system_tenant_id_fn(),
        'common.outlier_correction',
        'Manual override after plausibility check failure',
        'common',
        false,  -- not for new
        true,   -- applies to amend
        true,   -- applies to delete
        true,   -- commentary REQUIRED
        50
    );

    PERFORM ores_dq_change_reasons_upsert_fn(ores_utility_system_tenant_id_fn(),
        'common.feed_failure',
        'Upstream vendor/API data issue',
        'common',
        false,  -- not for new
        true,   -- applies to amend
        true,   -- applies to delete
        true,   -- commentary REQUIRED
        60
    );

    PERFORM ores_dq_change_reasons_upsert_fn(ores_utility_system_tenant_id_fn(),
        'common.mapping_error',
        'Incorrect ID translation (e.g., ISIN to FIGI)',
        'common',
        false,  -- not for new
        true,   -- applies to amend
        true,   -- applies to delete
        true,   -- commentary REQUIRED
        70
    );

    PERFORM ores_dq_change_reasons_upsert_fn(ores_utility_system_tenant_id_fn(),
        'common.judgmental_override',
        'Expert judgment when market prices unavailable',
        'common',
        false,  -- not for new
        true,   -- applies to amend
        true,   -- applies to delete
        true,   -- commentary REQUIRED
        80
    );

    PERFORM ores_dq_change_reasons_upsert_fn(ores_utility_system_tenant_id_fn(),
        'common.regulatory',
        'Mandatory compliance adjustment',
        'common',
        false,  -- not for new
        true,   -- applies to amend
        true,   -- applies to delete
        true,   -- commentary REQUIRED
        90
    );

    PERFORM ores_dq_change_reasons_upsert_fn(ores_utility_system_tenant_id_fn(),
        'common.other',
        'Exceptional (requires audit note)',
        'common',
        false,  -- not for new
        true,   -- applies to amend
        true,   -- applies to delete
        true,   -- commentary REQUIRED
        1000    -- display last
    );

    -- =============================================================================
    -- Change Reasons: Trade Category (FINRA / MiFID II aligned)
    -- =============================================================================


    -- --- Change Reasons: Trade (FINRA / MiFID II) ---

    PERFORM ores_dq_change_reasons_upsert_fn(ores_utility_system_tenant_id_fn(),
        'trade.fat_finger',
        'Erroneous execution (wrong quantity/price)',
        'trade',
        false,  -- not for new
        true,   -- applies to amend
        true,   -- applies to delete
        false,  -- commentary optional
        10
    );

    PERFORM ores_dq_change_reasons_upsert_fn(ores_utility_system_tenant_id_fn(),
        'trade.system_malfunction',
        'Technical glitch or algorithm issue',
        'trade',
        false,  -- not for new
        true,   -- applies to amend
        true,   -- applies to delete
        true,   -- commentary REQUIRED
        20
    );

    PERFORM ores_dq_change_reasons_upsert_fn(ores_utility_system_tenant_id_fn(),
        'trade.corporate_action',
        'Stock split, dividend, or merger adjustment',
        'trade',
        false,  -- not for new
        true,   -- applies to amend
        true,   -- applies to delete
        false,  -- commentary optional
        30
    );

    PERFORM ores_dq_change_reasons_upsert_fn(ores_utility_system_tenant_id_fn(),
        'trade.allocation_swap',
        'House to client sub-account reallocation',
        'trade',
        false,  -- not for new
        true,   -- applies to amend
        true,   -- applies to delete
        false,  -- commentary optional
        40
    );

    PERFORM ores_dq_change_reasons_upsert_fn(ores_utility_system_tenant_id_fn(),
        'trade.re_booking',
        'Wrong legal entity correction',
        'trade',
        false,  -- not for new
        true,   -- applies to amend
        true,   -- applies to delete
        true,   -- commentary REQUIRED
        50
    );

    PERFORM ores_dq_change_reasons_upsert_fn(ores_utility_system_tenant_id_fn(),
        'trade.other',
        'Exceptional (requires audit note)',
        'trade',
        false,  -- not for new
        true,   -- applies to amend
        true,   -- applies to delete
        true,   -- commentary REQUIRED
        1000    -- display last
    );

    -- =============================================================================
    -- Change Reasons: Access Category
    -- =============================================================================

    -- --- Change Reasons: Access ---

    -- Why a role is given. They apply to a new grant only: taking a role away
    -- closes the grant, which records no reason of its own.
    PERFORM ores_dq_change_reasons_upsert_fn(ores_utility_system_tenant_id_fn(),
        'access.new_joiner',
        'A new joiner needs the role to do their work',
        'access',
        true,   -- applies to new
        false,  -- not for amend
        false,  -- not for delete
        false,  -- no commentary required
        10
    );

    PERFORM ores_dq_change_reasons_upsert_fn(ores_utility_system_tenant_id_fn(),
        'access.role_change',
        'The person moved to work that needs the role',
        'access',
        true,   -- applies to new
        false,  -- not for amend
        false,  -- not for delete
        false,  -- no commentary required
        20
    );

    PERFORM ores_dq_change_reasons_upsert_fn(ores_utility_system_tenant_id_fn(),
        'access.cover_for_absence',
        'The person covers for a colleague who is away',
        'access',
        true,   -- applies to new
        false,  -- not for amend
        false,  -- not for delete
        false,  -- no commentary required
        30
    );

    PERFORM ores_dq_change_reasons_upsert_fn(ores_utility_system_tenant_id_fn(),
        'access.access_review',
        'An access review found the role is needed',
        'access',
        true,   -- applies to new
        false,  -- not for amend
        false,  -- not for delete
        false,  -- no commentary required
        40
    );

    -- --- Change Reasons: Fixing ---

    -- Why a party states a fixing of its own. Each one asks for commentary,
    -- because the value is one the platform did not observe and the person who
    -- authorises it reads where it came from. They apply to a new statement
    -- only: a later value for the same day is a new statement, not an amend.
    PERFORM ores_dq_change_reasons_upsert_fn(ores_utility_system_tenant_id_fn(),
        'fixing.not_published',
        'No publisher stated a value for the day',
        'fixing',
        true,   -- applies to new
        false,  -- not for amend
        false,  -- not for delete
        true,   -- commentary required
        10
    );

    PERFORM ores_dq_change_reasons_upsert_fn(ores_utility_system_tenant_id_fn(),
        'fixing.publisher_correction',
        'The publisher corrected its value and the correction has not arrived',
        'fixing',
        true,   -- applies to new
        false,  -- not for amend
        false,  -- not for delete
        true,   -- commentary required
        20
    );

    PERFORM ores_dq_change_reasons_upsert_fn(ores_utility_system_tenant_id_fn(),
        'fixing.contractual_fallback',
        'The trade''s terms name a fallback for the day',
        'fixing',
        true,   -- applies to new
        false,  -- not for amend
        false,  -- not for delete
        true,   -- commentary required
        30
    );

    PERFORM ores_dq_change_reasons_upsert_fn(ores_utility_system_tenant_id_fn(),
        'fixing.other',
        'Another reason, which the explanation states',
        'fixing',
        true,   -- applies to new
        false,  -- not for amend
        false,  -- not for delete
        true,   -- commentary required
        40
    );

    -- Why an authorised fixing leaves force. They apply to the withdrawal and
    -- not to a statement, so they are the delete of the category.
    PERFORM ores_dq_change_reasons_upsert_fn(ores_utility_system_tenant_id_fn(),
        'fixing.stated_in_error',
        'The fixing was stated in error',
        'fixing',
        false,  -- not for new
        false,  -- not for amend
        true,   -- applies to delete
        true,   -- commentary required
        50
    );

    PERFORM ores_dq_change_reasons_upsert_fn(ores_utility_system_tenant_id_fn(),
        'fixing.platform_value_arrived',
        'The platform now states the day, and the party reads that value',
        'fixing',
        false,  -- not for new
        false,  -- not for amend
        true,   -- applies to delete
        true,   -- commentary required
        60
    );

    -- --- Change Reasons: Surface ---

    -- Why a party resolves a finding of a volatility surface at an as-of. Each
    -- one asks for commentary, because the approver of the surface reads why the
    -- calibration left the quotes as they came.
    PERFORM ores_dq_change_reasons_upsert_fn(ores_utility_system_tenant_id_fn(),
        'surface.outlier_quote',
        'A quote is far from the rest of its smile and from the market',
        'surface',
        true,   -- applies to new
        false,  -- not for amend
        false,  -- not for delete
        true,   -- commentary required
        10
    );

    PERFORM ores_dq_change_reasons_upsert_fn(ores_utility_system_tenant_id_fn(),
        'surface.stale_quote',
        'A quote did not move with the market',
        'surface',
        true,   -- applies to new
        false,  -- not for amend
        false,  -- not for delete
        true,   -- commentary required
        20
    );

    PERFORM ores_dq_change_reasons_upsert_fn(ores_utility_system_tenant_id_fn(),
        'surface.no_sound_fit',
        'The quotes of the day give no sound surface',
        'surface',
        true,   -- applies to new
        false,  -- not for amend
        false,  -- not for delete
        true,   -- commentary required
        30
    );

    PERFORM ores_dq_change_reasons_upsert_fn(ores_utility_system_tenant_id_fn(),
        'surface.other',
        'Another reason, which the commentary states',
        'surface',
        true,   -- applies to new
        false,  -- not for amend
        false,  -- not for delete
        true,   -- commentary required
        40
    );

    -- Why a resolution stops standing. They apply to its withdrawal, so they are
    -- the delete of the category.
    PERFORM ores_dq_change_reasons_upsert_fn(ores_utility_system_tenant_id_fn(),
        'surface.recorded_in_error',
        'The resolution was recorded in error',
        'surface',
        false,  -- not for new
        false,  -- not for amend
        true,   -- applies to delete
        true,   -- commentary required
        50
    );

    PERFORM ores_dq_change_reasons_upsert_fn(ores_utility_system_tenant_id_fn(),
        'surface.source_corrected',
        'The source corrected its quotes, so the resolution is not needed',
        'surface',
        false,  -- not for new
        false,  -- not for amend
        true,   -- applies to delete
        true,   -- commentary required
        60
    );

    -- =============================================================================
    -- Summary
    -- =============================================================================
END $$;

\qecho '--- Summary ---'

select 'Change Reason Categories' as entity, count(*) as count
from ores_dq_change_reason_categories_tbl where valid_to = ores_utility_infinity_timestamp_fn()
union all
select 'Change Reasons (system)', count(*)
from ores_dq_change_reasons_tbl where category_code = 'system' and valid_to = ores_utility_infinity_timestamp_fn()
union all
select 'Change Reasons (common)', count(*)
from ores_dq_change_reasons_tbl where category_code = 'common' and valid_to = ores_utility_infinity_timestamp_fn()
union all
select 'Change Reasons (trade)', count(*)
from ores_dq_change_reasons_tbl where category_code = 'trade' and valid_to = ores_utility_infinity_timestamp_fn()
union all
select 'Change Reasons (access)', count(*)
from ores_dq_change_reasons_tbl where category_code = 'access' and valid_to = ores_utility_infinity_timestamp_fn()
union all
select 'Change Reasons (fixing)', count(*)
from ores_dq_change_reasons_tbl where category_code = 'fixing' and valid_to = ores_utility_infinity_timestamp_fn()
union all
select 'Change Reasons (surface)', count(*)
from ores_dq_change_reasons_tbl where category_code = 'surface' and valid_to = ores_utility_infinity_timestamp_fn()
order by entity;
