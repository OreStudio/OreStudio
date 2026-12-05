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
 * System Settings Population Script
 *
 * Seeds the system_settings table with well-known system settings.
 * This script is idempotent - running it multiple times will not create
 * duplicate entries or overwrite existing values.
 */

DO $$
BEGIN
    -- -----------------------------------------------------------------------------
    -- Seed system settings with their default values (insert-if-absent)
    -- -----------------------------------------------------------------------------
    PERFORM ores_variability_system_settings_upsert_fn(ores_utility_system_tenant_id_fn(),
        'system.bootstrap_mode',
        'true',
        'boolean',
        'Indicates whether the system is in bootstrap mode (waiting for initial admin account).'
    );

    PERFORM ores_variability_system_settings_upsert_fn(ores_utility_system_tenant_id_fn(),
        'system.user_signups',
        'false',
        'boolean',
        'Controls whether user self-registration is allowed.'
    );

    PERFORM ores_variability_system_settings_upsert_fn(ores_utility_system_tenant_id_fn(),
        'system.signup_requires_authorization',
        'false',
        'boolean',
        'Controls whether a new sign-up waits for an administrator: when enabled, a registration that needs a decision leaves the account pending and raises an approval request, and the account cannot sign in until somebody decides it.'
    );

    PERFORM ores_variability_system_settings_upsert_fn(ores_utility_system_tenant_id_fn(),
        'system.disable_password_validation',
        'false',
        'boolean',
        'When enabled, disables strict password validation. FOR TESTING/DEVELOPMENT ONLY.'
    );

    PERFORM ores_variability_system_settings_upsert_fn(ores_utility_system_tenant_id_fn(),
        'system.synthetic_data_generation',
        'false',
        'boolean',
        'Enables synthetic test data generation in the UI. FOR TESTING/DEVELOPMENT ONLY.'
    );

    PERFORM ores_variability_system_settings_upsert_fn(ores_utility_system_tenant_id_fn(),
        'system.qa_validation_runner_enabled',
        'true',
        'boolean',
        'Shows the QA Validation Runner panel in ores.qt, used to run test_scenario docs and record results. Enabled by default; this is a fleet-wide manual-testing tool, not something to hide behind a build flag.'
    );

    PERFORM ores_variability_system_settings_upsert_fn(ores_utility_system_tenant_id_fn(),
        'onboarding.system',
        'false',
        'boolean',
        'Whether the system provisioner wizard has completed.'
    );

    -- -----------------------------------------------------------------------------
    -- IAM token lifetime settings
    -- -----------------------------------------------------------------------------
    PERFORM ores_variability_system_settings_upsert_fn(ores_utility_system_tenant_id_fn(),
        'iam.token.access_lifetime_seconds',
        '1800',
        'integer',
        'Lifetime in seconds of every issued JWT access token. Default is 1800 (30 minutes).'
    );

    PERFORM ores_variability_system_settings_upsert_fn(ores_utility_system_tenant_id_fn(),
        'iam.token.party_selection_lifetime_seconds',
        '300',
        'integer',
        'Lifetime in seconds of the short-lived party-selection step token. Default is 300 (5 minutes).'
    );

    PERFORM ores_variability_system_settings_upsert_fn(ores_utility_system_tenant_id_fn(),
        'iam.token.max_session_seconds',
        '28800',
        'integer',
        'Hard ceiling in seconds after which a session must re-authenticate regardless of refresh activity. Default is 28800 (8 hours).'
    );

    PERFORM ores_variability_system_settings_upsert_fn(ores_utility_system_tenant_id_fn(),
        'iam.token.refresh_threshold_pct',
        '80',
        'integer',
        'Percentage of token lifetime at which the client proactively requests a token refresh. Default is 80 (80%).'
    );

    -- -----------------------------------------------------------------------------
    -- Inbox schedule settings
    -- -----------------------------------------------------------------------------
    -- The inbox declares the job that closes approval requests nobody answered.
    -- The installation says how often it fires, because how often is worth
    -- sweeping depends on how many requests a deployment raises and how long
    -- its administrators take to answer.
    PERFORM ores_variability_system_settings_upsert_fn(ores_utility_system_tenant_id_fn(),
        'inbox.approval_expiry.schedule',
        '*/5 * * * *',
        'string',
        'Cron expression for the job that closes approval requests past their kind''s deadline. Default is every five minutes.'
    );

    -- The inbox declares the job that warns the deciders of a request that is
    -- close to running out. It is its own job rather than part of the sweep
    -- above, because warning somebody is a nudge and closing a queue is
    -- housekeeping: the two want different cadences.
    PERFORM ores_variability_system_settings_upsert_fn(ores_utility_system_tenant_id_fn(),
        'inbox.approval_expiry.reminder_schedule',
        '0 8 * * *',
        'string',
        'Cron expression for the job that warns the deciders of approval requests close to their deadline. Default is once a day at eight.'
    );

    -- An approved request whose apply stopped is resumed on this schedule
    -- until its kind's window ends. A failure that can pass is usually a service
    -- that comes back within minutes, so the default is every five minutes.
    PERFORM ores_variability_system_settings_upsert_fn(ores_utility_system_tenant_id_fn(),
        'inbox.apply_retry.schedule',
        '*/5 * * * *',
        'string',
        'Cron expression for the job that resumes approved requests whose apply stopped, and ends the ones whose window ran out. Default is every five minutes.'
    );

    -- How far ahead of its deadline a request is warned about. The window says
    -- what 'close' means, and an installation with a longer queue or slower
    -- administrators sets it longer.
    PERFORM ores_variability_system_settings_upsert_fn(ores_utility_system_tenant_id_fn(),
        'inbox.approval_expiry.reminder_window_seconds',
        '172800',
        'integer',
        'How far ahead of its deadline an approval request is warned about, in seconds. Default is 172800 (two days).'
    );

    -- -----------------------------------------------------------------------------
    -- Inbox queue settings
    -- -----------------------------------------------------------------------------
    -- An answered request leaves the queue, which leaves the person who answered
    -- it nothing to look at when a notice links back to what happened. The
    -- installation says how long an answered request stays in view, because how
    -- long it is worth looking at depends on how many requests a deployment
    -- raises and how long its administrators take to answer.
    PERFORM ores_variability_system_settings_upsert_fn(ores_utility_system_tenant_id_fn(),
        'inbox.approval_queue.answered_window_seconds',
        '86400',
        'integer',
        'How long an answered approval request stays in the queue''s answered tail, in seconds. Default is 86400 (one day).'
    );

    -- -----------------------------------------------------------------------------
    -- Approval enforcement
    -- -----------------------------------------------------------------------------
    -- A maker and checker pair exists to put a second person in front of what a
    -- person proposed. A deployment that is not carrying anyone's book -- a
    -- development installation, a test bed, a demonstration being set up -- gains
    -- nothing from waiting on a click it will always be given, and loses the time
    -- it spends waiting. So the installation states whether it enforces approvals
    -- at all, and every auto-approved request says in its decision which of the
    -- two closed it.
    --
    -- 'enforced' is the answer everywhere a decision has consequences. A
    -- deployment that answers 'auto_approved' approves every request as it is
    -- raised, with the system as its decider, and that is visible on the screen
    -- that reads the approvals and in the shell.
    PERFORM ores_variability_system_settings_upsert_fn(ores_utility_system_tenant_id_fn(),
        'system.approvals.mode',
        'enforced',
        'string',
        'Whether this installation enforces approvals: enforced or auto_approved. Default is enforced.'
    );
END $$;


-- Show summary
select name, data_type, value, description
from ores_variability_system_settings_tbl
where valid_to = ores_utility_infinity_timestamp_fn()
order by name;
