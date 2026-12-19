/** -*- mode: typescript-ts-mode; tab-width: 4; indent-tabs-mode: nil -*-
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
 *
 */

/**
 * The permissions a screen or a form can need.
 *
 * Named once, here, so a wrong code is a compile error and not a screen that
 * quietly asks for something nobody holds. A screen or a form declares what it
 * needs from this list, and the menu, the route guard and the buttons that open
 * a form read that one declaration.
 */
export const PERMISSION = {
    accountsRead: 'iam::accounts:read',
    accountsUpdate: 'iam::accounts:update',
    accountsLock: 'iam::accounts:lock',
    accountsReset: 'iam::accounts:reset',
    loginInfoRead: 'iam::login_info:read',
    agentGrantsCreate: 'iam::agent_grants:create',
    agentGrantsRead: 'iam::agent_grants:read',
    agentGrantsRevoke: 'iam::agent_grants:revoke',
    partiesRead: 'refdata::parties:read',
    partiesWrite: 'refdata::parties:write',
    counterpartiesWrite: 'refdata::counterparties:write',
    booksRead: 'refdata::books:read',
    booksWrite: 'refdata::books:write',
    curveSnapshotsRead: 'marketdata::curve_snapshots:read',
    observationsWrite: 'marketdata::market_observations:write',
    fixingsWrite: 'marketdata::market_fixings:write',
    fxFeedsRead: 'synthetic::fx_spot_generation_configs:read',
    irFeedsRead: 'synthetic::ir_curve_generation_configs:read',
    feedsRun: 'synthetic::feeds:run',
    contactsRead: 'iam::account_contact_informations:read',
    contactsWrite: 'iam::account_contact_informations:write',
    organisationRead: 'iam::organisation:read',
    rolesRead: 'iam::roles:read',
    rolesAssign: 'iam::roles:assign',
    sessionsRead: 'iam::sessions:read',
    deploymentRead: 'installation::deployment:read',
    reportDefinitionsRead: 'reporting::report_definitions:read',
    reportDefinitionsWrite: 'reporting::report_definitions:write',
    /** Whether a person may read the runs, which the count of reports by health also needs. */
    reportInstancesRead: 'reporting::report_instances:read',
    /**
     * Whether a person may start a run of a report.
     *
     * Starting one is a write of a run, not of the definition it runs: a desk
     * that may run a report need not be allowed to change how it is configured.
     */
    reportInstancesWrite: 'reporting::report_instances:write',
    /**
     * Whether a person may take a schedule away from a report.
     *
     * Withdrawing a schedule is not a change to a definition but the removal of
     * something the definition holds, so it is the delete code the unschedule
     * operation checks and not the write.
     */
    reportDefinitionsDelete: 'reporting::report_definitions:delete',
    systemSettingsWrite: 'variability::system_settings:write',
    pricingEnginesRead: 'analytics::pricing_model_configs:read',
    pricingEnginesWrite: 'analytics::pricing_model_configs:write',
    pricingEnginesDelete: 'analytics::pricing_model_configs:delete',
    engineSettingsRead: 'reporting::engine_settings:read',
    engineSettingsWrite: 'reporting::engine_settings:write',
    engineSettingsDelete: 'reporting::engine_settings:delete',
    sensitivityTemplatesRead: 'analytics::sensitivity_templates:read',
    sensitivityTemplatesWrite: 'analytics::sensitivity_templates:write',
    sensitivityTemplatesDelete: 'analytics::sensitivity_templates:delete',
    /**
     * The cuts a party has taken, and the cut a run priced from.
     *
     * A cut has no write code a client reaches: the take is the write, and it
     * carries its own permission.
     */
    cutsRead: 'reporting::cuts:read',
    /** What a run left out, and what the market would make of a book set now. */
    marketReadinessRead: 'reporting::report_trade_market_readinesses:read',
    /** The published sets of each produced kind, which the read of produced objects asks for. */
    curvePublishesRead: 'marketdata::curve_publishes:read',
    fxForwardPublishesRead: 'marketdata::fx_forward_publishes:read',
    /** Building a curve's candidate now, which publishes nothing. */
    curveBootstrapCompute: 'marketdata::curve_bootstrap:compute',
    /** Retiring a curve blueprint, which the store refuses while a member reads it. */
    curveBlueprintsDelete: 'refdata::ir_curve_bootstrap_configs:delete',
    curveBlueprintsWrite: 'refdata::ir_curve_bootstrap_configs:write',
    fxVolSurfacePublishesRead: 'marketdata::fx_vol_surface_publishes:read',
    irVolSurfacePublishesRead: 'marketdata::ir_vol_surface_publishes:read',
    /**
     * Assembling and taking a cut by hand, which raises its authorisation where
     * the kind requires one. The take is the write a cut has.
     */
    cutsTake: 'reporting::cuts:take',
    /** The kinds of cut a report may select, which Reference data maintains. */
    cutKindsRead: 'reporting::cut_kinds:read',
    cutKindsWrite: 'reporting::cut_kinds:write',
    cutKindsDelete: 'reporting::cut_kinds:delete',
    /**
     * What the vault holds, and never the value of it.
     *
     * A value leaves the vault only through a resolve, which is a different
     * permission and an act the vault records.
     */
    vaultSecretsRead: 'vault::secrets:read',
    vaultSecretsWrite: 'vault::secrets:write',
    vaultSecretsResolve: 'vault::secrets:resolve',
    vaultSecretsDelete: 'vault::secrets:delete',
    /**
     * The data quality area's reads, and the right to start a publish.
     *
     * A publish dispatches the bundle's members as one workflow, so it is a
     * write of the published data and not of the dataset definitions.
     */
    dqDatasetsRead: 'dq::datasets:read',
    dqDatasetsWrite: 'dq::datasets:write',
} as const;

export type Permission = (typeof PERMISSION)[keyof typeof PERMISSION];

/**
 * The reads the list of produced objects answers for. A person who holds any
 * of them reads the kinds they hold, so a screen of that list asks for any.
 */
export const PRODUCED_OBJECT_READS: readonly Permission[] = [
    PERMISSION.curvePublishesRead,
    PERMISSION.fxForwardPublishesRead,
    PERMISSION.fxVolSurfacePublishesRead,
    PERMISSION.irVolSurfacePublishesRead,
];

/**
 * What a screen or a form needs before it can work.
 *
 * Every permission in `all`, and at least one in `any` when `any` is given. A
 * declaration with neither needs nothing.
 */
export interface Needs {
    readonly all?: readonly Permission[];
    readonly any?: readonly Permission[];
}

/** Whether what is held meets what is needed. */
export function meets(held: (code: Permission) => boolean, needs: Needs): boolean {
    const every = (needs.all ?? []).every(held);
    const some = needs.any === undefined || needs.any.length === 0 || needs.any.some(held);
    return every && some;
}
