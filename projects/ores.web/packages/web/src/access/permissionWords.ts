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

import { PERMISSION, type Permission } from './permissions.js';

/**
 * What a permission lets a person do, in the words a person uses.
 *
 * A reader is told "you need to be able to see the accounts of your tenant" and
 * never `iam::accounts:read`. The table is typed by {@link Permission}, so a
 * permission added without words does not compile.
 */
const WORDS = {
    [PERMISSION.accountsRead]: 'permissionWords.accountsRead',
    [PERMISSION.accountsUpdate]: 'permissionWords.accountsUpdate',
    [PERMISSION.accountsLock]: 'permissionWords.accountsLock',
    [PERMISSION.accountsReset]: 'permissionWords.accountsReset',
    [PERMISSION.loginInfoRead]: 'permissionWords.loginInfoRead',
    [PERMISSION.agentGrantsCreate]: 'permissionWords.agentGrantsCreate',
    [PERMISSION.agentGrantsRead]: 'permissionWords.agentGrantsRead',
    [PERMISSION.agentGrantsRevoke]: 'permissionWords.agentGrantsRevoke',
    [PERMISSION.partiesRead]: 'permissionWords.partiesRead',
    [PERMISSION.partiesWrite]: 'permissionWords.partiesWrite',
    [PERMISSION.counterpartiesWrite]: 'permissionWords.counterpartiesWrite',
    [PERMISSION.booksRead]: 'permissionWords.booksRead',
    [PERMISSION.booksWrite]: 'permissionWords.booksWrite',
    [PERMISSION.contactsRead]: 'permissionWords.contactsRead',
    [PERMISSION.contactsWrite]: 'permissionWords.contactsWrite',
    [PERMISSION.organisationRead]: 'permissionWords.organisationRead',
    [PERMISSION.rolesRead]: 'permissionWords.rolesRead',
    [PERMISSION.rolesAssign]: 'permissionWords.rolesAssign',
    [PERMISSION.sessionsRead]: 'permissionWords.sessionsRead',
    [PERMISSION.deploymentRead]: 'permissionWords.deploymentRead',
    [PERMISSION.curveSnapshotsRead]: 'permissionWords.curveSnapshotsRead',
    [PERMISSION.observationsWrite]: 'permissionWords.observationsWrite',
    [PERMISSION.fixingsWrite]: 'permissionWords.fixingsWrite',
    [PERMISSION.fxFeedsRead]: 'permissionWords.fxFeedsRead',
    [PERMISSION.irFeedsRead]: 'permissionWords.irFeedsRead',
    [PERMISSION.feedsRun]: 'permissionWords.feedsRun',
    [PERMISSION.reportDefinitionsRead]: 'permissionWords.reportDefinitionsRead',
    [PERMISSION.reportDefinitionsWrite]: 'permissionWords.reportDefinitionsWrite',
    [PERMISSION.reportInstancesRead]: 'permissionWords.reportInstancesRead',
    [PERMISSION.reportInstancesWrite]: 'permissionWords.reportInstancesWrite',
    [PERMISSION.reportDefinitionsDelete]: 'permissionWords.reportDefinitionsDelete',
    [PERMISSION.systemSettingsWrite]: 'permissionWords.systemSettingsWrite',
    [PERMISSION.pricingEnginesRead]: 'permissionWords.pricingEnginesRead',
    [PERMISSION.pricingEnginesWrite]: 'permissionWords.pricingEnginesWrite',
    [PERMISSION.pricingEnginesDelete]: 'permissionWords.pricingEnginesDelete',
    [PERMISSION.engineSettingsRead]: 'permissionWords.engineSettingsRead',
    [PERMISSION.engineSettingsWrite]: 'permissionWords.engineSettingsWrite',
    [PERMISSION.engineSettingsDelete]: 'permissionWords.engineSettingsDelete',
    [PERMISSION.sensitivityTemplatesRead]: 'permissionWords.sensitivityTemplatesRead',
    [PERMISSION.sensitivityTemplatesWrite]: 'permissionWords.sensitivityTemplatesWrite',
    [PERMISSION.sensitivityTemplatesDelete]: 'permissionWords.sensitivityTemplatesDelete',
    [PERMISSION.cutsRead]: 'permissionWords.cutsRead',
    [PERMISSION.marketReadinessRead]: 'permissionWords.marketReadinessRead',
    [PERMISSION.curvePublishesRead]: 'permissionWords.curvePublishesRead',
    [PERMISSION.fxForwardPublishesRead]: 'permissionWords.fxForwardPublishesRead',
    [PERMISSION.curveBootstrapCompute]: 'permissionWords.curveBootstrapCompute',
    [PERMISSION.curveBlueprintsDelete]: 'permissionWords.curveBlueprintsDelete',
    [PERMISSION.curveBlueprintsWrite]: 'permissionWords.curveBlueprintsWrite',
    [PERMISSION.fxVolSurfacePublishesRead]: 'permissionWords.fxVolSurfacePublishesRead',
    [PERMISSION.irVolSurfacePublishesRead]: 'permissionWords.irVolSurfacePublishesRead',
    [PERMISSION.cutsTake]: 'permissionWords.cutsTake',
    [PERMISSION.cutKindsRead]: 'permissionWords.cutKindsRead',
    [PERMISSION.cutKindsWrite]: 'permissionWords.cutKindsWrite',
    [PERMISSION.cutKindsDelete]: 'permissionWords.cutKindsDelete',
    [PERMISSION.vaultSecretsRead]: 'permissionWords.vaultSecretsRead',
    [PERMISSION.vaultSecretsWrite]: 'permissionWords.vaultSecretsWrite',
    [PERMISSION.vaultSecretsResolve]: 'permissionWords.vaultSecretsResolve',
    [PERMISSION.vaultSecretsDelete]: 'permissionWords.vaultSecretsDelete',
    [PERMISSION.dqDatasetsRead]: 'permissionWords.dqDatasetsRead',
    [PERMISSION.dqDatasetsWrite]: 'permissionWords.dqDatasetsWrite',
} as const satisfies Record<Permission, string>;

/** The translation key for what a permission allows. */
export function wordsFor(permission: Permission): string {
    return WORDS[permission];
}
