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

import { PERMISSION, PRODUCED_OBJECT_READS, type Needs } from './permissions.js';

/**
 * What each screen needs, declared once.
 *
 * The menu, the home page, the route guard and the tiles that lead to a screen
 * all read this, so a screen is offered exactly to the people who can use it
 * and a link that is drawn is a link that works.
 */
export const NEEDS = {
    /**
     * The accounts the reader may read. Row-level security decides which: the
     * whole tenant for an administrator, the people of the reader's parties for
     * a member.
     */
    people: { all: [PERMISSION.accountsRead] },
    /** The people of the parties the reader works in, for a reader without the account read. */
    staffOfMyParties: { all: [PERMISSION.organisationRead] },
    /** Either list, whichever the reader can use. */
    staff: { any: [PERMISSION.accountsRead, PERMISSION.organisationRead] },
    /** The roles of the tenant and who holds them. */
    roles: { all: [PERMISSION.rolesRead] },
    /** Every LLM agent grant in the reader's parties. */
    agentGrants: { all: [PERMISSION.agentGrantsRead] },
    /** The reporting hierarchy, read from the organisation. */
    hierarchy: { any: [PERMISSION.accountsRead, PERMISSION.organisationRead] },
    /** Assembling and taking a cut by hand, which also guards the take flow's route. */
    cutTaking: { all: [PERMISSION.cutsTake] },
    /** The secrets the installation keeps, and the consumers it may seal them to. */
    vaultSecrets: { all: [PERMISSION.vaultSecretsRead] },
    /** What the market makes of the party's trades, and what would settle the rest. */
    marketReadiness: { all: [PERMISSION.marketReadinessRead] },
    /** The health of what the platform builds: the read answers for the kinds the reader holds. */
    marketHealth: { any: PRODUCED_OBJECT_READS },
} as const satisfies Record<string, Needs>;

/** One tab of a screen, and what it needs. A tab with no needs is always there. */
export interface TabDefinition<Name extends string> {
    readonly name: Name;
    readonly needs?: Needs;
}

/**
 * The tabs a reader can use, in the order declared.
 *
 * A tab that reads something the reader may not read is not offered: showing it
 * and then answering with a refusal teaches them only that something is broken.
 */
export function tabsFor<Name extends string>(
    tabs: readonly TabDefinition<Name>[],
    can: (needs: Needs) => boolean,
): readonly Name[] {
    return tabs.filter((tab) => tab.needs === undefined || can(tab.needs)).map((tab) => tab.name);
}
