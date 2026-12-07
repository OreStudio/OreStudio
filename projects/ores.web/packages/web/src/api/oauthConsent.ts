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

import { z } from 'zod';
import { request } from './transport.js';

/*
 * What a client asked a person for at the authorization endpoint, and the
 * person's decision. The gateway keeps the request under the identifier the
 * consent page's address carries.
 */

const requestSchema = z.looseObject({
    clientName: z.string(),
    clientUri: z.string(),
    clientId: z.string(),
    redirectHost: z.string(),
    agentName: z.string(),
});

const decisionSchema = z.looseObject({ redirect: z.string() });

export type ConsentRequest = z.infer<typeof requestSchema>;

/** The decision a person gives: an approval states the role and the days. */
export type ConsentDecision =
    | { readonly approve: true; readonly role: string; readonly validDays: number }
    | { readonly approve: false };

const base = '/api/oauth/requests';

/*
 * Where a person was going when the sign-in form took their place. The value
 * lives for the tab: a sign-in through a provider leaves the application and
 * comes back to its first screen, and this is how that screen knows to go on.
 */
const PENDING_KEY = 'ores.oauth.pendingConsent';

function tabStore(): Storage | null {
    try {
        return typeof window === 'undefined' ? null : window.sessionStorage;
    } catch {
        return null;
    }
}

export const oauthConsent = {
    async read(id: string): Promise<ConsentRequest> {
        return requestSchema.parse(
            await request(`${base}/${encodeURIComponent(id)}`, { method: 'GET' }),
        );
    },
    /** Decides the request and answers the address the browser goes to. */
    async decide(id: string, decision: ConsentDecision): Promise<string> {
        const reply = decisionSchema.parse(
            await request(`${base}/${encodeURIComponent(id)}/decision`, {
                method: 'POST',
                body: JSON.stringify(decision),
            }),
        );
        return reply.redirect;
    },
    /** Keeps the request a visitor must sign in to decide. */
    remember(id: string): void {
        tabStore()?.setItem(PENDING_KEY, id);
    },
    /** The request a sign-in interrupted, if one waits. */
    pending(): string | null {
        return tabStore()?.getItem(PENDING_KEY) ?? null;
    },
    forget(): void {
        tabStore()?.removeItem(PENDING_KEY);
    },
};
