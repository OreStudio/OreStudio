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

import { QueryClient, QueryClientProvider } from '@tanstack/react-query';
import { renderToStaticMarkup } from 'react-dom/server';
import { describe, expect, it } from 'vitest';
import { TranslationProvider } from '../i18n/Provider.js';
import type { MySignUp } from '../api/signUps.js';
import { AwaitingAuthorisation } from './AwaitingAuthorisation.js';

/*
 * The screen of a person whose account waits for a decision.
 *
 * It owes four facts, and they are the whole of what the design lets such an
 * account know: what is happening, since when, until when, and what happens
 * next. The dates are asserted by the machine-readable value rather than by the
 * words a locale draws them in, because the words are the locale's and the
 * instants are the server's.
 */

const asked = '2026-12-05T01:54:04.134304Z';
const lapses = '2026-12-19T01:54:04.134304Z';

function render(signUp: MySignUp | undefined, failed = false): string {
    const client = new QueryClient({
        defaultOptions: { queries: { retry: false, retryOnMount: false } },
    });
    const query = client.getQueryCache().build(client, { queryKey: ['my-sign-up'] });
    if (failed) {
        query.setState({ status: 'error', error: new Error('no'), fetchStatus: 'idle' });
    } else if (signUp !== undefined) {
        query.setState({ status: 'success', data: signUp, fetchStatus: 'idle' });
    }
    return renderToStaticMarkup(
        <QueryClientProvider client={client}>
            <TranslationProvider>
                <AwaitingAuthorisation tenantName="Acme Corporation" onSignOut={() => undefined} />
            </TranslationProvider>
        </QueryClientProvider>,
    );
}

const waiting: MySignUp = {
    accountStatus: 'pending',
    state: 'waiting',
    requestedAt: asked,
    expiresAt: lapses,
};

describe('the screen of an account that waits', () => {
    it('states what is happening, and names the tenant that has to decide', () => {
        const html = render(waiting);

        expect(html).toContain('Your account is waiting for approval');
        expect(html).toContain('Acme Corporation');
    });

    it('states since when and until when, as the instants the server gave', () => {
        const html = render(waiting);

        expect(html).toContain('We asked on');
        expect(html).toContain(`<time dateTime="${asked}">`);
        expect(html).toContain('The request lapses on');
        expect(html).toContain(`<time dateTime="${lapses}">`);
    });

    it('states what happens next, and that an unanswered request lapses', () => {
        const html = render(waiting);

        expect(html).toContain('Sign in again to ask once more');
        expect(html).toContain('You can sign in and work in ORE as soon as somebody decides');
    });

    it('says the wait has no end when the request does not lapse', () => {
        const html = render({ ...waiting, expiresAt: '' });

        expect(html).toContain('It waits for a decision and does not lapse.');
        expect(html).not.toContain('<time dateTime=""');
    });

    it('says the dates are missing when the read failed', () => {
        const html = render(undefined, true);

        expect(html).toContain('We could not read your request just now');
    });

    it('sends a person whose account was decided to sign in again', () => {
        const html = render({ ...waiting, accountStatus: 'active', state: 'approved' });

        expect(html).toContain('Your account was decided');
        expect(html).toContain('Sign in again');
        expect(html).not.toContain('We asked on');
    });
});
