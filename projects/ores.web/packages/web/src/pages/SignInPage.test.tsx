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

import { describe, expect, it } from 'vitest';
import { QueryClient, QueryClientProvider } from '@tanstack/react-query';
import { renderToStaticMarkup } from 'react-dom/server';
import { MemoryRouter } from 'react-router';
import { ApiFailure } from '../api/transport.js';
import type { page } from '../api/servers.js';
import { TranslationProvider } from '../i18n/Provider.js';
import { ServerSwitch } from '../shell/ServerSwitch.js';
import { SIGN_IN_PROVIDERS_QUERY_KEY, SignInPage, partyChoiceRefused } from './SignInPage.js';

const failure = (code: 'session-expired' | 'forbidden', message: string): ApiFailure =>
    new ApiFailure(code === 'session-expired' ? 401 : 403, { code, message } as never);

const PORTS = { cpp: '20401', bff: '20402' } as const;

function at(port: string, path = '/signin'): page {
    return { protocol: 'http:', hostname: 'localhost', port, pathname: path, search: '', hash: '' };
}

function render(node: React.ReactNode, client = new QueryClient(), entry = '/'): string {
    return renderToStaticMarkup(
        <QueryClientProvider client={client}>
            <TranslationProvider>
                <MemoryRouter initialEntries={[entry]}>{node}</MemoryRouter>
            </TranslationProvider>
        </QueryClientProvider>,
    );
}

describe('a refused choice of party', () => {
    it('begins the sign-in again and says it timed out, when the session ended', () => {
        const refused = partyChoiceRefused(
            failure('session-expired', 'Your session has ended. Sign in again.'),
            'Your sign-in timed out.',
        );

        expect(refused).toEqual({ beginAgain: true, message: 'Your sign-in timed out.' });
    });

    it('keeps the choice open and says what came back, for any other refusal', () => {
        const refused = partyChoiceRefused(failure('forbidden', 'Not allowed.'), 'timed out');

        expect(refused).toEqual({ beginAgain: false, message: 'Not allowed.' });
    });

    it('says an error that is not an API failure as it is', () => {
        expect(partyChoiceRefused(new Error('Network down'), 'timed out')).toEqual({
            beginAgain: false,
            message: 'Network down',
        });
    });
});

describe('the way to the other server, on the sign-in screen', () => {
    it('presses the server that served the page, and links to the other one', () => {
        const html = render(<ServerSwitch at={at('20402')} ports={PORTS} />);

        expect(html).toContain('aria-current="true"');
        expect(html).toContain('data-server="bff"');
        expect(html).toContain('href="http://localhost:20401/signin"');
        expect(html).toContain('data-server="cpp"');
    });

    it('goes back to the BFF from the C++ server, on the same screen', () => {
        const html = render(<ServerSwitch at={at('20401', '/market-data/quotes')} ports={PORTS} />);

        expect(html).toContain('href="http://localhost:20402/market-data/quotes"');
        expect(html).toContain('C++ server');
    });

    it('says nothing on a page that neither server serves', () => {
        expect(render(<ServerSwitch at={at('5173')} ports={PORTS} />)).toBe('');
    });
});

/** The sign-in screen, as it reads the providers the deployment enables. */
function signIn(seed?: (client: QueryClient) => void, entry = '/'): string {
    const client = new QueryClient({
        defaultOptions: { queries: { retry: false, retryOnMount: false } },
    });
    seed?.(client);
    return render(
        <SignInPage
            onSignIn={async () => ({ outcome: 'active', passwordResetRequired: false })}
            onChooseParty={async () => undefined}
        />,
        client,
        entry,
    );
}

/** A provider the deployment enables, as the gateway states it. */
const GOOGLE = { code: 'google', display_name: 'Google' };

function providersUnreadable(client: QueryClient): void {
    client
        .getQueryCache()
        .build(client, { queryKey: SIGN_IN_PROVIDERS_QUERY_KEY })
        .setState({
            status: 'error',
            error: new Error('The providers could not be read.'),
            fetchStatus: 'idle',
        });
}

describe('the doors the deployment offers beside the password', () => {
    it('links each provider to the route that starts it', () => {
        const html = signIn((client) => {
            client.setQueryData(SIGN_IN_PROVIDERS_QUERY_KEY, [GOOGLE]);
        });

        expect(html).toContain('href="/api/auth/google/start"');
        expect(html).toContain('Google');
    });

    it('draws no provider control when the deployment enables none', () => {
        const html = signIn((client) => {
            client.setQueryData(SIGN_IN_PROVIDERS_QUERY_KEY, []);
        });

        expect(html).not.toContain('/api/auth/');
    });

    it('keeps the password form when the list cannot be read', () => {
        const html = signIn(providersUnreadable);

        expect(html).toContain('type="password"');
        expect(html).not.toContain('/api/auth/');
    });
});

describe('the way back from a provider', () => {
    it('keeps the form for every code a door can return', () => {
        /*
         * A person whose account waits is not sent here: their sign-in
         * succeeds and the shell states the wait on a screen of its own, so no
         * arrival code means "you are waiting". Every code is a door that did
         * not finish, and the form is where a second try begins.
         */
        const html = signIn(undefined, '/login?auth=account_pending');

        expect(html).toContain('That sign-in did not finish. Try again, or ask an administrator.');
        expect(html).toContain('type="password"');
    });

    it('keeps the form and says so, for a door that did not answer', () => {
        const html = signIn(undefined, '/login?auth=token-refused');

        expect(html).toContain('That sign-in did not finish. Try again, or ask an administrator.');
        expect(html).toContain('type="password"');
    });

    it('says nothing when the person arrived without a door', () => {
        const html = signIn();

        expect(html).not.toContain('That sign-in did not finish');
        expect(html).not.toContain('Account waiting for approval');
    });
});
