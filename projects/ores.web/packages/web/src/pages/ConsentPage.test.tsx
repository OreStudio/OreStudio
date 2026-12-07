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
import { MemoryRouter } from 'react-router';
import { describe, expect, it } from 'vitest';
import { TranslationProvider } from '../i18n/Provider.js';
import { ConsentPage, ConsentRefused, consentRequestKey } from './ConsentPage.js';

function render(node: React.ReactNode, entry: string, client = new QueryClient()): string {
    return renderToStaticMarkup(
        <QueryClientProvider client={client}>
            <TranslationProvider>
                <MemoryRouter initialEntries={[entry]}>{node}</MemoryRouter>
            </TranslationProvider>
        </QueryClientProvider>,
    );
}

function holding(id: string): QueryClient {
    const client = new QueryClient({
        defaultOptions: { queries: { retry: false, retryOnMount: false, staleTime: Infinity } },
    });
    client.setQueryData(consentRequestKey(id), {
        clientName: 'Example Tool',
        clientUri: 'https://tool.example',
        clientId: 'https://tool.example/oauth/metadata.json',
        redirectHost: '127.0.0.1:3000',
        agentName: 'Example-Tool',
    });
    return client;
}

describe('the consent page', () => {
    it('states who asks, where the code goes and the agent the grant is made for', () => {
        const html = render(<ConsentPage />, '/consent?request=abc', holding('abc'));

        expect(html).toContain('Example Tool asks to act for you');
        expect(html).toContain('https://tool.example/oauth/metadata.json');
        expect(html).toContain('127.0.0.1:3000');
        expect(html).toContain('Example-Tool');
    });

    it('offers an approval under a role and a refusal', () => {
        const html = render(<ConsentPage />, '/consent?request=abc', holding('abc'));

        expect(html).toContain('value="AgentReader"');
        expect(html).toContain('Approve');
        expect(html).toContain('Refuse');
    });

    it('says the request is gone when the address names none', () => {
        const html = render(<ConsentPage />, '/consent');

        expect(html).toContain('decided already');
        expect(html).not.toContain('Approve');
    });

    it('states a refusal of the authorization endpoint in words', () => {
        const html = render(<ConsentRefused code="redirect-not-stated" />, '/consent');

        expect(html).toContain('does not state');
    });

    it('reads a refusal it does not know as a request it could not read', () => {
        const html = render(<ConsentRefused code="something-else" />, '/consent');

        expect(html).toContain('could not be read');
    });
});
