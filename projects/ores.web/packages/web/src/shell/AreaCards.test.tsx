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
import { TranslationProvider } from '../i18n/Provider.js';
import { textOf } from '../textOf.js';
import { AreaCards } from './AreaCards.js';
import type { CardArea } from './cards.js';
import { WorkflowMenu } from './WorkflowMenu.js';

/**
 * Which cards a person is offered, by the permissions they hold. These tests
 * read the names and the addresses a person would click, and nothing about how
 * the cards are laid out.
 */

function render(
    permissionCodes: readonly string[],
    page: 'area' | 'menu',
    area: CardArea = 'refdata',
    on = 'parties',
): string {
    const client = new QueryClient();
    client.setQueryData(['my-access'], {
        roles: [
            {
                roleId: '77777777-7777-7777-7777-777777777777',
                name: 'Viewer',
                description: '',
                permissionCodes: [...permissionCodes],
                givenBy: 'system',
                givenAt: '2026-10-05T09:30:00Z',
                reasonCode: 'access.initial',
                commentary: '',
            },
        ],
    });
    return renderToStaticMarkup(
        <QueryClientProvider client={client}>
            <TranslationProvider>
                <MemoryRouter>
                    {page === 'area' ? <AreaCards area={area} /> : <WorkflowMenu on={on} />}
                </MemoryRouter>
            </TranslationProvider>
        </QueryClientProvider>,
    );
}

describe('the Reference data cards', () => {
    it('offer every screen, and the workflows that have no screen of their own', () => {
        const words = textOf(render(['refdata::parties:read'], 'area'));

        for (const name of [
            'Parties',
            'Currencies',
            'Currency pairs',
            'Desk groups',
            'Holiday calendars',
            'Classifications',
            'Conventions',
        ]) {
            expect(words, name).toContain(name);
        }
    });

    it('leave the party workflows to the Parties screen', () => {
        const words = textOf(render(['*'], 'area'));

        expect(words).not.toContain('Onboard a party');
        expect(words).not.toContain('Onboard a counterparty');
    });

    it('leave Shape the book structure to the Books screen', () => {
        expect(textOf(render(['*'], 'area'))).not.toContain('Shape the book structure');

        const menu = render(['*'], 'menu', 'refdata', 'books');
        expect(textOf(menu)).toContain('Shape the book structure');
        expect(menu).toContain('href="/refdata/books/structure"');
    });

    it('offer the books and the portfolios only to a person who may read them', () => {
        const words = textOf(render(['refdata::parties:read'], 'area'));
        expect(words).not.toContain('Portfolio tree');

        const html = render(['refdata::books:read', 'refdata::portfolios:read'], 'area');
        expect(html).toContain('href="/refdata/books"');
        expect(html).toContain('href="/refdata/portfolios"');
        expect(html).toContain('href="/refdata/portfolio-tree"');
    });

    it('leave Define instrument conventions to the Conventions screen', () => {
        const words = textOf(render(['*'], 'area'));

        expect(words).not.toContain('Define instrument conventions');
    });

    it('lead to the screens by their addresses under Reference data', () => {
        const html = render(['refdata::parties:read'], 'area');

        expect(html).toContain('href="/refdata/parties"');
        expect(html).toContain('href="/refdata/currencies"');
    });
});

describe('the Market data cards', () => {
    const GROUPS = [
        'Overview',
        'What we build',
        'What arrives',
        'How we build',
        'Where it comes from',
    ];

    it('are drawn in five named groups, in the order of the map', () => {
        const html = render(['*'], 'area', 'marketdata');
        const headings = [...html.matchAll(/<h2[^>]*>(.*?)<\/h2>/g)].map((match) =>
            textOf(match[1] ?? ''),
        );

        expect(headings).toEqual(GROUPS);
    });

    it('put each card under the group the map gives it', () => {
        const html = render(['*'], 'area', 'marketdata');
        const sections = html.split('<section>').slice(1).map(textOf);

        expect(sections[0]).toContain('Market data readiness');
        expect(sections[1]).toContain('Published curves');
        expect(sections[1]).toContain('FX forward ladder');
        expect(sections[2]).toContain('Quotes');
        expect(sections[3]).toContain('Curve blueprints');
        expect(sections[4]).toContain('Subscriptions');
        expect(sections[4]).toContain('Connectivity');
    });

    it('draw no group for a person who holds none of its cards', () => {
        const words = textOf(render(['marketdata::subscriptions:read'], 'area', 'marketdata'));

        expect(words).toContain('Where it comes from');
        expect(words).toContain('Subscriptions');
        expect(words).not.toContain('How we build');
    });
});

describe('the workflows on the Parties screen', () => {
    it('are offered to a person who may write parties and counterparties', () => {
        const html = render(['refdata::parties:write', 'refdata::counterparties:write'], 'menu');
        const words = textOf(html);

        expect(words).toContain('Onboard a party');
        expect(words).toContain('Onboard a counterparty');
        expect(words).not.toContain("Correct a party's details");
        expect(html).toContain('href="/refdata/parties/new"');
    });

    it('offer only the workflows the person may start', () => {
        const words = textOf(render(['refdata::counterparties:write'], 'menu'));

        expect(words).toContain('Onboard a counterparty');
        expect(words).not.toContain('Onboard a party');
    });

    it('are not drawn at all for a person who may start none', () => {
        expect(render(['refdata::parties:read'], 'menu')).toBe('');
    });
});
