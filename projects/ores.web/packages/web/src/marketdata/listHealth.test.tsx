/* -*- mode: typescript; tab-width: 4; indent-tabs-mode: nil -*-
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
 * FOR A PARTICULAR PURPOSE. See the GNU General Public License for more details.
 *
 * You should have received a copy of the GNU General Public License along with
 * this program; if not, write to the Free Software Foundation, Inc., 51 Franklin
 * Street, Fifth Floor, Boston, MA 02110-1301, USA.
 *
 */

import { afterEach, describe, expect, it, vi } from 'vitest';
import { QueryClient, QueryClientProvider } from '@tanstack/react-query';
import { renderToStaticMarkup } from 'react-dom/server';
import { MemoryRouter } from 'react-router';
import type { ReactNode } from 'react';
import {
    api,
    type ProducedHealth,
    type ProducedObject,
    type ProducedObjects,
} from '../api/client.js';
import { TranslationProvider } from '../i18n/Provider.js';
import { FIRST_PAGE, type ListPage, type PageRequest } from '../refdata/RecordList.js';
import { HealthMark, HealthStrip, NamedObjectHealth, readWithHealth } from './listHealth.js';

interface Row {
    readonly publish_id: string;
}

function object(publishId: string, health: ProducedHealth, own = health): ProducedObject {
    return {
        kind: 'curve',
        assetClass: 'rates',
        name: publishId,
        subjectId: `subject-${publishId}`,
        publishId,
        partyId: 'party',
        party: 'Acme Corporation Plc',
        asOf: '2026-12-07 00:00:00Z',
        builtAt: '2026-12-07 09:00:00Z',
        health,
        ownHealth: own,
        measures: [],
        inputs: [],
        inherited: [],
    };
}

function answer(objects: readonly ProducedObject[]): ProducedObjects {
    return {
        objects,
        total: objects.length,
        healthCounts: [
            { assetClass: 'rates', kind: 'curve', health: 'green', count: 140 },
            { assetClass: 'rates', kind: 'curve', health: 'amber', count: 12 },
        ],
        measureCounts: [],
    };
}

function pageOf(health: string): PageRequest {
    return { ...FIRST_PAGE, filters: health === '' ? {} : { health } };
}

function html(node: ReactNode, address = '/market-data/published-curves'): string {
    return renderToStaticMarkup(
        <TranslationProvider>
            <MemoryRouter initialEntries={[address]}>{node}</MemoryRouter>
        </TranslationProvider>,
    );
}

const rows: ListPage<Row> = { rows: [{ publish_id: 'a' }, { publish_id: 'b' }], total: 2 };

afterEach(() => {
    vi.restoreAllMocks();
});

/** A translator that states the key and its values, so a test reads what a note was given. */
const t = (key: string, values?: Readonly<Record<string, string | number>>): string =>
    values === undefined ? key : `${key} ${JSON.stringify(values)}`;

describe('readWithHealth', () => {
    it('gives each row its health and draws the counts of the kind above the list', async () => {
        vi.spyOn(api, 'producedObjects').mockResolvedValue(answer([object('a', 'amber')]));
        const read = vi.fn().mockResolvedValue(rows);

        const page = await readWithHealth<Row>('curve', pageOf(''), '', t, read);

        expect(read).toHaveBeenCalledWith(undefined);
        expect(page.rows[0]?.produced?.health).toBe('amber');
        expect(page.rows[1]?.produced).toBeUndefined();
        const strip = html(page.summary);
        expect(strip).toContain('140 green');
        expect(strip).toContain('12 amber');
    });

    it('asks the list for the sets of the health the filter names', async () => {
        const produced = vi
            .spyOn(api, 'producedObjects')
            .mockResolvedValueOnce(answer([]))
            .mockResolvedValueOnce(answer([object('b', 'amber')]));
        const read = vi.fn().mockResolvedValue({ rows: [{ publish_id: 'b' }], total: 1 });

        const page = await readWithHealth<Row>('curve', pageOf('amber'), 'party', t, read);

        expect(produced).toHaveBeenLastCalledWith({
            kind: 'curve',
            partyId: 'party',
            health: 'amber',
            limit: 500,
        });
        expect(read).toHaveBeenCalledWith(['b']);
        expect(page.total).toBe(1);
        expect(page.rows[0]?.produced?.health).toBe('amber');
    });

    it('says so when more objects have the health than one read answers', async () => {
        vi.spyOn(api, 'producedObjects')
            .mockResolvedValueOnce(answer([]))
            .mockResolvedValueOnce({ ...answer([object('b', 'amber')]), total: 620 });
        const read = vi.fn().mockResolvedValue({
            rows: [{ publish_id: 'b' }],
            total: 1,
            notes: [{ tone: 'info', text: 'read only' }],
        });

        const page = await readWithHealth<Row>('curve', pageOf('amber'), '', t, read);

        expect(page.notes).toEqual([
            { tone: 'info', text: 'read only' },
            { tone: 'warn', text: 'marketdata.health.cut {"shown":1,"total":620}' },
        ]);
    });

    it('adds no note when the read answers every object of the health', async () => {
        vi.spyOn(api, 'producedObjects')
            .mockResolvedValueOnce(answer([]))
            .mockResolvedValueOnce(answer([object('b', 'amber')]));
        const read = vi.fn().mockResolvedValue({ rows: [{ publish_id: 'b' }], total: 1 });

        const page = await readWithHealth<Row>('curve', pageOf('amber'), '', t, read);

        expect(page.notes).toBeUndefined();
    });

    it('answers no row, and does not ask the list, when no object has the health', async () => {
        vi.spyOn(api, 'producedObjects').mockResolvedValue(answer([]));
        const read = vi.fn();

        const page = await readWithHealth<Row>('curve', pageOf('red'), '', t, read);

        expect(read).not.toHaveBeenCalled();
        expect(page.rows).toEqual([]);
        expect(page.total).toBe(0);
        expect(html(page.summary)).toContain('140 green');
    });

    it('still reads the list when the health cannot be read, with no strip', async () => {
        vi.spyOn(api, 'producedObjects').mockRejectedValue(new Error('forbidden'));
        const read = vi.fn().mockResolvedValue(rows);

        const page = await readWithHealth<Row>('curve', pageOf(''), '', t, read);

        expect(page.rows).toEqual(rows.rows);
        expect(page.summary).toBeUndefined();
    });

    it('fails the page when a health is stated and the health cannot be read', async () => {
        vi.spyOn(api, 'producedObjects').mockRejectedValue(new Error('forbidden'));

        await expect(readWithHealth<Row>('curve', pageOf('red'), '', t, vi.fn())).rejects.toThrow(
            'forbidden',
        );
    });
});

describe('HealthStrip', () => {
    const counts = { green: 140, amber: 12, red: 0, none: 0 };

    it('links each count to the list with the health set, and keeps the other filters', () => {
        const strip = html(
            <HealthStrip counts={counts} selected="" />,
            '/market-data/published-curves?f.party=p1&from=50',
        );

        expect(strip).toContain(
            'href="/market-data/published-curves?f.party=p1&amp;f.health=amber"',
        );
        expect(strip).not.toContain('from=50');
        expect(strip).not.toContain('0 red');
    });

    it('clears the filter from the count of the health shown', () => {
        const strip = html(
            <HealthStrip counts={counts} selected="amber" />,
            '/market-data/published-curves?f.health=amber',
        );

        expect(strip).toContain('aria-current="true"');
        expect(strip).toContain('href="/market-data/published-curves" ');
    });
});

describe('HealthMark', () => {
    it('says when the health of a line is inherited, and draws a dash for no object', () => {
        expect(html(<HealthMark object={object('a', 'amber', 'green')} />)).toContain('inherited');
        expect(html(<HealthMark object={object('a', 'green')} />)).not.toContain('inherited');
        expect(html(<HealthMark object={undefined} />)).toContain('—');
    });
});

describe('NamedObjectHealth', () => {
    function render(objects: readonly ProducedObject[] | Error): string {
        const client = new QueryClient({
            defaultOptions: { queries: { retry: false, retryOnMount: false } },
        });
        const key = ['produced-objects', 'named', 'fx_forward', 'EUR/TRY'];
        if (objects instanceof Error) {
            client
                .getQueryCache()
                .build(client, { queryKey: key })
                .setState({ status: 'error', error: objects, fetchStatus: 'idle' });
        } else {
            client.setQueryData(key, answer(objects));
        }
        return html(
            <QueryClientProvider client={client}>
                <NamedObjectHealth kind="fx_forward" name="EUR/TRY" publishId="mine" />
            </QueryClientProvider>,
        );
    }

    const ladder: ProducedObject = {
        ...object('mine', 'amber', 'none'),
        inherited: [
            {
                source: {
                    kind: 'curve',
                    subjectId: 's',
                    partyId: 'party',
                    name: 'TRY-TLREF',
                    inUse: true,
                },
                measure: 'forward_jump_worst',
                grade: 'amber',
                chain: [],
            },
        ],
    };

    it('states the health of the set drawn and the object the fault comes from', () => {
        const line = render([ladder]);

        expect(line).toContain('Amber');
        expect(line).toContain('from TRY-TLREF');
    });

    it('states the set drawn and not the set of another party', () => {
        const line = render([object('another', 'red'), ladder]);

        expect(line).toContain('Amber');
        expect(line).not.toContain('Red');
    });

    it('draws nothing when the set is not in use or the read fails', () => {
        expect(render([object('another', 'red')])).toBe('');
        expect(render(new Error('forbidden'))).toBe('');
    });
});
