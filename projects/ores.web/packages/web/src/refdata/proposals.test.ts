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

import { afterEach, describe, expect, it, vi } from 'vitest';
import { books } from '../api/books.js';
import { api } from '../api/client.js';
import { bookLineOf, portfolioLineOf, proposalStore, type ProposalOutcome } from './proposals.js';
import { refdataStore } from './store.js';

/**
 * What a write to a book or a portfolio becomes: a request when the policy
 * names a part, a direct write when it names none, and an error the dialog
 * shows when the server refuses the line.
 */

const BOOK = {
    id: 'b-1',
    party_id: 'p-1',
    name: 'Cable Options',
    description: '',
    parent_portfolio_id: 'pf-1',
    owner_unit_id: '',
    functional_currency: 'GBP',
    gl_account_ref: 'GL-1',
    cost_center: 'CC-1',
    book_status: 'Active',
    regulatory_book_type: 'Trading',
    book_purpose_type: 'Trading',
    ledger_feed_type: 'Automatic',
    is_sweepable: false,
    restricts_product_types: true,
    rates_centre_code: 'GBLO',
    sandbox_id: null,
};

const INTENT = { reasonCode: 'common.rectification', commentary: '' };

function answer(over: Partial<Awaited<ReturnType<typeof api.raiseBookChanges>>>) {
    return {
        lines: [],
        partCodes: [],
        requestId: null,
        refusalCode: '',
        refusalMessage: '',
        ...over,
    };
}

function store(): {
    readonly outcomes: (ProposalOutcome | null)[];
    readonly it: ReturnType<typeof proposalStore>;
} {
    const outcomes: (ProposalOutcome | null)[] = [];
    const t = (key: string, values?: Readonly<Record<string, string>>): string =>
        `${key} ${values?.['name'] ?? ''}`.trim();
    return { outcomes, it: proposalStore(t, (outcome) => outcomes.push(outcome)) };
}

afterEach(() => {
    vi.restoreAllMocks();
});

describe('a line of a request', () => {
    it('carries the columns of the book and the version read, and names no unit as null', () => {
        const line = bookLineOf('put', BOOK, 5);

        expect(line).toMatchObject({
            operation: 'put',
            entityId: 'b-1',
            baseVersion: 5,
            parentPortfolioId: 'pf-1',
            ownerUnitId: null,
            restrictsProductTypes: true,
            sandboxId: null,
        });
    });

    it('states a new record as base version zero', () => {
        expect(bookLineOf('put', BOOK, null).baseVersion).toBe(0);
        expect(portfolioLineOf('put', { id: 'pf-9', name: 'New' }, null).baseVersion).toBe(0);
    });

    it('names no parent of a portfolio as null', () => {
        const line = portfolioLineOf(
            'put',
            { id: 'pf-9', name: 'Root', parent_portfolio_id: '' },
            2,
        );

        expect(line.parentPortfolioId).toBeNull();
    });
});

describe('a write to a book', () => {
    it('raises one request with one line and tells the screen of it', async () => {
        const raise = vi
            .spyOn(api, 'raiseBookChanges')
            .mockResolvedValue(answer({ requestId: 'r-1', partCodes: ['operations'] }));
        const direct = vi.spyOn(books, 'writeBook');
        const { it: proposals, outcomes } = store();

        await proposals.save('books', { write: BOOK, version: 5, ...INTENT });

        expect(raise.mock.calls[0]?.[0].lines).toHaveLength(1);
        expect(raise.mock.calls[0]?.[0].reason).toBe(
            'refdata.proposals.reason.change.book Cable Options',
        );
        expect(direct).not.toHaveBeenCalled();
        expect(outcomes).toEqual([null, { kind: 'raised', requestId: 'r-1' }]);
    });

    it('gives the commentary as the reason when the person wrote one', async () => {
        const raise = vi
            .spyOn(api, 'raiseBookChanges')
            .mockResolvedValue(answer({ requestId: 'r-1', partCodes: ['operations'] }));
        const { it: proposals } = store();

        await proposals.save('books', {
            write: BOOK,
            version: 5,
            reasonCode: 'common.rectification',
            commentary: '  The desk closed  ',
        });

        expect(raise.mock.calls[0]?.[0].reason).toBe('The desk closed');
    });

    it('refuses a reason longer than a request takes, and raises nothing', async () => {
        const raise = vi.spyOn(api, 'raiseBookChanges');
        const { it: proposals } = store();

        await expect(
            proposals.save('books', {
                write: BOOK,
                version: 5,
                reasonCode: 'common.rectification',
                commentary: 'x'.repeat(501),
            }),
        ).rejects.toThrow('refdata.proposals.reasonTooLong');
        expect(raise).not.toHaveBeenCalled();
    });

    it('takes back what the screen said of the last change when a new one starts', async () => {
        vi.spyOn(api, 'raiseBookChanges')
            .mockResolvedValueOnce(answer({ requestId: 'r-1', partCodes: ['operations'] }))
            .mockRejectedValueOnce(new Error('The server is away.'));
        const { it: proposals, outcomes } = store();

        await proposals.save('books', { write: BOOK, version: 5, ...INTENT });
        await expect(
            proposals.save('books', { write: BOOK, version: 5, ...INTENT }),
        ).rejects.toThrow('The server is away.');

        expect(outcomes.at(-1)).toBeNull();
    });

    it('proposes a revert as it proposes an edit: the older values against the version read', async () => {
        const raise = vi
            .spyOn(api, 'raiseBookChanges')
            .mockResolvedValue(answer({ requestId: 'r-3', partCodes: ['operations'] }));
        const { it: proposals } = store();

        await proposals.save('books', {
            write: { ...BOOK, book_status: 'Frozen' },
            version: 9,
            reasonCode: 'common.rectification',
            commentary: 'Reverted to version 3',
        });

        expect(raise.mock.calls[0]?.[0]).toMatchObject({
            reason: 'Reverted to version 3',
            lines: [{ operation: 'put', baseVersion: 9, bookStatus: 'Frozen' }],
        });
    });

    it('is written at once when the policy names no part for it', async () => {
        vi.spyOn(api, 'raiseBookChanges').mockResolvedValue(
            answer({ refusalMessage: 'These changes need no request. Write them directly.' }),
        );
        const direct = vi.spyOn(books, 'writeBook').mockResolvedValue({
            success: true,
            code: '',
            message: '',
            fields: [],
            row: undefined,
        });
        const { it: proposals, outcomes } = store();

        await proposals.save('books', { write: BOOK, version: 5, ...INTENT });

        expect(direct).toHaveBeenCalledOnce();
        expect(direct.mock.calls[0]?.[1]).toBe(5);
        // The direct write carries every column of the line, so none is dropped.
        const columns = Object.keys(bookLineOf('put', BOOK, 5)).filter(
            (key) => key !== 'operation' && key !== 'baseVersion',
        );
        expect(Object.keys(direct.mock.calls[0]?.[0] ?? {})).toHaveLength(columns.length);
        expect(direct.mock.calls[0]?.[0]).toMatchObject({
            id: 'b-1',
            restricts_product_types: true,
        });
        expect(outcomes).toEqual([null, { kind: 'written' }]);
    });

    it('fails with the reason of the line the server refused, and writes nothing', async () => {
        vi.spyOn(api, 'raiseBookChanges').mockResolvedValue(
            answer({
                lines: [
                    {
                        lineNo: 1,
                        operation: 'put',
                        subjectId: 'b-1',
                        refusal: 'The portfolio is not there.',
                        columns: [],
                        partCodes: [],
                    },
                ],
                refusalMessage: 'A change was refused. Nothing was raised.',
            }),
        );
        const direct = vi.spyOn(books, 'writeBook');
        const { it: proposals, outcomes } = store();

        await expect(
            proposals.save('books', { write: BOOK, version: 5, ...INTENT }),
        ).rejects.toThrow('The portfolio is not there.');
        expect(direct).not.toHaveBeenCalled();
        expect(outcomes).toEqual([null]);
    });
});

describe('a removal of a portfolio', () => {
    it('reads the row and raises a delete line against the version read', async () => {
        vi.spyOn(refdataStore, 'record').mockResolvedValue({
            id: 'pf-1',
            name: 'Rates',
            version: 7,
        } as never);
        const raise = vi
            .spyOn(api, 'raisePortfolioChanges')
            .mockResolvedValue(answer({ requestId: 'r-2', partCodes: ['operations'] }));
        const { it: proposals, outcomes } = store();

        await proposals.remove('portfolios', { key: { id: 'pf-1' }, version: 7, ...INTENT });

        expect(raise.mock.calls[0]?.[0].lines[0]).toMatchObject({
            operation: 'delete',
            entityId: 'pf-1',
            baseVersion: 7,
        });
        expect(raise.mock.calls[0]?.[0].reason).toBe(
            'refdata.proposals.reason.remove.portfolio Rates',
        );
        expect(outcomes).toEqual([null, { kind: 'raised', requestId: 'r-2' }]);
    });

    it('is never written direct, even when the server names no part', async () => {
        vi.spyOn(refdataStore, 'record').mockResolvedValue({
            id: 'pf-1',
            name: 'Rates',
            version: 7,
        } as never);
        vi.spyOn(api, 'raisePortfolioChanges').mockResolvedValue(answer({}));
        const direct = vi.spyOn(books, 'writePortfolio');
        const { it: proposals } = store();

        await expect(
            proposals.remove('portfolios', { key: { id: 'pf-1' }, version: 7, ...INTENT }),
        ).rejects.toThrow();
        expect(direct).not.toHaveBeenCalled();
    });
});

describe('a write to another kind', () => {
    it('goes to the refdata store unchanged', async () => {
        const save = vi.spyOn(refdataStore, 'save').mockResolvedValue();
        const raise = vi.spyOn(api, 'raiseBookChanges');
        const { it: proposals } = store();

        await proposals.save('book-product-types', {
            write: { book_id: 'b-1' },
            version: null,
            ...INTENT,
        });

        expect(save).toHaveBeenCalledOnce();
        expect(raise).not.toHaveBeenCalled();
    });
});
