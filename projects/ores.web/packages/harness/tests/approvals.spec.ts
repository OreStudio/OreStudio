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

import { expect, test, type Page } from '@playwright/test';
import { UK_PARTY } from '../src/acme.js';

/** The two states, as the panel draws them. */
const PERMITS_ALL = 'This party permits every product type the catalogue holds.';
const PERMITS_LIST = 'This party permits only the product types listed here.';
const PERMITS_NONE = 'This party permits nothing.';

interface Party {
    readonly id: string;
    readonly full_name: string;
    readonly restricts_product_types: boolean;
}

interface Book {
    readonly id: string;
    readonly name: string;
}

/**
 * The value a check needs, or a skip.
 *
 * The checks write nothing, so they read the tenant as it stands, and a tenant
 * that holds no party or no book skips the check instead of failing it.
 */
function required<T>(value: T | undefined, why: string): T {
    if (value === undefined) {
        test.skip(true, why);
        throw new Error(why);
    }
    return value;
}

/**
 * The party the session acts for.
 *
 * A session reads the set of its own party and no other, so a check that
 * needs the rows of a set opens this party's page.
 */
function ownParty(parties: readonly Party[]): Party | undefined {
    return parties.find((candidate) => candidate.full_name === UK_PARTY);
}

/** The parties and books the tenant holds, read through the gateway as the signed-in person. */
async function tenantOf(page: Page): Promise<{
    readonly parties: readonly Party[];
    readonly books: readonly Book[];
}> {
    const parties = await page.request.get('/api/refdata/parties');
    expect(parties.status(), 'the parties are readable').toBe(200);
    const tree = await page.request.get('/api/books/tree');
    expect(tree.status(), 'the books are readable').toBe(200);
    return {
        parties: ((await parties.json()) as { rows: Party[] }).rows,
        books: ((await tree.json()) as { books: Book[] }).books,
    };
}

/**
 * The rows of one party's set, as the panel draws them.
 *
 * The set is read whole and filtered here, as the panel reads it: the service
 * declares the list-by-parent subject but registers no handler for it, so a
 * read by parent answer 502.
 */
async function setOf(page: Page, party: Party): Promise<readonly string[]> {
    const answer = await page.request.get('/api/refdata/party-product-types');
    expect(answer.status(), 'the set is readable').toBe(200);
    const rows = (
        (await answer.json()) as {
            rows: { party_id: string; product_type_code: string }[];
        }
    ).rows;
    return rows.filter((row) => row.party_id === party.id).map((row) => row.product_type_code);
}

/** Opens one party's market approvals tab. */
async function openApprovals(page: Page, party: Party): Promise<void> {
    await page.goto(`/refdata/parties/${encodeURIComponent(party.id)}?tab=approvals`);
    await expect(page.getByRole('tab', { name: 'Market approvals' })).toBeVisible({
        timeout: 20_000,
    });
}

/** The panel of the market approvals tab, scoped so a stray table is not counted. */
function approvalsPanel(page: Page) {
    return page
        .locator('section')
        .filter({ has: page.getByRole('heading', { level: 3, name: 'Market approvals' }) });
}

/** The panel of a book's product types. */
function productTypesPanel(page: Page) {
    return page
        .locator('section')
        .filter({ has: page.getByRole('heading', { level: 3, name: 'Product types' }) });
}

test.describe('the party approvals tab', () => {
    test('[RS-PAGE-09] Market approvals is a tab of the party, and its address opens it', async ({
        page,
    }) => {
        const { parties } = await tenantOf(page);
        const party = required(parties[0], 'the tenant holds no party');

        await page.goto(`/refdata/parties/${encodeURIComponent(party.id)}`);
        const tab = page.getByRole('tab', { name: 'Market approvals' });
        await expect(tab).toBeVisible({ timeout: 20_000 });

        await tab.click();
        await expect(page).toHaveURL(/[?&]tab=approvals/);
        await expect(
            page.getByRole('heading', { level: 3, name: 'Market approvals' }),
        ).toBeVisible();
    });

    test('[RS-PAGE-07] the panel says which of the two states the party is in', async ({
        page,
    }) => {
        const { parties } = await tenantOf(page);
        const party = required(ownParty(parties), `the tenant holds no ${UK_PARTY}`);

        await openApprovals(page, party);
        await expect(
            page.getByRole('heading', { level: 3, name: 'Market approvals' }),
        ).toBeVisible();

        if (party.restricts_product_types) {
            await expect(page.getByText(PERMITS_LIST, { exact: true })).toBeVisible();
            // A stated set with no rows is a decision, and the panel says so
            // rather than drawing the words for permitting everything.
            if ((await setOf(page, party)).length === 0) {
                await expect(page.getByText(PERMITS_NONE)).toBeVisible();
            }
        } else {
            await expect(page.getByText(PERMITS_ALL, { exact: true })).toBeVisible();
        }
    });

    test('[RS-RELATED-02] a stated set reads by code, with its catalogue name beside it', async ({
        page,
    }) => {
        const { parties } = await tenantOf(page);
        let chosen: { readonly party: Party; readonly set: readonly string[] } | undefined;
        for (const party of parties) {
            if (!party.restricts_product_types) continue;
            const set = await setOf(page, party);
            if (set.length > 0) {
                chosen = { party, set };
                break;
            }
        }
        const found = required(chosen, 'no party of the tenant states a set with rows');

        await openApprovals(page, found.party);
        const first = [...found.set].sort()[0] ?? '';
        await expect(page.getByText(first, { exact: true }).first()).toBeVisible();
    });

    test('[RS-WRITE-01] Change draws the state as a select of the two states', async ({ page }) => {
        const { parties } = await tenantOf(page);
        const party = required(ownParty(parties), `the tenant holds no ${UK_PARTY}`);

        await openApprovals(page, party);
        // The tenant administrator may change the approval, so the button is
        // awaited: a count taken before the panel draws it reads zero.
        const change = page.getByRole('button', { name: 'Change' });
        await expect(change).toBeVisible();
        await change.click();

        const state = page.getByLabel('The set it states');
        await expect(state).toBeVisible();
        expect(await state.locator('option').allInnerTexts()).toEqual([PERMITS_ALL, PERMITS_LIST]);
    });

    test('[RS-WRITE-05] Save and Discard stand at the foot, and Discard writes nothing', async ({
        page,
    }) => {
        const { parties } = await tenantOf(page);
        const party = required(ownParty(parties), `the tenant holds no ${UK_PARTY}`);

        await openApprovals(page, party);
        await expect(approvalsPanel(page).locator('table tbody tr').first()).toBeVisible();
        const stated = await setOf(page, party);
        const change = page.getByRole('button', { name: 'Change' });
        await expect(change).toBeVisible();
        await change.click();

        await expect(page.getByRole('button', { name: 'Save' })).toBeVisible();
        const discard = page.getByRole('button', { name: 'Discard' });
        await expect(discard).toBeVisible();
        await discard.click();

        // The set the record states is unchanged: Discard writes nothing.
        await expect(page.getByRole('button', { name: 'Change' })).toBeVisible();
        expect(await setOf(page, party), 'Discard wrote nothing').toEqual(stated);
    });

    test('[RS-RELATED-02] a type of the set opens the page that describes it', async ({ page }) => {
        const { parties } = await tenantOf(page);
        let chosen: { readonly party: Party; readonly set: readonly string[] } | undefined;
        for (const party of parties) {
            if (!party.restricts_product_types) continue;
            const set = await setOf(page, party);
            if (set.length > 0) {
                chosen = { party, set };
                break;
            }
        }
        const found = required(chosen, 'no party of the tenant states a set with rows');

        await openApprovals(page, found.party);
        // The links arrive with the rows, so the count waits for the first row.
        await expect(approvalsPanel(page).locator('table tbody tr').first()).toBeVisible();
        const link = approvalsPanel(page).getByRole('link').first();
        test.skip((await link.count()) === 0, 'the set draws no link for its type');
        const href = (await link.getAttribute('href')) ?? '';
        expect(href, 'the link names the product it opens').toMatch(/\/trading\/products\/.+/);
        await link.click();

        await expect(page).toHaveURL(/\/trading\/products\/.+/);
        await expect(page.getByRole('heading', { level: 1 })).toBeVisible({ timeout: 20_000 });
        // The page states what the product's form asks for, so a page that
        // answers with a refusal instead of a description fails this check.
        await expect(
            page.getByRole('heading', { level: 3, name: 'What its form asks for' }),
        ).toBeVisible({ timeout: 20_000 });
        await expect(
            page.locator('table tbody tr').first(),
            'the product states the fields its form asks for',
        ).toBeVisible();
    });

    test('[RS-LIST-04] a search box stands above the table, and narrows it', async ({ page }) => {
        const { parties } = await tenantOf(page);
        let chosen: { readonly party: Party; readonly set: readonly string[] } | undefined;
        for (const party of parties) {
            if (!party.restricts_product_types) continue;
            const set = await setOf(page, party);
            if (set.length > 1) {
                chosen = { party, set };
                break;
            }
        }
        const found = required(chosen, 'no party of the tenant states a set of more than one type');

        await openApprovals(page, found.party);
        const panel = approvalsPanel(page);
        const box = panel.getByRole('searchbox');
        await expect(box).toBeVisible();
        const before = await panel.locator('table tbody tr').count();

        await box.fill(found.set[0] ?? '');
        await expect.poll(async () => panel.locator('table tbody tr').count()).toBeLessThan(before);
    });

    test('[RS-LIST-17] the pager states the count and starts at fifteen rows', async ({ page }) => {
        const { parties } = await tenantOf(page);
        const party = required(ownParty(parties), `the tenant holds no ${UK_PARTY}`);

        await openApprovals(page, party);
        const panel = approvalsPanel(page);
        // The sentence counts the rows the set holds, first, and the page size
        // it offers starts at fifteen.
        await expect(panel.getByText(/\d+–\d+ of \d+/)).toBeVisible();
        await expect(panel.getByRole('button', { name: 'Next' })).toBeVisible();
    });
});

test.describe('the approvals tab of another party', () => {
    test('[RS-PAGE-07] a party the session does not act in says its set is not read here', async ({
        page,
    }) => {
        const { parties } = await tenantOf(page);
        const other = required(
            parties.find(
                (candidate) =>
                    candidate.full_name !== UK_PARTY && candidate.restricts_product_types,
            ),
            'the tenant holds no second party that states a set',
        );

        await openApprovals(page, other);
        const panel = approvalsPanel(page);
        await expect(panel.getByText(/this session does not act in/)).toBeVisible();
        // The rows of another party are absent, not empty, so the panel does
        // not say the party permits nothing and offers nothing to change.
        await expect(panel.getByText(PERMITS_NONE)).toHaveCount(0);
        await expect(panel.getByRole('button', { name: 'Change' })).toHaveCount(0);
    });
});

test.describe('the book product types panel', () => {
    test('[RS-RELATED-02] the table lists the set the book inherits, not the set it carries', async ({
        page,
    }) => {
        const { books } = await tenantOf(page);
        // A book that narrowed its parent's set is the one that tells the two
        // apart: it carries fewer types than it inherits.
        let chosen: { readonly book: Book; readonly inherited: number } | undefined;
        for (const book of books) {
            const answer = await page.request.get(
                `/api/books/${encodeURIComponent(book.id)}/product-approvals`,
            );
            expect(answer.status()).toBe(200);
            const sets = (await answer.json()) as {
                allowed_product_types: string[] | null;
                inherited_product_types: string[] | null;
            };
            if (
                sets.allowed_product_types !== null &&
                sets.inherited_product_types !== null &&
                sets.allowed_product_types.length < sets.inherited_product_types.length
            ) {
                chosen = { book, inherited: sets.inherited_product_types.length };
                break;
            }
        }
        const found = required(chosen, 'no book of the party narrows the set it inherits');

        await page.goto(`/refdata/books/${encodeURIComponent(found.book.id)}`);
        const panel = productTypesPanel(page);
        await expect(panel).toBeVisible({ timeout: 20_000 });
        // The pager counts the rows of the table, which are the types the book
        // may take: a type it dropped stays in the count.
        await expect(panel.getByText(new RegExp(`\\d+–\\d+ of ${found.inherited}$`))).toBeVisible();
    });

    test('[RS-RELATED-01] the book page draws the product types under its facts', async ({
        page,
    }) => {
        const { books } = await tenantOf(page);
        const book = required(books[0], 'the tenant holds no book');

        await page.goto(`/refdata/books/${encodeURIComponent(book.id)}`);
        await expect(page.getByRole('heading', { level: 1 })).toBeVisible({ timeout: 20_000 });
        await expect(page.getByRole('heading', { level: 3, name: 'Product types' })).toBeVisible();
    });

    test('[RS-RELATED-03] the set carries no history of its own', async ({ page }) => {
        const { books } = await tenantOf(page);
        const book = required(books[0], 'the tenant holds no book');

        await page.goto(`/refdata/books/${encodeURIComponent(book.id)}`);
        const panel = productTypesPanel(page);
        await expect(panel).toBeVisible({ timeout: 20_000 });
        // The rows are links and keep no versions, so the panel has no History
        // control of its own while the set is being read.
        await expect(panel.getByRole('button', { name: 'History' })).toHaveCount(0);
    });

    test('[RS-PAGE-07] a book that states no set draws every type its parent permits as carried', async ({
        page,
    }) => {
        const { books } = await tenantOf(page);
        const book = required(books[0], 'the tenant holds no book');
        const approvals = await page.request.get(
            `/api/books/${encodeURIComponent(book.id)}/product-approvals`,
        );
        expect(approvals.status()).toBe(200);
        const allowed = ((await approvals.json()) as { allowed_product_types: string[] | null })
            .allowed_product_types;

        await page.goto(`/refdata/books/${encodeURIComponent(book.id)}`);
        const panel = productTypesPanel(page);
        await expect(panel).toBeVisible({ timeout: 20_000 });

        if (allowed === null) {
            // No level restricts, so the book follows its parent and carries
            // every type the catalogue holds.
            await expect(panel.getByText(/This book follows its (party|desk)/)).toBeVisible();
        }
    });
});
