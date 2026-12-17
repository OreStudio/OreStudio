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

/**
 * The parts of the books and portfolios screens the shared list and record
 * specs do not reach: the three cards, the walk in the Books list's Workflows
 * menu, the status filter, the tabs of each page, and the portfolio tree.
 */

async function open(page: Page, address: string): Promise<void> {
    await page.goto(address);
    await expect(page, 'the saved session is still signed in').not.toHaveURL(/sign-in/);
    await expect(page.getByRole('heading', { level: 1 })).toBeVisible();
}

async function openFirstRow(page: Page, list: string): Promise<void> {
    await open(page, list);
    const rows = page.locator('table tbody tr');
    await expect(rows.first()).toBeVisible();
    await rows.first().getByRole('cell').first().click();
    await expect(page).toHaveURL(new RegExp(`${list}/[^/?]+`));
}

async function tabNames(page: Page): Promise<readonly string[]> {
    const tabs = page.getByRole('tablist').getByRole('tab');
    await expect(tabs.first()).toBeVisible();
    const names = await tabs.allInnerTexts();
    return names.map((name) => name.trim());
}

test.describe('the Reference data cards', () => {
    test('Books, Portfolios and Portfolio tree each have a card, and the walk has none', async ({
        page,
    }) => {
        await open(page, '/refdata');
        const main = page.getByRole('main');
        await expect(main.locator('a[href="/refdata/books"]')).toBeVisible();
        await expect(main.locator('a[href="/refdata/portfolios"]')).toBeVisible();
        await expect(main.locator('a[href="/refdata/portfolio-tree"]')).toBeVisible();
        await expect(main.locator('a[href="/refdata/books/structure"]')).toHaveCount(0);
    });
});

test.describe('the Books list', () => {
    test('the Workflows menu holds Shape the book structure', async ({ page }) => {
        await open(page, '/refdata/books');
        await page.getByRole('button', { name: /^Workflows/ }).click();
        await expect(page.locator('a[href="/refdata/books/structure"]')).toBeVisible();
    });

    test('the lead names the party the session acts in', async ({ page }) => {
        await open(page, '/refdata/books');
        await expect(page.getByText(/^The books of ACME Corporation UK plc\./)).toBeVisible();
    });

    test('the status filter keeps only the books of that status', async ({ page }) => {
        await open(page, '/refdata/books');
        const filter = page
            .getByRole('combobox')
            .filter({ has: page.locator('option', { hasText: 'All statuses' }) });
        await filter.selectOption({ label: 'Closed' });
        await expect(page).toHaveURL(/f\.book_status=Closed/);
        await expect(page.locator('table tbody tr').filter({ hasText: 'Active' })).toHaveCount(0);
    });

    test('a portfolio in a row opens that portfolio and not the book', async ({ page }) => {
        await open(page, '/refdata/books');
        const link = page.locator('table tbody tr a[href^="/refdata/portfolios/"]').first();
        const name = (await link.innerText()).trim();
        await link.click();
        await expect(page).toHaveURL(/\/refdata\/portfolios\/[^/?]+/);
        await expect(page.getByRole('heading', { level: 1 })).toHaveText(name);
    });
});

test.describe('the page of a book', () => {
    test('the tabs are Details, Product types and History', async ({ page }) => {
        await openFirstRow(page, '/refdata/books');
        expect(await tabNames(page)).toEqual(['Details', 'Product types', 'History']);
    });

    test('Details names what the book reads from its portfolio', async ({ page }) => {
        await openFirstRow(page, '/refdata/books');
        await expect(page.getByRole('heading', { name: /^From the portfolio / })).toBeVisible();
        await expect(page.getByText('Aggregation currency')).toBeVisible();
    });

    test('Product types says what the book may carry', async ({ page }) => {
        await openFirstRow(page, '/refdata/books');
        await page.getByRole('tab', { name: 'Product types' }).click();
        await expect(page.getByRole('heading', { name: 'Product types' })).toBeVisible();
    });
});

test.describe('the page of a portfolio', () => {
    test('the tabs are Details, Books, Portfolios and History', async ({ page }) => {
        await openFirstRow(page, '/refdata/portfolios');
        expect(await tabNames(page)).toEqual(['Details', 'Books', 'Portfolios', 'History']);
    });

    test('Books lists the books directly under the portfolio, and a row opens the book', async ({
        page,
    }) => {
        await open(page, '/refdata/books');
        await page.locator('table tbody tr a[href^="/refdata/portfolios/"]').first().click();
        await page.getByRole('tab', { name: 'Books' }).click();
        const rows = page.locator('table tbody tr');
        await expect(rows.first()).toBeVisible();
        await rows.first().getByRole('cell').first().click();
        await expect(page).toHaveURL(/\/refdata\/books\/[^/?]+/);
    });

    test('History holds the versions of the portfolio and of its books', async ({ page }) => {
        await open(page, '/refdata/books');
        const row = page.locator('table tbody tr').first();
        const book = (await row.getByRole('cell').first().innerText()).trim();
        await row.locator('a[href^="/refdata/portfolios/"]').click();
        await page.getByRole('tab', { name: 'History' }).click();
        await expect(page.getByRole('button', { name: /system activity/ })).toBeVisible();
        await expect(page.getByText(new RegExp(`${book} v\\d+`)).first()).toBeVisible();
    });
});

test.describe('the Portfolio tree', () => {
    const lines = (page: Page) => page.locator('table tbody tr');

    test('every portfolio and every book has a line, and the count says how many', async ({
        page,
    }) => {
        await open(page, '/refdata/portfolio-tree');
        const count = await page.getByText(/^\d+ portfolios and \d+ books$/).innerText();
        const [portfolios, books] = (count.match(/\d+/g) ?? []).map(Number);
        await expect(lines(page)).toHaveCount((portfolios ?? 0) + (books ?? 0));
    });

    test('Close all leaves the portfolios with no parent, and Open all brings the rest back', async ({
        page,
    }) => {
        await open(page, '/refdata/portfolio-tree');
        await expect(lines(page).first()).toBeVisible();
        const all = await lines(page).count();
        await page.getByRole('button', { name: 'Close all', exact: true }).click();
        await expect(lines(page).filter({ hasText: 'Book' }).first()).not.toBeVisible();
        expect(await lines(page).count()).toBeLessThan(all);
        await page.getByRole('button', { name: 'Open all', exact: true }).click();
        await expect(lines(page)).toHaveCount(all);
    });

    test('closing one portfolio hides only what is under it', async ({ page }) => {
        await open(page, '/refdata/portfolio-tree');
        await expect(lines(page).first()).toBeVisible();
        const all = await lines(page).count();
        const toggle = page.getByRole('button', { name: /^Close / }).last();
        await toggle.click();
        expect(await lines(page).count()).toBeLessThan(all);
        await expect(page.getByRole('button', { name: /^Open / })).toHaveCount(2);
    });

    test('a name opens the page of that record, and the tree draws no write', async ({ page }) => {
        await open(page, '/refdata/portfolio-tree');
        await expect(
            page.getByRole('button', { name: /^(Add|Edit|Delete|Propose)\b/ }),
        ).toHaveCount(0);
        const book = page.locator('table tbody a[href^="/refdata/books/"]').first();
        const name = (await book.innerText()).trim();
        await book.click();
        await expect(page.getByRole('heading', { level: 1 })).toHaveText(name);
    });
});
