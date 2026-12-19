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

import { expect, test, type Page, type Response } from '@playwright/test';
import { HK_PARTY, TENANT_ADMIN } from '../src/acme.js';
import { signIn } from '../src/signIn.js';

/** The answer of one call the screen makes, matched by its whole address. */
function answerOf(page: Page, path: string): Promise<Response> {
    return page.waitForResponse((r) => new URL(r.url()).pathname === path, { timeout: 60_000 });
}

/** Opens the families of one currency and waits for the server's answer. */
async function openFamilies(page: Page, currency: string): Promise<void> {
    const answer = answerOf(page, '/api/curves/families');
    await page.goto(`/market-data/curve-families?currency=${currency}`);
    expect((await answer).status()).toBe(200);
    await expect(page.getByRole('heading', { name: 'Families', exact: true })).toBeVisible();
}

/** This check signs in by itself: only the Hong Kong party holds two families in one currency. */
test.use({ storageState: { cookies: [], origins: [] } });

/**
 * The curve families of a currency, against the running services: the screen lists and builds
 * them, and adds a member that it then removes, so the party keeps the curves it started with.
 */
test('a currency lists, builds, gains and loses a curve family member', async ({ page }) => {
    test.setTimeout(240_000);
    const currency = 'EUR';
    await signIn(page, { ...TENANT_ADMIN, party: HK_PARTY });
    await openFamilies(page, currency);

    const built = answerOf(page, '/api/curves/families/build');
    await page.getByRole('button', { name: 'Build now' }).click();
    expect((await built).status()).toBe(200);
    await expect(page.getByText('Built', { exact: true }).first()).toBeVisible();

    const families = page.locator('button[aria-pressed]');
    const dialog = page.getByRole('dialog');
    const source = dialog.locator('select');
    let found = false;
    for (let i = 0; i < (await families.count()) && !found; i += 1) {
        await families.nth(i).click();
        await page.getByRole('button', { name: 'Add a member' }).click();
        found = (await source.count()) > 0;
        if (!found) {
            await dialog.getByRole('button', { name: 'Cancel' }).click();
        }
    }
    expect(found, `a family of ${currency} can take a projection of another`).toBe(true);

    await source.selectOption({ index: 1 });
    const name = `HARNESS-${Date.now()}`;
    await dialog.getByLabel('Name of the new blueprint').fill(name);
    const checked = answerOf(page, '/api/curves/families/check-member');
    await dialog.getByRole('button', { name: 'Check', exact: true }).click();
    expect((await checked).status()).toBe(200);
    const add = dialog.getByRole('button', { name: 'Add member' });
    await expect(add).toBeEnabled();

    const added = answerOf(page, '/api/curves/families/add-member');
    await add.click();
    expect((await added).ok()).toBe(true);
    await expect(dialog.getByText(`${name} is added.`)).toBeVisible({ timeout: 60_000 });
    await dialog.getByRole('button', { name: 'Cancel' }).click();
    const column = page.getByRole('columnheader', { name, exact: true });
    await expect(column).toBeVisible();

    /** Asks to remove the member in one column of the family table and answers with the server's answer. */
    const remove = async (index: number): Promise<Response> => {
        await page.getByRole('button', { name: 'Remove', exact: true }).nth(index).click();
        await dialog.getByRole('textbox').fill('The curve families check.');
        const confirm = dialog.getByRole('button', { name: 'Remove member' });
        await expect(confirm).toBeEnabled();
        const removed = answerOf(page, '/api/curves/families/remove-member');
        await confirm.click();
        return removed;
    };
    const table = page.getByRole('table').filter({ has: column });
    const names = await table.locator('thead th').allTextContents();

    const anchor = await remove(0);
    expect(anchor.ok(), 'the anchor stays while a member discounts off it').toBe(false);
    await expect(dialog).toContainText('discount');
    await dialog.getByRole('button', { name: 'Cancel' }).click();

    expect((await remove(names.indexOf(name) - 1)).ok()).toBe(true);
    await expect(column).toHaveCount(0);
});
