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

import { expect, test, type Page } from '@playwright/test';
import { ADRIAN_VANCE } from '../src/acme.js';
import { signIn } from '../src/signIn.js';

/**
 * The page of a curve as a member of the party that holds its blueprint. A
 * blueprint is its party's, so the tenant administrator, who works for the
 * System Party, cannot read its analytics; a member of Acme Corporation Plc can.
 */
test.use({ storageState: { cookies: [], origins: [] } });

test.beforeEach(async ({ page }) => {
    await signIn(page, ADRIAN_VANCE);
});

async function expectSelected(page: Page, name: string): Promise<void> {
    await expect(page.getByRole('tab', { name, exact: true })).toHaveAttribute(
        'aria-selected',
        'true',
    );
}

test('the old address of the curve analytics opens the Shape tab of the curve of the party', async ({
    page,
}) => {
    await page.goto('/market-data/curve-analytics?curve=EUR-ESTR&m=forward');
    await expect(page).toHaveURL(
        /\/market-data\/published-curves\/EUR-ESTR\?party=ACMCOR&tab=shape&m=forward$/,
    );
    await expectSelected(page, 'Shape');
});

test('the Shape tab of a curve holds the analytics of its blueprint', async ({ page }) => {
    await page.goto('/market-data/published-curves/EUR-ESTR?party=ACMCOR&tab=shape');
    await expect(page.getByRole('heading', { name: 'Curve analytics' })).toBeVisible();
    // The read bootstraps the curve, so it takes longer than the default wait.
    await expect(page.getByRole('heading', { name: 'Market pillars' })).toBeVisible({
        timeout: 30_000,
    });
    await expect(page.getByRole('heading', { name: 'Bootstrapped curve' })).toBeVisible();
    await expect(page.getByText('Day count')).toBeVisible();
    await expect(page.getByLabel('Beside')).toBeVisible();
    await expect(page.getByLabel('Compare with', { exact: true })).toBeVisible();
    await expect(page.getByLabel('Curve', { exact: true })).toHaveCount(0);

    await page.getByLabel('Compare with', { exact: true }).fill('2026-12-01');
    await expect(page).toHaveURL(/tab=shape.*compare=2026-12-01/);
    await expectSelected(page, 'Shape');
});
