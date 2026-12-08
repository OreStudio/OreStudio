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

import { expect, test } from '@playwright/test';

/**
 * Market health against the running services: the area offers the screen, the
 * screen states the objects of the party by health, and an object it lists
 * opens on its own page.
 */

test('the Market data area offers Market health, and the screen states the objects', async ({
    page,
}) => {
    await page.goto('/market-data');
    await page.getByRole('link', { name: /Market health/ }).click();
    await expect(page).toHaveURL(/\/market-data\/health$/);
    await expect(page.getByRole('heading', { level: 1, name: 'Market health' })).toBeVisible();

    await expect(page.getByRole('img', { name: /^All asset classes: \d+ green/ })).toBeVisible();
    await expect(page.getByRole('img', { name: /^FX: \d+ green/ })).toBeVisible();
    await expect(page.getByRole('img', { name: /^Interest rates: \d+ green/ })).toBeVisible();
    await expect(page.getByRole('heading', { name: 'Objects to open' })).toHaveCount(0);
});

test('the name of an asset class opens its tab, with a ring for each kind and its objects', async ({
    page,
}) => {
    await page.goto('/market-data/health');
    await expect(page.getByRole('tab', { name: 'Overview' })).toHaveAttribute(
        'aria-selected',
        'true',
    );
    await page.getByRole('link', { name: 'Interest rates', exact: true }).click();
    await expect(page).toHaveURL(/\/market-data\/health\?tab=rates$/);
    await expect(page.getByRole('tab', { name: 'Interest rates' })).toHaveAttribute(
        'aria-selected',
        'true',
    );
    await expect(page.getByRole('img', { name: /^Curves: \d+ green/ })).toBeVisible();
    await expect(
        page.getByRole('img', { name: /^Interest rate volatility surfaces: / }),
    ).toBeVisible();
    await expect(page.getByRole('img', { name: /^All asset classes: / })).toHaveCount(0);
    await expect(page.getByRole('heading', { name: 'Objects to open' })).toBeVisible();

    await page.getByRole('tab', { name: 'FX' }).click();
    await expect(page).toHaveURL(/\/market-data\/health\?tab=fx$/);
    await expect(page.getByRole('img', { name: /^Spots: \d+ green/ })).toBeVisible();
    await expect(page.getByRole('img', { name: /^Forward ladders: / })).toBeVisible();
    await expect(page.getByRole('img', { name: /^FX volatility surfaces: / })).toBeVisible();

    await page.getByRole('tab', { name: 'Overview' }).click();
    await expect(page).toHaveURL(/\/market-data\/health$/);
});

test('a health in the address lists the objects of that health, and one opens', async ({
    page,
}) => {
    await page.goto('/market-data/health?tab=rates&health=green');
    await expect(page.getByText('Showing: Green')).toBeVisible();
    const first = page.getByRole('table').last().getByRole('row').nth(1).getByRole('link').first();
    const name = (await first.textContent()) ?? '';
    await first.click();
    await expect(page).not.toHaveURL(/\/market-data\/health/);
    await expect(page.getByText(name, { exact: false }).first()).toBeVisible();
});

test('no object of the market was never built, and Market readiness says so', async ({ page }) => {
    await page.goto('/market-data/health');
    await expect(page.getByRole('img', { name: /^All asset classes: \d+ green/ })).toBeVisible({
        timeout: 30_000,
    });
    await expect(page.getByText(/never built/i)).toHaveCount(0);

    await page.goto('/market-data/readiness#not-set-up');
    const section = page.locator('#not-set-up');
    await expect(section.getByRole('heading', { name: 'Not set up' })).toBeVisible();
    await expect(section.getByText('Every object the parties ask for has its inputs.')).toBeVisible(
        { timeout: 30_000 },
    );
});

test('Market health and Market readiness each link to the other', async ({ page }) => {
    await page.goto('/market-data/health');
    await page.getByRole('link', { name: 'Market data readiness' }).click();
    await expect(page).toHaveURL(/\/market-data\/readiness$/);
    await page.getByRole('link', { name: 'Market health' }).click();
    await expect(page).toHaveURL(/\/market-data\/health$/);
});

test('a count of Market health opens the list of curves with the health set', async ({ page }) => {
    await page.goto('/market-data/health?tab=rates');
    const curves = page.getByRole('link', { name: 'Curves', exact: true });
    await expect(curves).toBeVisible();
    await page.locator('a[href="/market-data/published-curves?f.health=amber"]').click();
    await expect(page).toHaveURL(/\/market-data\/published-curves\?f\.health=amber$/);
    await expect(page.getByText('Health of the sets in use')).toBeVisible();

    const rows = page.getByRole('row').filter({ has: page.getByRole('cell') });
    await expect(rows.first()).toBeVisible();
    const count = await rows.count();
    expect(count).toBeGreaterThan(0);
    for (let index = 0; index < count; index += 1) {
        await expect(rows.nth(index)).toContainText('Amber');
    }
});

test('the count of the health shown clears the filter of the list', async ({ page }) => {
    await page.goto('/market-data/published-curves?f.health=amber');
    const strip = page.getByText('Health of the sets in use').locator('..');
    await strip.getByRole('link', { name: /amber$/ }).click();
    await expect(page).toHaveURL(/\/market-data\/published-curves$/);
    await expect(page.getByRole('row').filter({ hasText: 'Green' }).first()).toBeVisible();
});

test('the lists of surfaces draw the Health column', async ({ page }) => {
    await page.goto('/market-data/published-surfaces');
    await expect(page.getByRole('columnheader', { name: 'Health' })).toBeVisible();
    await page.goto('/market-data/published-ir-surfaces');
    await expect(page.getByRole('columnheader', { name: 'Health' })).toBeVisible();
});

test('a spot of the FX tab opens the page of its series', async ({ page }) => {
    await page.goto('/market-data/health?tab=fx&health=green');
    await expect(page.getByText('Showing: Green')).toBeVisible();
    const row = page.getByRole('row').filter({
        has: page.getByRole('cell', { name: 'Spot', exact: true }),
    });
    await expect(row.first()).toBeVisible({ timeout: 30_000 });
    await row.first().getByRole('link').first().click();
    await expect(page).toHaveURL(/\/market-data\/fixings\?uri=.*fx_spot/);
});
