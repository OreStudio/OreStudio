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
    await expect(page.getByRole('heading', { name: 'Objects to open' })).toBeVisible();
});

test('a health in the address lists the objects of that health, and one opens', async ({
    page,
}) => {
    await page.goto('/market-data/health?health=green');
    await expect(page.getByText('Showing: Green')).toBeVisible();
    const first = page.getByRole('table').last().getByRole('row').nth(1).getByRole('link').first();
    const name = (await first.textContent()) ?? '';
    await first.click();
    await expect(page).not.toHaveURL(/\/market-data\/health/);
    await expect(page.getByText(name, { exact: false }).first()).toBeVisible();
});

test('the objects that are not set up are notice lines, and Market readiness lists them', async ({
    page,
}) => {
    await page.goto('/market-data/health');
    await expect(
        page.getByText(/^\d+ objects were never built: no spot was observed for them\.$/),
    ).toBeVisible({ timeout: 30_000 });
    await expect(
        page.getByText(/^\d+ objects were never built: a currency of them has no funding curve\.$/),
    ).toBeVisible();

    await page.goto('/market-data/health?health=red');
    await expect(page.getByText('Showing: Red')).toBeVisible();
    await expect(page.getByText(/Never built\./)).toHaveCount(0);

    await page.getByRole('link', { name: 'Open market readiness' }).first().click();
    await expect(page).toHaveURL(/\/market-data\/readiness#not-set-up$/);
    const section = page.locator('#not-set-up');
    await expect(section.getByRole('heading', { name: 'Not set up' })).toBeVisible();
    await expect(section.getByText('No funding curve', { exact: true })).toBeVisible({
        timeout: 30_000,
    });
    await expect(section.getByText('No spot', { exact: true })).toBeVisible();
    await expect(section.getByText('HUF', { exact: true }).first()).toBeVisible();
});

test('Market health and Market readiness each link to the other', async ({ page }) => {
    await page.goto('/market-data/health');
    await page.getByRole('link', { name: 'Market data readiness' }).click();
    await expect(page).toHaveURL(/\/market-data\/readiness$/);
    await page.getByRole('link', { name: 'Market health' }).click();
    await expect(page).toHaveURL(/\/market-data\/health$/);
});

test('a count of Market health opens the list of curves with the health set', async ({ page }) => {
    await page.goto('/market-data/health');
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
