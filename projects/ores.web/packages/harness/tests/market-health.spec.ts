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

test('Market health and Market readiness each link to the other', async ({ page }) => {
    await page.goto('/market-data/health');
    await page.getByRole('link', { name: 'Market data readiness' }).click();
    await expect(page).toHaveURL(/\/market-data\/readiness$/);
    await page.getByRole('link', { name: 'Market health' }).click();
    await expect(page).toHaveURL(/\/market-data\/health$/);
});
