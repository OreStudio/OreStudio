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

import { expect, test } from '@playwright/test';
import { SUPER_ADMIN } from '../src/acme.js';
import { signIn } from '../src/signIn.js';

/**
 * A currency's IBOR curve beside its overnight curve, against the running services. The
 * coverage of Calibration lists every curve blueprint of a currency with its role, and states
 * the latent curve of the currency's feed; Calibration is a system control, so the system
 * administrator reads it. The system tenant builds no curve, so the analytics of a projection
 * beside its funding curve are read on a curve of a party.
 */
test.describe('the coverage of Calibration', () => {
    test.use({ storageState: { cookies: [], origins: [] } });

    test.beforeEach(async ({ page }) => {
        await signIn(page, SUPER_ADMIN);
    });

    test('a projection names its funding curve and opens its blueprint', async ({ page }) => {
        await page.goto('/market-data/calibration/interest_rates');
        const coverage = page.locator('[data-ir-coverage]');
        await expect(coverage).toBeVisible();
        const projection = coverage
            .locator('[data-ir-curve]')
            .filter({ has: page.getByText('Projection', { exact: true }) })
            .first();
        await expect(projection).toBeVisible();
        await expect(projection.locator('[data-discounts-off]')).not.toBeEmpty();
        await projection.getByRole('link').click();
        await expect(page).toHaveURL(/\/market-data\/curve-blueprints\/[0-9a-f-]{36}$/);
    });

    test('a currency states the latent curve of its feed, which opens the latent object', async ({
        page,
    }) => {
        await page.goto('/market-data/calibration/interest_rates');
        const latent = page.locator('[data-ir-coverage] [data-ir-latent]').first();
        await expect(latent).toHaveAttribute('data-ir-latent', /^(green|amber|red|none)$/);
        await latent.getByRole('link').click();
        await expect(page).toHaveURL(/\/market-data\/synthetic\/latent\/synthetic\./);
    });
});

/**
 * A blueprint is its party's. The London entity holds the projection curves, and the tenant
 * administrator of the harness works for it.
 */
test('a projection curve of a party opens beside its funding curve, with what the pair teaches', async ({
    page,
}) => {
    await page.goto('/market-data/published-curves/EUR-EURIBOR-6M?party=ACCOUK&tab=shape');
    const teaches = page.getByRole('region', { name: 'What the two curves teach' });
    // The read bootstraps the curve, so it takes longer than the default wait.
    await expect(teaches).toBeVisible({ timeout: 30_000 });
    await expect(teaches).toContainText('discounts');
    await expect(teaches).toContainText('projects');
});
