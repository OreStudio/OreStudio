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

/** The reads of the installation as a whole, each well formed, so only the permission can refuse. */
const DEPLOYMENT_READS = [
    '/api/operations/services',
    '/api/operations/services/details?service=ores.iam.service',
    '/api/operations/services/catalogue',
    '/api/operations/bus?range=1h',
    '/api/operations/logs?range=15m',
    '/api/operations/logs/histogram?range=15m',
    '/api/operations/grid',
];

/** A tenant administrator holds every permission of the tenant and none of the installation. */
test('a tenant administrator is refused the reads of the deployment', async ({ page }) => {
    for (const address of DEPLOYMENT_READS) {
        const answer = await page.request.get(address);
        expect(answer.status(), address).toBe(403);
    }
});

test('each fixing series names its publisher', async ({ page }) => {
    const answer = await page.request.get('/api/marketdata/fixing-observations');
    expect(answer.status()).toBe(200);
    const { series } = (await answer.json()) as { series: { provider_name?: string }[] };
    expect(series.length).toBeGreaterThan(0);
    expect(series.filter((one) => !one.provider_name)).toEqual([]);
});

test('the counterparty list answers a page', async ({ page }) => {
    const answer = await page.request.get('/api/counterparties?status=active&limit=5');
    expect(answer.status()).toBe(200);
    const { rows, total } = (await answer.json()) as { rows: unknown[]; total: number };
    expect(rows.length).toBe(Math.min(5, total));
    expect(total).toBeGreaterThan(0);
});

test('the public rates state their coverage in time', async ({ page }) => {
    const answer = await page.request.get('/api/marketdata/public-rates/coverage');
    expect(answer.status()).toBe(200);
});
