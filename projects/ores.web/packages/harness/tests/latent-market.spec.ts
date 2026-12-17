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
import { SUPER_ADMIN } from '../src/acme.js';
import { signIn } from '../src/signIn.js';

/**
 * The latent market against the running generator: one read answers the latent
 * objects with their state, their values and a grade for each check. The latent
 * market is the installation's, so only a system session reads it.
 */

interface LatentCheck {
    code: string;
    grade: string;
    reason: string;
}

interface LatentObject {
    name: string;
    kind: string;
    state: string;
    health: string;
    reason: string;
    values: { label: string; value: number }[];
    views: { name: string; expected: number; delivered: number }[];
    checks: LatentCheck[];
}

const CHECKS_OF: Record<string, string[]> = {
    fx_spot: ['inputs', 'range', 'motion'],
    ir_curve: ['inputs', 'range', 'motion'],
    fx_vol_surface: [
        'inputs',
        'range',
        'motion',
        'calendar',
        'butterfly',
        'views',
        'view_distance',
    ],
    derived_fx_vol: ['inputs', 'range'],
    derived_ir_vol: ['inputs', 'range'],
};

/** The Health tab of the market, inside the Market tab of the Synthetic screen. */
async function openHealth(page: Page): Promise<void> {
    await page.goto('/market-data/synthetic?tab=regime&view=health');
    await expect(page.getByRole('heading', { level: 1, name: 'Simulated market' })).toBeVisible();
}

test.describe('the latent market, asked for by a tenant', () => {
    test('is refused, and the market offers no Health tab', async ({ page }) => {
        await page.goto('/market-data/synthetic?tab=regime');
        await expect(page.getByRole('region', { name: 'The market now' })).toBeVisible();
        await expect(page.getByRole('tab', { name: /Health/ })).toHaveCount(0);

        const answer = await page.request.get('/api/synthetic/latent-market');
        expect(answer.status()).toBe(403);
    });
});

test.describe('the latent market, read by a system session', () => {
    test.use({ storageState: { cookies: [], origins: [] } });

    test.beforeEach(async ({ page }) => {
        await signIn(page, SUPER_ADMIN);
    });

    test('the Health tab states the whole market, each kind and each object', async ({ page }) => {
        await openHealth(page);
        await expect(page.getByRole('tab', { name: /Health/ })).toHaveAttribute(
            'aria-selected',
            'true',
        );
        await expect(
            page.getByRole('img', { name: /^All latent objects: \d+ green/ }),
        ).toBeVisible();
        await expect(page.getByRole('img', { name: /^Spot feeds: \d+ green/ })).toBeVisible();
        await expect(page.getByRole('img', { name: /^Curve feeds: \d+ green/ })).toBeVisible();
        const table = page.getByRole('table', { name: 'Latent objects, the worst first' });
        await expect(table.getByRole('row').nth(1)).toBeVisible();
        await expect(table.getByText('Spot feed').first()).toBeVisible();
    });

    test('a line of the Health tab opens the page of its object', async ({ page }) => {
        const name = await aSurface(page);
        await openHealth(page);
        await page
            .getByRole('table', { name: 'Latent objects, the worst first' })
            .getByRole('link', { name, exact: true })
            .click();
        await expect(page.getByRole('heading', { level: 1, name })).toBeVisible();
        await expect(page.locator('[data-latent-check]')).toHaveCount(7);
        await expect(page.getByRole('img', { name: /over the last hour/ })).toHaveCount(7);
        await expect(
            page.getByRole('link', { name: 'Open the settings of this object' }),
        ).toHaveAttribute('href', /\/market-data\/synthetic\/vol\//);

        await page.getByRole('tab', { name: 'Shape' }).click();
        const values = page.getByRole('table', { name: 'Values now' });
        await expect(values.getByRole('row').nth(2)).toBeVisible();
        await expect(page.getByRole('table', { name: 'Vendor views' })).toBeVisible();

        await page.getByRole('tab', { name: 'Messages' }).click();
        await expect(page.getByRole('tab', { name: 'Messages' })).toHaveAttribute(
            'aria-selected',
            'true',
        );
    });

    test('the page stops the node of its object and starts it again', async ({ page }) => {
        // The generator takes about one minute to stop a node, and one more to start it.
        test.setTimeout(480_000);
        const name = await aSurface(page);
        await page.goto(`/market-data/synthetic/latent/${encodeURIComponent(name)}?tab=madeFrom`);
        await expect(page.getByRole('heading', { level: 2, name: 'Reads' })).toBeVisible();
        await expect(page.getByRole('heading', { level: 2, name: 'Read by' })).toBeVisible();

        await page.getByRole('button', { name: 'Stop node' }).first().click();
        const dialog = page.getByRole('dialog');
        await dialog.getByRole('textbox').fill('The harness stops this node to prove the page.');
        await dialog.getByRole('button', { name: 'Stop node' }).click();
        const start = page.getByRole('button', { name: 'Start node' }).first();
        await expect(start).toBeVisible({ timeout: 180_000 });

        await start.click();
        await expect(page.getByRole('button', { name: 'Start node' })).toHaveCount(0, {
            timeout: 180_000,
        });
    });

    test('an object the generator states no sample of keeps the tabs of its node', async ({
        page,
    }) => {
        // The address asks for a tab such an object does not have, so the first one it has opens.
        await page.goto(
            '/market-data/synthetic/latent/synthetic.latent.no.such.object?tab=dashboard',
        );
        await expect(page.getByText(/holds no sample of this object/)).toBeVisible();
        await expect(page.getByRole('tab', { name: 'Made from' })).toHaveAttribute(
            'aria-selected',
            'true',
        );
        await expect(page.getByRole('tab', { name: 'Messages' })).toBeVisible();
        await expect(page.getByRole('tab', { name: 'Dashboard' })).toHaveCount(0);
    });

    test('the generator answers its latent objects, each with the checks of its kind', async ({
        page,
    }) => {
        await latentObjects(page);
    });

    test('the read answers one kind when a kind is asked for, and refuses an unknown kind', async ({
        page,
    }) => {
        await oneKind(page);
    });
});

/** The name of a latent surface that runs and has views. */
async function aSurface(page: Page): Promise<string> {
    const answer = await page.request.get('/api/synthetic/latent-market?kind=fx_vol_surface');
    expect(answer.status(), await answer.text()).toBe(200);
    const body = (await answer.json()) as { objects: LatentObject[] };
    const surface = body.objects.find(
        (object) => object.state === 'running' && object.views.length > 0,
    );
    expect(surface).toBeDefined();
    return surface?.name ?? '';
}

async function latentObjects(page: Page): Promise<void> {
    const answer = await page.request.get('/api/synthetic/latent-market');
    expect(answer.status(), await answer.text()).toBe(200);
    const body = (await answer.json()) as { asOf: string; objects: LatentObject[] };

    expect(Date.parse(body.asOf)).not.toBeNaN();
    const kinds = new Set(body.objects.map((object) => object.kind));
    expect(kinds).toContain('fx_spot');
    expect(kinds).toContain('ir_curve');
    expect(kinds).toContain('fx_vol_surface');

    for (const object of body.objects) {
        if (object.health === 'none') {
            // The generator holds no sample of it, so it says why and states nothing else.
            expect(object.reason).not.toBe('');
            expect(object.checks).toEqual([]);
            expect(object.values).toEqual([]);
            continue;
        }
        expect(object.reason).toBe('');
        expect(object.checks.map((check) => check.code)).toEqual(CHECKS_OF[object.kind]);
        const worst = ['red', 'amber', 'green'].find((grade) =>
            object.checks.some((check) => check.grade === grade),
        );
        expect(object.health).toBe(worst);
        for (const check of object.checks)
            expect(check.reason === '').toBe(check.grade === 'green');
    }
    const spot = body.objects.find(
        (object) =>
            object.kind === 'fx_spot' && object.state === 'running' && object.health !== 'none',
    );
    expect(spot?.values).toHaveLength(1);
    expect(spot?.values[0]?.value).toBeGreaterThan(0);
}

async function oneKind(page: Page): Promise<void> {
    const curves = await page.request.get('/api/synthetic/latent-market?kind=ir_curve');
    expect(curves.status(), await curves.text()).toBe(200);
    const body = (await curves.json()) as { objects: LatentObject[] };
    expect(body.objects.length).toBeGreaterThan(0);
    expect(body.objects.every((object) => object.kind === 'ir_curve')).toBe(true);
    expect(body.objects[0]?.values.length).toBeGreaterThan(1);

    const unknown = await page.request.get('/api/synthetic/latent-market?kind=equity');
    expect(unknown.status()).toBe(400);
}
