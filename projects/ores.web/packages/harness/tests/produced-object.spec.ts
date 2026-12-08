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

/**
 * The page of one produced object against the running services: it opens on
 * the Dashboard, and its tabs hold the health, the shape, the build and what
 * the object is made from.
 */

async function expectSelected(page: Page, name: string): Promise<void> {
    await expect(page.getByRole('tab', { name, exact: true })).toHaveAttribute(
        'aria-selected',
        'true',
    );
}

async function openFirstOf(page: Page, list: string): Promise<void> {
    await page.goto(list);
    await page.getByRole('table').getByRole('row').nth(1).getByRole('link').first().click();
    await expect(page).not.toHaveURL(new RegExp(`${list}$`));
}

test('an amber curve of Market health opens on its Dashboard, and its tabs open', async ({
    page,
}) => {
    await page.goto('/market-data/health?health=amber');
    await page
        .getByRole('table')
        .last()
        .locator('a[href^="/market-data/published-curves/"]')
        .first()
        .click();
    await expect(page).toHaveURL(/\/market-data\/published-curves\//);
    await expect(page).toHaveURL(/\?party=[A-Z]+$/);
    await expectSelected(page, 'Dashboard');
    await expect(page.getByText('Effective health')).toBeVisible();
    await expect(page.getByText('Own health')).toBeVisible();
    await expect(page.getByRole('heading', { name: 'Measures' })).toBeVisible();

    await page.getByRole('tab', { name: 'Made from', exact: true }).click();
    await expect(page).toHaveURL(/party=.*tab=madeFrom|tab=madeFrom.*party=/);
    await expect(page.getByRole('heading', { name: 'Reads', exact: true })).toBeVisible();
    await expect(page.getByRole('heading', { name: 'Read by', exact: true })).toBeVisible();

    await page.getByRole('tab', { name: 'Building it', exact: true }).click();
    await expect(page.getByRole('heading', { name: 'Messages of the last build' })).toBeVisible();

    await page.getByRole('tab', { name: 'Shape', exact: true }).click();
    await expectSelected(page, 'Shape');
});

test('the Shape tab of an amber curve marks the pillars a measure doubts, and links each value', async ({
    page,
}) => {
    await page.goto('/market-data/health?health=amber');
    await page
        .getByRole('table')
        .last()
        .locator('a[href^="/market-data/published-curves/"]')
        .first()
        .click();
    await page.getByRole('tab', { name: 'Shape', exact: true }).click();
    await expectSelected(page, 'Shape');

    const sign = page.getByRole('img', { name: /^Amber: / }).first();
    await expect(sign).toBeVisible({ timeout: 30_000 });
    await expect(page.locator('svg circle[data-mark]').first()).toBeVisible();
    await expect(page.locator('table a[href^="/market-data/fixings?uri="]').first()).toBeVisible();
});

/** The length of a period tenor in days, near enough to order a ladder. */
function daysOf(tenor: string): number {
    const read = /^([0-9]+)([DWMY])$/.exec(tenor);
    if (read === null) return 0;
    const unit = { D: 1, W: 7, M: 30, Y: 360 }[read[2] as 'D' | 'W' | 'M' | 'Y'];
    return Number(read[1]) * unit;
}

test('the newest set of a curve lists its pillars from the shortest tenor to the longest', async ({
    page,
}) => {
    await openFirstOf(page, '/market-data/published-curves');
    await page.getByRole('tab', { name: 'Shape', exact: true }).click();
    const cells = page
        .locator('aside', { has: page.getByRole('heading', { name: 'The newest set' }) })
        .locator('tbody tr td:first-child');
    await expect(cells.first()).toBeVisible({ timeout: 30_000 });
    const pillars = (await cells.allInnerTexts()).map((text) => text.trim().split(/\s/)[0] ?? '');
    expect(pillars.length).toBeGreaterThan(1);
    const lengths = pillars.map(daysOf);
    expect(lengths).toEqual([...lengths].sort((left, right) => left - right));
});

test('a value of a curve leads back to the series it was made from', async ({ page }) => {
    await openFirstOf(page, '/market-data/published-curves');
    await page.getByRole('tab', { name: 'Shape', exact: true }).click();
    await page.locator('table a[href^="/market-data/fixings?uri="]').first().click();
    await expect(page.getByRole('heading', { name: 'Made from' })).toBeVisible({
        timeout: 30_000,
    });
    const source = page
        .locator('section', { has: page.getByRole('heading', { name: 'Made from' }) })
        .locator('a[href^="/market-data/fixings?uri="]')
        .first();
    await expect(source).toBeVisible();
    const made = page.url();
    await source.click();
    await expect(page).not.toHaveURL(made);
    await expect(page.getByRole('heading', { name: 'Made from' })).toBeVisible({
        timeout: 30_000,
    });
});

test('a series of swaption volatility names the derived source that makes it and what it reads', async ({
    page,
}) => {
    const uri = 'oresmd://ir/USD?type=series&instrument=swaption&quote=rate_nvol';
    await page.goto(`/market-data/fixings?uri=${encodeURIComponent(uri)}`);
    const generator = page.locator('section', {
        has: page.getByRole('heading', { name: 'Generator', exact: true }),
    });
    await expect(generator).toBeVisible({ timeout: 30_000 });
    await expect(generator.getByText('Derived source')).toBeVisible();
    await expect(generator.getByText('Term fixing').first()).toBeVisible();
    await expect(generator.getByText('Curve process').first()).toBeVisible();
    await expect(generator.getByText(/^(Running|Stopped|Starved|Failing)$/).first()).toBeVisible();
    await generator.locator('a[href^="/market-data/fixings?uri="]').first().click();
    await expect(page.getByRole('heading', { name: 'Made from' })).toBeVisible({
        timeout: 30_000,
    });
});

test('a vendor series of FX option volatility names the view that makes it, with its state', async ({
    page,
}) => {
    const uri = 'oresmd://fx/AUD?type=series&instrument=fx_option&quote=rate_lnvol&ccy=USD';
    await page.goto(`/market-data/fixings?uri=${encodeURIComponent(uri)}&provider=ice`);
    const generator = page.locator('section', {
        has: page.getByRole('heading', { name: 'Generator', exact: true }),
    });
    await expect(generator).toBeVisible({ timeout: 30_000 });
    // A tenant reads the view and its source. The latent surface the view reads is the
    // installation's own, so the graph leaves it out of a tenant's read.
    await expect(generator.getByText('synthetic.ice.fx.fx_option.audusd')).toBeVisible();
    await expect(generator.getByText(/^(Running|Stopped|Starved|Failing)$/).first()).toBeVisible();
});

for (const list of [
    '/market-data/published-curves',
    '/market-data/published-surfaces',
    '/market-data/published-ir-surfaces',
]) {
    test(`the list at ${list} draws a small plot in a line`, async ({ page }) => {
        await page.goto(list);
        const plot = page.getByRole('table').locator('svg[role="img"] polyline').first();
        await expect(plot).toBeVisible({ timeout: 30_000 });
    });
}

test('an address that names the Points tab of a curve opens its Shape tab', async ({ page }) => {
    await openFirstOf(page, '/market-data/published-curves');
    const address = new URL(page.url());
    address.searchParams.set('tab', 'points');
    await page.goto(address.pathname + address.search);
    await expectSelected(page, 'Shape');
});

test('the Market data area offers no card of the curve analytics', async ({ page }) => {
    await page.goto('/market-data');
    await expect(page.getByRole('link', { name: /Published curves/ })).toBeVisible();
    await expect(page.getByRole('link', { name: /Curve analytics/ })).toHaveCount(0);
});
