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
 * The latent market against the running generator: one read answers the latent
 * objects with their state, their values and a grade for each check.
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

test('the generator answers its latent objects, each with the checks of its kind', async ({
    page,
}) => {
    await page.goto('/market-data');
    const answer = await page.request.get('/api/synthetic/latent-market');
    expect(answer.status(), await answer.text()).toBe(200);
    const body = (await answer.json()) as { asOf: string; objects: LatentObject[] };

    expect(Date.parse(body.asOf)).not.toBeNaN();
    const kinds = new Set(body.objects.map((object) => object.kind));
    expect(kinds).toContain('fx_spot');
    expect(kinds).toContain('ir_curve');
    expect(kinds).toContain('fx_vol_surface');

    for (const object of body.objects) {
        expect(object.checks.map((check) => check.code)).toEqual(CHECKS_OF[object.kind]);
        const worst = ['red', 'amber', 'green'].find((grade) =>
            object.checks.some((check) => check.grade === grade),
        );
        expect(object.health).toBe(worst);
        for (const check of object.checks)
            expect(check.reason === '').toBe(check.grade === 'green');
    }
    const spot = body.objects.find(
        (object) => object.kind === 'fx_spot' && object.state === 'running',
    );
    expect(spot?.values).toHaveLength(1);
    expect(spot?.values[0]?.value).toBeGreaterThan(0);
});

test('the read answers one kind when a kind is asked for, and refuses an unknown kind', async ({
    page,
}) => {
    await page.goto('/market-data');
    const curves = await page.request.get('/api/synthetic/latent-market?kind=ir_curve');
    expect(curves.status(), await curves.text()).toBe(200);
    const body = (await curves.json()) as { objects: LatentObject[] };
    expect(body.objects.length).toBeGreaterThan(0);
    expect(body.objects.every((object) => object.kind === 'ir_curve')).toBe(true);
    expect(body.objects[0]?.values.length).toBeGreaterThan(1);

    const unknown = await page.request.get('/api/synthetic/latent-market?kind=equity');
    expect(unknown.status()).toBe(400);
});
