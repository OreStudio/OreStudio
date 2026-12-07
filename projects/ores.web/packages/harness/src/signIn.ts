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

import { expect, type Page } from '@playwright/test';
import { dirname, resolve } from 'node:path';
import { fileURLToPath } from 'node:url';
import { PASSWORD, principal, type Person } from './acme.js';

/** Where the setup project keeps the administrator's signed-in session. */
export const ADMIN_STATE = resolve(
    dirname(fileURLToPath(import.meta.url)),
    '..',
    '..',
    '..',
    '.runtime',
    'harness',
    'admin-state.json',
);

/**
 * Signs in through the form a person uses, on the two fields the sign-in page
 * marks with autocomplete. When the account works in more than one party it
 * chooses the party the person names, because the chooser's order is the
 * server's and a session in the system party reads no book. A person who
 * names none takes the first. It ends on the landing page of a signed-in
 * session.
 */
export async function signIn(page: Page, person: Person): Promise<void> {
    await page.goto('/sign-in');
    await page.locator('input[autocomplete="username"]').fill(principal(person));
    await page.locator('input[autocomplete="current-password"]').fill(PASSWORD);
    await page.getByRole('button', { name: 'Sign in', exact: true }).click();
    const chooser = page.getByRole('heading', { name: 'Choose a party' });
    const signedIn = page.getByRole('button', { name: 'Your account' });
    await expect(chooser.or(signedIn).first()).toBeVisible({ timeout: 15_000 });
    // The expectation above has resolved, so this read does not wait.
    if (await chooser.isVisible()) {
        const choices = page.getByRole('main').getByRole('button');
        const choice =
            person.party === undefined
                ? choices.first()
                : choices.filter({ hasText: person.party });
        await choice.click();
    }
    await expect(page).not.toHaveURL(/sign-in/);
}
