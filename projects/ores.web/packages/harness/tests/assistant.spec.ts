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

/**
 * The assistant answers in its panel: the model server's state, a streamed
 * answer with the operations it cites, the thinking folded away and the
 * context the answer used; then the conversation listed, restored and deleted
 * after the page was loaded again. The model server must be up; an answer
 * takes the model some seconds, so the waits are long.
 */
test('the assistant answers a question in its panel and keeps it across screens and reloads', async ({
    page,
}) => {
    test.setTimeout(240_000);
    await page.goto('/');
    await page.getByTestId('assistant-toggle').click();
    const panel = page.getByTestId('assistant-panel');
    await expect(panel).toBeVisible();
    await expect(panel.getByTestId('assistant-health')).toHaveAttribute('data-health', 'ready');
    await expect(panel.getByTestId('assistant-model')).not.toBeEmpty();
    await expect(panel.getByTestId('assistant-context')).toContainText(/up to [\d,]+ tokens/);

    await panel
        .getByRole('textbox', { name: 'Ask the assistant' })
        .fill('How do I list the currencies?');
    await panel.getByRole('button', { name: 'Ask', exact: true }).click();
    const turn = panel.getByTestId('assistant-turn');
    await expect(turn).toHaveCount(1);
    await expect(panel.getByTestId('assistant-stop')).toBeVisible();
    // The answer is drawn while it is written, before the stream ends.
    await expect(turn.getByTestId('assistant-answer')).toBeVisible({ timeout: 120_000 });
    await expect(panel.getByTestId('assistant-stop')).toBeVisible();

    await expect(turn.getByTestId('assistant-times')).toBeVisible({ timeout: 180_000 });
    await expect(turn.getByTestId('assistant-status')).toContainText(/Answered in/);
    const source = turn.getByTestId('assistant-source').first();
    await expect(source).toContainText(/\S+ › \S+/);
    await expect(turn.getByTestId('assistant-thinking')).toHaveCount(1);
    await expect(turn.getByTestId('assistant-thought')).toBeHidden();
    await expect(panel.getByTestId('assistant-context-last')).toContainText(
        /used [\d,]+ of [\d,]+ tokens/,
    );
    await expect(panel.getByRole('button', { name: 'Ask', exact: true })).toBeVisible();

    await page.getByRole('navigation', { name: 'Areas' }).getByRole('link').nth(1).click();
    await expect(page).not.toHaveURL(/\/$/);
    await expect(panel.getByTestId('assistant-turn')).toHaveCount(1);
    await expect(panel.getByTestId('assistant-answer')).toBeVisible();

    await panel.getByTestId('assistant-new').click();
    await expect(panel.getByTestId('assistant-turn')).toHaveCount(0);

    // The server keeps the conversation: a page that was loaded again lists it and restores it.
    await page.reload();
    await page.getByTestId('assistant-toggle').click();
    await expect(panel.getByTestId('assistant-turn')).toHaveCount(0);
    await panel.getByTestId('assistant-conversations').click();
    const kept = panel
        .getByTestId('assistant-list-item')
        .filter({ hasText: 'How do I list the currencies?' });
    await expect(kept.first()).toBeVisible();
    const before = await kept.count();
    await kept.first().getByTestId('assistant-list-open').click();
    const restored = panel.getByTestId('assistant-turn');
    await expect(restored).toHaveCount(1);
    await expect(restored.getByTestId('assistant-status')).toContainText(/Answered in/);
    await expect(restored.getByTestId('assistant-source').first()).toContainText(/\S+ › \S+/);
    await expect(panel.getByTestId('assistant-context-last')).toContainText(
        /used [\d,]+ of [\d,]+ tokens/,
    );

    await panel.getByTestId('assistant-conversations').click();
    await kept.first().getByTestId('assistant-list-delete').click();
    await expect(kept).toHaveCount(before - 1);
    await panel.getByTestId('assistant-conversations').click();
    await expect(panel.getByTestId('assistant-turn')).toHaveCount(0);
});

/**
 * A person may stop an answer and ask at once. The server frees a person's
 * place a moment after the browser closes the stream, so the panel waits for
 * it and the next question is answered, not refused.
 */
test('a question asked straight after a stop is answered', async ({ page }) => {
    test.setTimeout(240_000);
    await page.goto('/');
    await page.getByTestId('assistant-toggle').click();
    const panel = page.getByTestId('assistant-panel');
    const box = panel.getByRole('textbox', { name: 'Ask the assistant' });
    await box.fill('How do I give a person a role?');
    await box.press('Enter');
    await expect(panel.getByTestId('assistant-answer')).toBeVisible({ timeout: 120_000 });
    await panel.getByTestId('assistant-stop').click();
    await expect(panel.getByTestId('assistant-status').first()).toHaveText('Stopped.');

    await box.fill('How do I list the currencies?');
    await box.press('Enter');
    const second = panel.getByTestId('assistant-turn').nth(1);
    await expect(second.getByTestId('assistant-times')).toBeVisible({ timeout: 180_000 });
    await expect(panel.getByTestId('assistant-failure')).toHaveCount(0);
});
