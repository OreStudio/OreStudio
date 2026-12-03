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
 */

/**
 * What a run's outcome is called.
 *
 * A run states one of three outcomes, and every screen that draws a run states
 * them the same way: the coverage list draws the newest run's outcome beside its
 * count, and a dataset's page draws the outcome of each run it holds. The store
 * names them in one place and the screens translate them in one place, so a third
 * outcome added to the store is added here and nowhere else.
 */
export function outcomeLabel(
    t: (key: string, values?: Record<string, string>) => string,
    outcome: string,
): string {
    if (outcome === 'failed') {
        return t('dq.dataset.outcome.failed');
    }
    if (outcome === 'published_with_warnings') {
        return t('dq.dataset.outcome.warnings');
    }
    if (outcome === 'published') {
        return t('dq.dataset.outcome.published');
    }
    // A code the store adds and this screen does not know is named as unknown:
    // calling it published would be a claim about a run nobody has read.
    return t('dq.dataset.outcome.unknown', { outcome });
}

/**
 * The colour a run's outcome wears.
 *
 * An outcome is one of three states and a screen reads it at a glance, so it is an
 * emblem and not a word: a published run is green, a run that warned is amber, and
 * a failed run is red. The tones are the same three the badges use, so an outcome
 * and a state read alike wherever they meet.
 */
export type OutcomeTone = 'up' | 'warn' | 'down';

export function outcomeTone(outcome: string): OutcomeTone {
    if (outcome === 'failed') {
        return 'down';
    }
    if (outcome === 'published') {
        return 'up';
    }
    // Amber is the catalogue's tone for a word with no definition, and an
    // outcome nobody has read is exactly that.
    return 'warn';
}
