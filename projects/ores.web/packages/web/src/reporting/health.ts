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

import type { ReportHealthTally, ReportHealthWord } from '@ores/wire-protocol/browser';

/** The translation key of each health word. */
export const HEALTH_KEY: Readonly<Record<ReportHealthWord, string>> = {
    failed: 'reporting.health.failed',
    'completed with errors': 'reporting.health.completedWithErrors',
    running: 'reporting.health.running',
    'never run': 'reporting.health.neverRun',
    'completed clean': 'reporting.health.completedClean',
};

/** How many reports sit at one health word; the empty word is a state with no word yet. */
export function healthCount(tally: ReportHealthTally, word: ReportHealthWord | ''): number {
    return tally.counts.find((entry) => entry.health === word)?.count ?? 0;
}
