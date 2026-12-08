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

import type { ReactNode } from 'react';
import { Link } from 'react-router';
import type { ProducedHealth } from '../api/client.js';
import { useTranslation } from '../i18n/Provider.js';
import { Tag } from '../ui/Primitives.js';
import { HEALTHS, HEALTH_SWATCH, HEALTH_TONE, type HealthCounts } from './listHealth.js';

const FIELD = 'marketdata.health';

export function sumOf(counts: HealthCounts): number {
    return counts.green + counts.amber + counts.red + counts.none;
}

/** The health a set of objects has as a whole: its worst, and none when nothing is graded. */
export function worstOf(counts: HealthCounts): ProducedHealth {
    if (counts.red > 0) return 'red';
    if (counts.amber > 0) return 'amber';
    return counts.green > 0 ? 'green' : 'none';
}

const RING_RADIUS = 15.915;

/** One set of objects as a ring of its healths, with its worst health named. */
export function Ring({
    name,
    to,
    counts,
    children,
}: {
    readonly name: string;
    /** Where the name leads: the tab or the list of the set. A set with none is not a link. */
    readonly to?: string | undefined;
    readonly counts: HealthCounts;
    readonly children: ReactNode;
}): ReactNode {
    const { t, plural } = useTranslation();
    const total = sumOf(counts);
    const worst = worstOf(counts);
    let before = 0;
    return (
        <div className="space-y-3 rounded-md border border-line px-4 py-3">
            <div className="flex items-baseline justify-between gap-3">
                <h2 className="text-sm font-medium">
                    {to === undefined ? (
                        name
                    ) : (
                        <Link to={to} className="text-accent hover:text-accent-bright">
                            {name}
                        </Link>
                    )}
                </h2>
                <Tag tone={HEALTH_TONE[worst]}>{t(`${FIELD}.grade.${worst}`)}</Tag>
            </div>
            <div className="flex items-center gap-4">
                <svg
                    viewBox="0 0 42 42"
                    role="img"
                    aria-label={t(`${FIELD}.ringLabel`, { name, ...counts })}
                    className="h-20 w-20 shrink-0"
                >
                    {total > 0 &&
                        HEALTHS.map((one) => {
                            const share = (counts[one] / total) * 100;
                            const offset = 25 - before;
                            before += share;
                            return share === 0 ? null : (
                                <circle
                                    key={one}
                                    cx="21"
                                    cy="21"
                                    r={RING_RADIUS}
                                    fill="none"
                                    stroke="currentColor"
                                    strokeWidth="5"
                                    strokeDasharray={`${share.toFixed(3)} ${(100 - share).toFixed(3)}`}
                                    strokeDashoffset={offset.toFixed(3)}
                                    className={HEALTH_SWATCH[one]}
                                />
                            );
                        })}
                </svg>
                <div className="space-y-2">
                    <div className="text-lg tabular-nums">
                        {plural(`${FIELD}.objectCount`, total)}
                    </div>
                    {children}
                </div>
            </div>
        </div>
    );
}

/**
 * The counts of one set by health, with a health that has no object left out.
 * Each count is a link where the set has a place that lists that health.
 */
export function CountLine({
    counts,
    to,
}: {
    readonly counts: HealthCounts;
    readonly to?: (health: ProducedHealth) => string;
}): ReactNode {
    const { t } = useTranslation();
    const stated = HEALTHS.filter((one) => counts[one] > 0);
    if (stated.length === 0) {
        return <div className="text-xs text-ink-faint">{t(`${FIELD}.noneInUse`)}</div>;
    }
    return (
        <div className="flex flex-wrap gap-x-3 text-xs tabular-nums">
            {stated.map((one) =>
                to === undefined ? (
                    <span key={one} className={HEALTH_SWATCH[one]}>
                        {t(`${FIELD}.count.${one}`, { count: counts[one] })}
                    </span>
                ) : (
                    <Link
                        key={one}
                        to={to(one)}
                        className={`${HEALTH_SWATCH[one]} hover:underline`}
                    >
                        {t(`${FIELD}.count.${one}`, { count: counts[one] })}
                    </Link>
                ),
            )}
        </div>
    );
}
