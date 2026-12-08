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
import type { FixingSeriesSource } from '../api/client.js';
import { useTranslation } from '../i18n/Provider.js';
import { fixingSeriesPath } from '../shell/paths.js';
import { methodOf } from './derivationKind.js';

const FIELD = 'marketdata.seriesSources';

/**
 * What a series was made from: one step of the trace of a quote.
 *
 * A derived series lists the series its last set of points read, each as the
 * way to its own page, so a person follows a quote back one step at a time. A
 * series that arrives ends the trace, and its feeds are below it on the page.
 */
export function SeriesSources({
    sources,
    asOf,
    derived,
    read,
}: {
    readonly sources: readonly FixingSeriesSource[];
    /** The instant of the set of points the sources are read for. */
    readonly asOf: string | null;
    /** Whether the series is made by a derivation and does not arrive. */
    readonly derived: boolean;
    /** False when the read of the sources failed, so no list is not an answer. */
    readonly read: boolean;
}): ReactNode {
    const { t, plural } = useTranslation();
    return (
        <section className="card space-y-3 p-6">
            <h2 className="text-sm font-medium">{t(`${FIELD}.title`)}</h2>
            {!read ? (
                <p className="text-sm text-ink-muted">{t(`${FIELD}.unread`)}</p>
            ) : sources.length === 0 ? (
                <p className="text-sm text-ink-muted">
                    {t(derived ? `${FIELD}.none` : `${FIELD}.arrives`)}
                </p>
            ) : (
                <>
                    <p className="text-sm text-ink-muted">
                        {asOf === null ? t(`${FIELD}.lead`) : t(`${FIELD}.leadAt`, { at: asOf })}
                    </p>
                    <ul className="divide-y divide-line rounded-md border border-line">
                        {sources.map((source) => (
                            <li
                                key={source.series_id}
                                className="flex flex-wrap items-baseline gap-x-4 gap-y-1 px-3 py-2 text-sm"
                            >
                                {source.oresmd_uri === '' ? (
                                    <span className="font-mono text-xs">{source.series_id}</span>
                                ) : (
                                    <Link
                                        to={fixingSeriesPath(
                                            source.oresmd_uri,
                                            undefined,
                                            source.provider_code,
                                        )}
                                        className="break-all font-mono text-xs text-accent hover:text-accent-bright"
                                    >
                                        {source.oresmd_uri}
                                    </Link>
                                )}
                                <span className="text-ink-muted">{source.provider_code}</span>
                                <span className="text-xs text-ink-muted">
                                    {source.derivation_kind === 'OBSERVED'
                                        ? t('marketdata.fixingSeries.observed')
                                        : methodOf(source.derivation_kind)}
                                </span>
                                <span className="text-xs tabular-nums text-ink-muted">
                                    {plural(`${FIELD}.points`, source.points)}
                                </span>
                            </li>
                        ))}
                    </ul>
                </>
            )}
        </section>
    );
}
