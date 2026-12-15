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
 */

import { useQuery } from '@tanstack/react-query';
import { useState, type ReactNode } from 'react';
import { api, type DerivedIrCell, type DerivedIrProjection } from '../api/client.js';
import { useTranslation } from '../i18n/Provider.js';
import { Fact } from '../ui/Primitives.js';

const FIELD = 'marketdata.projection';

/** The currency of a derived swaption series, and the cell a quote of it names. */
export interface ProjectionTarget {
    readonly ccy: string;
    readonly expiry: string;
    readonly term: string;
}

/**
 * What a derived swaption URI names: `oresmd://ir/USD?...&expiry=1Y&term=5Y`.
 * A series names only its currency; a quote names its cell too.
 */
export function projectionTarget(uri: string): ProjectionTarget | undefined {
    const match = /^oresmd:\/\/ir\/([A-Z]{3})\?(.*)$/.exec(uri);
    if (match === null) return undefined;
    const query = new URLSearchParams(match[2]);
    if (query.get('instrument') !== 'swaption') return undefined;
    return {
        ccy: match[1] ?? '',
        expiry: query.get('expiry') ?? '',
        term: query.get('term') ?? '',
    };
}

/** A volatility in the series' unit a year, in basis points. */
export function bp(value: number): string {
    return (value * 10000).toFixed(1);
}

/** The cell of a projection at an expiry and a term, if the derivation stated it. */
export function cellAt(
    projection: DerivedIrProjection,
    expiry: string,
    term: string,
): DerivedIrCell | undefined {
    return projection.cells.find((cell) => cell.expiry === expiry && cell.term === term);
}

/**
 * How a derived swaption surface was made, beside its quotes: the cube as an
 * expiry by term grid of risk-neutral at-the-money volatilities, the chain of
 * the selected cell from the history window to its ladder, the refused cells
 * and the co-terminal residuals. Every number comes from the derivation run
 * again on the history, so the view cannot disagree with the quotes; a day
 * before the newest replays the surface as it stood then.
 */
export function ProjectionPanel({ target }: { readonly target: ProjectionTarget }): ReactNode {
    const { t } = useTranslation();
    const [asOf, setAsOf] = useState('');
    const [picked, setPicked] = useState<{ expiry: string; term: string } | undefined>(
        target.expiry === '' ? undefined : { expiry: target.expiry, term: target.term },
    );
    const read = useQuery({
        queryKey: ['derived-ir-projection', target.ccy, asOf],
        queryFn: () => api.derivedIrProjection(target.ccy, asOf),
    });
    return (
        <section className="card space-y-4 p-6" aria-label={t(`${FIELD}.title`)}>
            <div className="flex flex-wrap items-baseline justify-between gap-3">
                <h2 className="text-sm font-medium">{t(`${FIELD}.title`)}</h2>
                <label className="flex items-center gap-2 text-xs text-ink-muted">
                    {t(`${FIELD}.asOf`)}
                    <input
                        type="date"
                        className="rounded-control border border-line bg-surface px-2 py-1 text-xs"
                        value={asOf}
                        onChange={(event) => setAsOf(event.target.value)}
                    />
                </label>
            </div>
            {read.isPending ? (
                <p className="text-sm text-ink-muted">{t(`${FIELD}.loading`)}</p>
            ) : read.isError ? (
                <p className="text-sm text-ink-muted">{t(`${FIELD}.unread`)}</p>
            ) : (
                <ProjectionBody projection={read.data} picked={picked} pick={setPicked} />
            )}
        </section>
    );
}

export function ProjectionBody({
    projection,
    picked,
    pick,
}: {
    readonly projection: DerivedIrProjection;
    readonly picked: { expiry: string; term: string } | undefined;
    readonly pick: (cell: { expiry: string; term: string }) => void;
}): ReactNode {
    const { t } = useTranslation();
    if (!projection.success) {
        return (
            <p className="text-sm text-warn">
                {t(`${FIELD}.refused`, { reason: projection.message })}
            </p>
        );
    }
    const selected =
        picked === undefined ? undefined : cellAt(projection, picked.expiry, picked.term);
    return (
        <div className="space-y-4">
            <dl className="grid gap-x-6 gap-y-2 sm:grid-cols-4">
                <Fact label={t(`${FIELD}.statedAt`)} value={projection.as_of} />
                <Fact label={t(`${FIELD}.version`)} value={String(projection.method_version)} />
                <Fact label={t(`${FIELD}.model`)} value={projection.model} />
                <Fact
                    label={t(`${FIELD}.meanReversion`)}
                    value={projection.mean_reversion.toFixed(3)}
                />
            </dl>

            <div className="overflow-x-auto">
                <table className="text-xs tabular-nums" aria-label={t(`${FIELD}.grid`)}>
                    <caption className="pb-2 text-left text-ink-muted">
                        {t(`${FIELD}.grid`)}
                    </caption>
                    <thead>
                        <tr>
                            <th className="px-2 py-1 text-left">{t(`${FIELD}.expiryByTerm`)}</th>
                            {projection.terms.map((term) => (
                                <th key={term} className="px-2 py-1 text-right">
                                    {term}
                                </th>
                            ))}
                        </tr>
                    </thead>
                    <tbody>
                        {projection.expiries.map((expiry) => (
                            <tr key={expiry}>
                                <th className="px-2 py-1 text-left">{expiry}</th>
                                {projection.terms.map((term) => {
                                    const cell = cellAt(projection, expiry, term);
                                    const isPicked =
                                        picked?.expiry === expiry && picked.term === term;
                                    return (
                                        <td key={term} className="px-1 py-0.5 text-right">
                                            {cell === undefined ? (
                                                <span
                                                    className="px-1 text-ink-faint"
                                                    title={t(`${FIELD}.refusedCell`)}
                                                >
                                                    —
                                                </span>
                                            ) : (
                                                <button
                                                    type="button"
                                                    className={`rounded px-1 ${isPicked ? 'bg-accent/20 text-accent' : 'hover:bg-line'}`}
                                                    aria-pressed={isPicked}
                                                    title={t(`${FIELD}.gap`, {
                                                        level: bp(cell.atm),
                                                        implied: bp(cell.implied_atm),
                                                    })}
                                                    onClick={() => pick({ expiry, term })}
                                                >
                                                    {bp(cell.implied_atm)}
                                                </button>
                                            )}
                                        </td>
                                    );
                                })}
                            </tr>
                        ))}
                    </tbody>
                </table>
            </div>

            {selected === undefined ? (
                <p className="text-sm text-ink-muted">{t(`${FIELD}.pick`)}</p>
            ) : (
                <CellChain cell={selected} version={projection.method_version} />
            )}

            {projection.refusals.length > 0 && (
                <div>
                    <h3 className="text-xs font-semibold tracking-wide uppercase">
                        {t(`${FIELD}.refusals`)}
                    </h3>
                    <ul className="list-disc pl-5 text-sm text-ink-muted">
                        {projection.refusals.map((refusal) => (
                            <li key={refusal}>{refusal}</li>
                        ))}
                    </ul>
                </div>
            )}

            {projection.co_terminals.length > 0 && (
                <table className="text-xs tabular-nums" aria-label={t(`${FIELD}.coTerminals`)}>
                    <caption className="pb-2 text-left text-ink-muted">
                        {t(`${FIELD}.coTerminals`)}
                    </caption>
                    <tbody>
                        {projection.co_terminals.map((triple) => (
                            <tr key={`${triple.expiry}x${triple.term}`}>
                                <td className="px-2 py-0.5">
                                    {t(`${FIELD}.triple`, {
                                        long: `${triple.expiry}×${triple.term}`,
                                        first: `${triple.expiry}×${triple.first_term}`,
                                        second: `${triple.second_expiry}×${triple.second_term}`,
                                    })}
                                </td>
                                <td className="px-2 py-0.5 text-right">{bp(triple.residual)}</td>
                            </tr>
                        ))}
                    </tbody>
                </table>
            )}
        </div>
    );
}

/** One cell's chain, in the order the derivation takes its steps. */
function CellChain({
    cell,
    version,
}: {
    readonly cell: DerivedIrCell;
    readonly version: number;
}): ReactNode {
    const { t } = useTranslation();
    return (
        <div className="space-y-3 rounded-md border border-line p-4">
            <h3 className="text-xs font-semibold tracking-wide uppercase">
                {t(`${FIELD}.chain`, { cell: `${cell.expiry}×${cell.term}` })}
            </h3>
            <ol className="grid gap-x-6 gap-y-2 text-sm sm:grid-cols-2">
                <Step label={t(`${FIELD}.steps.window`)} value={String(cell.window)} />
                <Step label={t(`${FIELD}.steps.level`)} value={bp(cell.level)} />
                <Step
                    label={t(`${FIELD}.steps.factor`)}
                    value={cell.level === 0 ? '—' : cell.expiry_factor.toFixed(4)}
                />
                <Step label={t(`${FIELD}.steps.atm`)} value={bp(cell.atm)} />
                <Step
                    label={t(`${FIELD}.steps.premium`, { version })}
                    value={`${(cell.risk_premium * 100).toFixed(1)}%`}
                />
                <Step label={t(`${FIELD}.steps.implied`)} value={bp(cell.implied_atm)} />
                <Step
                    label={t(`${FIELD}.steps.sabr`)}
                    value={`α ${bp(cell.alpha)} · ρ ${cell.rho.toFixed(2)} · ν ${cell.nu.toFixed(2)}`}
                />
            </ol>
            <table className="text-xs tabular-nums" aria-label={t(`${FIELD}.smile`)}>
                <caption className="pb-1 text-left text-ink-muted">{t(`${FIELD}.smile`)}</caption>
                <tbody>
                    <tr>
                        {cell.quotes.map((quote) => (
                            <th key={quote.strike} className="px-2 text-right">
                                {quote.strike}
                            </th>
                        ))}
                    </tr>
                    <tr>
                        {cell.quotes.map((quote) => (
                            <td key={quote.strike} className="px-2 text-right">
                                {bp(quote.volatility)}
                            </td>
                        ))}
                    </tr>
                </tbody>
            </table>
        </div>
    );
}

function Step({ label, value }: { readonly label: string; readonly value: string }): ReactNode {
    return (
        <li className="flex justify-between gap-3">
            <span className="text-ink-muted">{label}</span>
            <span className="tabular-nums">{value}</span>
        </li>
    );
}
