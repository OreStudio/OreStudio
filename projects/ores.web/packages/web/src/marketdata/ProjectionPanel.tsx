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
import { quotes, type Quote } from '../api/quotes.js';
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

/** The provider the derived quotes are published under, which is not a vendor. */
const DERIVED_PROVIDER = 'orestudio';

/** Each vendor's ATM normal volatility, by provider and then by `expiry×term`. */
export type VendorAtms = ReadonlyMap<string, ReadonlyMap<string, number>>;

function cellKey(expiry: string, term: string): string {
    return `${expiry}×${term}`;
}

/**
 * The newest ATM quote of each vendor for each swaption cell of a currency, read
 * from the quote board. The derived quotes are left out, so the map holds only
 * the market the derivation is set against.
 */
export function vendorAtms(board: readonly Quote[], ccy: string): VendorAtms {
    const out = new Map<string, Map<string, number>>();
    const seenAt = new Map<string, string>();
    for (const quote of board) {
        if (quote.provider === DERIVED_PROVIDER) continue;
        const target = projectionTarget(quote.uri);
        if (target?.ccy !== ccy || target.expiry === '' || target.term === '') continue;
        const query = new URLSearchParams(quote.uri.slice(quote.uri.indexOf('?') + 1));
        if (query.get('quote') !== 'rate_nvol' || query.get('dimension') !== 'ATM') continue;
        const value = Number(quote.value);
        if (!Number.isFinite(value)) continue;
        const key = cellKey(target.expiry, target.term);
        // A provider on two feeds quotes one cell twice; the newer quote stands.
        const seen = seenAt.get(`${quote.provider} ${key}`);
        if (seen !== undefined && seen > quote.at) continue;
        seenAt.set(`${quote.provider} ${key}`, quote.at);
        const cells = out.get(quote.provider) ?? new Map<string, number>();
        cells.set(key, value);
        out.set(quote.provider, cells);
    }
    return out;
}

/** A difference of two volatilities in basis points, signed. */
export function signedBp(value: number): string {
    const text = bp(Math.abs(value));
    if (Number(text) === 0) return text;
    return value < 0 ? `−${text}` : `+${text}`;
}

/**
 * The mean of the derived risk-neutral ATM less a vendor's ATM, over the cells
 * both state.
 */
export function meanGap(
    projection: DerivedIrProjection,
    vendor: ReadonlyMap<string, number>,
): { readonly cells: number; readonly mean: number } {
    let cells = 0;
    let total = 0;
    for (const cell of projection.cells) {
        const quoted = vendor.get(cellKey(cell.expiry, cell.term));
        if (quoted === undefined) continue;
        cells += 1;
        total += cell.implied_atm - quoted;
    }
    return { cells, mean: cells === 0 ? 0 : total / cells };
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
    const [compare, setCompare] = useState('');
    const read = useQuery({
        queryKey: ['derived-ir-projection', target.ccy, asOf],
        queryFn: () => api.derivedIrProjection(target.ccy, asOf),
    });
    // The board holds the vendors' newest quotes, so it is set only against the newest day.
    const board = useQuery({
        queryKey: ['projection-quote-board'],
        queryFn: () => quotes.board(0),
        staleTime: 30_000,
        enabled: asOf === '' && read.data?.success === true,
    });
    const vendors =
        asOf === '' && board.data !== undefined
            ? vendorAtms(board.data.quotes, target.ccy)
            : undefined;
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
                <ProjectionBody
                    projection={read.data}
                    picked={picked}
                    pick={setPicked}
                    vendors={vendors}
                    compare={compare}
                    onCompare={setCompare}
                    replayed={asOf !== ''}
                />
            )}
        </section>
    );
}

export function ProjectionBody({
    projection,
    picked,
    pick,
    vendors,
    compare = '',
    onCompare = () => undefined,
    replayed = false,
}: {
    readonly projection: DerivedIrProjection;
    readonly picked: { expiry: string; term: string } | undefined;
    readonly pick: (cell: { expiry: string; term: string }) => void;
    /** The vendors' ATM quotes; none while they are read, or when the day is replayed. */
    readonly vendors?: VendorAtms | undefined;
    /** The vendor the grid states the difference to; empty states the derived ATM. */
    readonly compare?: string;
    readonly onCompare?: (provider: string) => void;
    readonly replayed?: boolean;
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
    const providers = vendors === undefined ? [] : [...vendors.keys()].sort();
    const against = vendors?.get(compare);
    const chosen = against === undefined ? '' : compare;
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

            <VendorComparison
                projection={projection}
                vendors={vendors}
                providers={providers}
                compare={chosen}
                onCompare={onCompare}
                replayed={replayed}
            />

            <div className="overflow-x-auto">
                <table className="text-xs tabular-nums" aria-label={t(`${FIELD}.grid`)}>
                    <caption className="pb-2 text-left text-ink-muted">
                        {against === undefined
                            ? t(`${FIELD}.grid`)
                            : t(`${FIELD}.vendors.gridGap`, { vendor: compare })}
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
                                    const quoted = against?.get(cellKey(expiry, term));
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
                                                    {against === undefined
                                                        ? bp(cell.implied_atm)
                                                        : quoted === undefined
                                                          ? '·'
                                                          : signedBp(cell.implied_atm - quoted)}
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
                <CellChain
                    cell={selected}
                    version={projection.method_version}
                    vendors={providers.flatMap((provider) => {
                        const quoted = vendors
                            ?.get(provider)
                            ?.get(cellKey(selected.expiry, selected.term));
                        return quoted === undefined ? [] : [{ provider, quoted }];
                    })}
                />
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

/**
 * Each vendor's mean difference to the derived ATM, and the choice of the vendor
 * the grid states the difference to. A replayed day is not set against the
 * vendors, since the board holds only their newest quotes.
 */
function VendorComparison({
    projection,
    vendors,
    providers,
    compare,
    onCompare,
    replayed,
}: {
    readonly projection: DerivedIrProjection;
    readonly vendors: VendorAtms | undefined;
    readonly providers: readonly string[];
    readonly compare: string;
    readonly onCompare: (provider: string) => void;
    readonly replayed: boolean;
}): ReactNode {
    const { t } = useTranslation();
    if (replayed) return <p className="text-xs text-ink-muted">{t(`${FIELD}.vendors.replayed`)}</p>;
    if (vendors === undefined) return null;
    if (providers.length === 0)
        return <p className="text-xs text-ink-muted">{t(`${FIELD}.vendors.none`)}</p>;
    return (
        <div className="space-y-2">
            <table className="text-xs tabular-nums" aria-label={t(`${FIELD}.vendors.title`)}>
                <caption className="pb-1 text-left text-ink-muted">
                    {t(`${FIELD}.vendors.title`)}
                </caption>
                <tbody>
                    {providers.map((provider) => {
                        const gap = meanGap(projection, vendors.get(provider) ?? new Map());
                        return (
                            <tr key={provider}>
                                <th className="px-2 py-0.5 text-left">{provider}</th>
                                <td className="px-2 py-0.5 text-right">
                                    {gap.cells === 0 ? '—' : signedBp(gap.mean)}
                                </td>
                                <td className="px-2 py-0.5 text-ink-muted">
                                    {t(`${FIELD}.vendors.cells`, { count: gap.cells })}
                                </td>
                            </tr>
                        );
                    })}
                </tbody>
            </table>
            <label className="flex items-center gap-2 text-xs text-ink-muted">
                {t(`${FIELD}.vendors.show`)}
                <select
                    className="rounded-control border border-line bg-surface px-2 py-1 text-xs"
                    value={compare}
                    onChange={(event) => onCompare(event.target.value)}
                >
                    <option value="">{t(`${FIELD}.vendors.derived`)}</option>
                    {providers.map((provider) => (
                        <option key={provider} value={provider}>
                            {t(`${FIELD}.vendors.gapTo`, { vendor: provider })}
                        </option>
                    ))}
                </select>
            </label>
        </div>
    );
}

/** One cell's chain, in the order the derivation takes its steps. */
function CellChain({
    cell,
    version,
    vendors,
}: {
    readonly cell: DerivedIrCell;
    readonly version: number;
    readonly vendors: readonly { readonly provider: string; readonly quoted: number }[];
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
            {vendors.length > 0 && (
                <ul className="grid gap-x-6 gap-y-1 text-sm sm:grid-cols-2">
                    {vendors.map(({ provider, quoted }) => (
                        <Step
                            key={provider}
                            label={t(`${FIELD}.vendors.atm`, { vendor: provider })}
                            value={`${bp(quoted)} (${signedBp(cell.implied_atm - quoted)})`}
                        />
                    ))}
                </ul>
            )}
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
