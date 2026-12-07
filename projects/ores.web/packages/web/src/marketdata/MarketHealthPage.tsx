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
import { useQuery } from '@tanstack/react-query';
import { Link, useSearchParams } from 'react-router';
import {
    api,
    type ProducedAssetClass,
    type ProducedHealth,
    type ProducedKind,
    type ProducedObject,
    type ProducedObjects,
    type ProducedRef,
} from '../api/client.js';
import { useTranslation } from '../i18n/Provider.js';
import { ReadFailure } from '../operations/GridJobs.js';
import { AreaTrail } from '../shell/AreaTrail.js';
import {
    PATHS,
    publishedCurvePath,
    publishedIrSurfacePath,
    publishedSurfacePath,
} from '../shell/paths.js';
import { Button, Notice, PageHeader, Tag } from '../ui/Primitives.js';

const FIELD = 'marketdata.health';

/** The most objects the screen lists, which is one page of the read. */
export const MARKET_HEALTH_ROWS = 100;

/** The key the health of the market is cached under, for the health the address names. */
export function marketHealthKey(health: ProducedHealth | ''): readonly string[] {
    return ['produced-objects', 'market-health', health];
}

/** The healths in the order a ring draws them and a line states them. */
const HEALTHS: readonly ProducedHealth[] = ['green', 'amber', 'red', 'none'];

const ASSET_CLASSES: readonly ProducedAssetClass[] = ['fx', 'rates'];

/** The kinds of each asset class, and the list that holds each kind. */
const KINDS: Readonly<Record<ProducedAssetClass, readonly ProducedKind[]>> = {
    fx: ['fx_forward', 'fx_vol_surface'],
    rates: ['curve', 'ir_vol_surface'],
};

const LIST_OF: Readonly<Record<ProducedKind, string>> = {
    curve: PATHS.publishedCurves,
    fx_forward: PATHS.fxForwards,
    fx_vol_surface: PATHS.publishedSurfaces,
    ir_vol_surface: PATHS.publishedIrSurfaces,
};

const SWATCH: Readonly<Record<ProducedHealth, string>> = {
    green: 'text-up',
    amber: 'text-warn',
    red: 'text-down',
    none: 'text-ink-faint',
};

const TONE: Readonly<Record<ProducedHealth, 'up' | 'warn' | 'down' | 'muted'>> = {
    green: 'up',
    amber: 'warn',
    red: 'down',
    none: 'muted',
};

type Counts = Readonly<Record<ProducedHealth, number>>;

/** The counts of the objects one test selects, by health. */
function countsOf(
    view: ProducedObjects,
    selects: (entry: ProducedObjects['healthCounts'][number]) => boolean,
): Counts {
    const counts = { green: 0, amber: 0, red: 0, none: 0 };
    for (const entry of view.healthCounts) {
        if (selects(entry)) counts[entry.health] += entry.count;
    }
    return counts;
}

function sumOf(counts: Counts): number {
    return counts.green + counts.amber + counts.red + counts.none;
}

/** The health a set of objects has as a whole: its worst, and none when nothing is graded. */
function worstOf(counts: Counts): ProducedHealth {
    if (counts.red > 0) return 'red';
    if (counts.amber > 0) return 'amber';
    return counts.green > 0 ? 'green' : 'none';
}

/** The health the address names, or none of them for the objects to open. */
function healthOf(text: string | null): ProducedHealth | '' {
    return HEALTHS.find((one) => one === text) ?? '';
}

/** The page of one produced object. */
function pathOf(object: ProducedObject): string {
    switch (object.kind) {
        case 'curve':
            return publishedCurvePath(object.name, object.partyId);
        case 'fx_forward':
            return `${PATHS.fxForwards}?pair=${encodeURIComponent(object.name)}`;
        case 'fx_vol_surface':
            return publishedSurfacePath(object.subjectId, object.asOf);
        case 'ir_vol_surface':
            return publishedIrSurfacePath(object.subjectId, object.asOf);
    }
}

/**
 * The page of an object another names, when the name is enough to open it. A
 * surface is addressed by its as-of, which a name does not hold.
 */
function pathOfRef(ref: ProducedRef): string | undefined {
    if (ref.kind === 'curve') return publishedCurvePath(ref.name, ref.partyId);
    if (ref.kind === 'fx_forward')
        return `${PATHS.fxForwards}?pair=${encodeURIComponent(ref.name)}`;
    return undefined;
}

/**
 * Whether the curves, the ladders and the surfaces in use can be trusted.
 *
 * The counts, the grades and the sources of a fault are the server's own, so
 * this screen grades nothing: it adds the counts it was given and draws them.
 * The health the address names selects the objects listed, so a reader can
 * send the view.
 */
export function MarketHealthPage(): ReactNode {
    const { t } = useTranslation();
    const [params] = useSearchParams();
    const health = healthOf(params.get('health'));
    const read = useQuery({
        queryKey: marketHealthKey(health),
        queryFn: () =>
            api.producedObjects({
                ...(health === '' ? {} : { health }),
                limit: MARKET_HEALTH_ROWS,
            }),
        meta: { quiet: true },
    });

    return (
        <div className="space-y-6">
            <div>
                <AreaTrail area="marketdata" screen={t(`${FIELD}.title`)} />
                <PageHeader
                    title={t(`${FIELD}.title`)}
                    description={t(`${FIELD}.lead`)}
                    actions={
                        <div className="flex items-center gap-4">
                            <Link
                                to={PATHS.marketReadiness}
                                className="text-sm text-accent hover:text-accent-bright"
                            >
                                {t('marketdata.readiness.title')}
                            </Link>
                            <Button
                                icon="refresh"
                                pending={read.isFetching}
                                onClick={() => void read.refetch()}
                            >
                                {t(`${FIELD}.refresh`)}
                            </Button>
                        </div>
                    }
                />
            </div>
            {read.isPending ? (
                <p className="text-sm text-ink-muted">{t('common.loading')}</p>
            ) : read.isError ? (
                <ReadFailure error={read.error} onRetry={() => void read.refetch()} />
            ) : (
                <Health view={read.data} health={health} />
            )}
        </div>
    );
}

/** The health of the market, once the server has answered. */
function Health({
    view,
    health,
}: {
    readonly view: ProducedObjects;
    readonly health: ProducedHealth | '';
}): ReactNode {
    const { t } = useTranslation();
    const all = countsOf(view, () => true);
    if (sumOf(all) === 0) {
        return <Notice tone="info">{t(`${FIELD}.empty`)}</Notice>;
    }
    return (
        <div className="space-y-8">
            <section className="space-y-3">
                <div className="grid gap-4 md:grid-cols-3">
                    <Ring name={t(`${FIELD}.all`)} counts={all}>
                        <CountLine counts={all} to={(one) => `?health=${one}`} />
                    </Ring>
                    {ASSET_CLASSES.map((assetClass) => (
                        <Ring
                            key={assetClass}
                            name={t(`${FIELD}.assetClass.${assetClass}`)}
                            counts={countsOf(view, (entry) => entry.assetClass === assetClass)}
                        >
                            <ul className="space-y-1">
                                {KINDS[assetClass].map((kind) => (
                                    <li key={kind} className="text-xs">
                                        <Link
                                            to={LIST_OF[kind]}
                                            className="text-accent hover:text-accent-bright"
                                        >
                                            {t(`${FIELD}.kinds.${kind}`)}
                                        </Link>
                                        <CountLine
                                            counts={countsOf(view, (entry) => entry.kind === kind)}
                                            to={(one) => `${LIST_OF[kind]}?health=${one}`}
                                        />
                                    </li>
                                ))}
                            </ul>
                        </Ring>
                    ))}
                </div>
                <p className="text-xs text-ink-faint">{t(`${FIELD}.countsHint`)}</p>
            </section>
            <Measures view={view} />
            <Objects view={view} health={health} counts={all} />
        </div>
    );
}

const RING_RADIUS = 15.915;

/** One set of objects as a ring of its healths, with its worst health named. */
function Ring({
    name,
    counts,
    children,
}: {
    readonly name: string;
    readonly counts: Counts;
    readonly children: ReactNode;
}): ReactNode {
    const { t, plural } = useTranslation();
    const total = sumOf(counts);
    const worst = worstOf(counts);
    let before = 0;
    return (
        <div className="space-y-3 rounded-md border border-line px-4 py-3">
            <div className="flex items-baseline justify-between gap-3">
                <h2 className="text-sm font-medium">{name}</h2>
                <Tag tone={TONE[worst]}>{t(`${FIELD}.grade.${worst}`)}</Tag>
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
                                    className={SWATCH[one]}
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

/** The counts of one set by health, each a link, and a health with no object left out. */
function CountLine({
    counts,
    to,
}: {
    readonly counts: Counts;
    readonly to: (health: ProducedHealth) => string;
}): ReactNode {
    const { t } = useTranslation();
    const stated = HEALTHS.filter((one) => counts[one] > 0);
    if (stated.length === 0) {
        return <div className="text-xs text-ink-faint">{t(`${FIELD}.noneInUse`)}</div>;
    }
    return (
        <div className="flex flex-wrap gap-x-3 text-xs tabular-nums">
            {stated.map((one) => (
                <Link key={one} to={to(one)} className={`${SWATCH[one]} hover:underline`}>
                    {t(`${FIELD}.count.${one}`, { count: counts[one] })}
                </Link>
            ))}
        </div>
    );
}

/** The word a measure is shown as. A code this build does not know is shown as itself. */
function useMeasureName(): (code: string) => string {
    const { t, has } = useTranslation();
    return (code) => (has(`${FIELD}.measure.${code}`) ? t(`${FIELD}.measure.${code}`) : code);
}

/** The measures that are not green in some asset class, with how many objects state each. */
function Measures({ view }: { readonly view: ProducedObjects }): ReactNode {
    const { t, plural } = useTranslation();
    const nameOf = useMeasureName();
    const codes = [...new Set(view.measureCounts.map((one) => one.code))];
    const failing = codes.filter((code) =>
        view.measureCounts.some((one) => one.code === code && one.notGreen > 0),
    );
    const cell = (code: string, assetClass: ProducedAssetClass): ReactNode => {
        const entry = view.measureCounts.find(
            (one) => one.code === code && one.assetClass === assetClass,
        );
        if (entry === undefined) return <span className="text-ink-faint">–</span>;
        const words = t(`${FIELD}.notGreenOf`, {
            notGreen: entry.notGreen,
            stated: entry.stated,
        });
        return entry.notGreen > 0 ? <Tag tone="warn">{words}</Tag> : words;
    };
    return (
        <section className="space-y-3">
            <h2 className="text-sm font-medium">{t(`${FIELD}.measuresTitle`)}</h2>
            {failing.length === 0 ? (
                <Notice tone="success">{t(`${FIELD}.measuresNone`)}</Notice>
            ) : (
                <>
                    <table className="w-full text-left text-sm">
                        <thead className="text-xs uppercase tracking-wide text-ink-faint">
                            <tr>
                                <th className="py-1 pr-4 font-normal">
                                    {t(`${FIELD}.col.measure`)}
                                </th>
                                {ASSET_CLASSES.map((assetClass) => (
                                    <th key={assetClass} className="py-1 pr-4 font-normal">
                                        {t(`${FIELD}.assetClass.${assetClass}`)}
                                    </th>
                                ))}
                            </tr>
                        </thead>
                        <tbody className="divide-y divide-line">
                            {failing.map((code) => (
                                <tr key={code}>
                                    <td className="py-2 pr-4">{nameOf(code)}</td>
                                    {ASSET_CLASSES.map((assetClass) => (
                                        <td key={assetClass} className="py-2 pr-4 tabular-nums">
                                            {cell(code, assetClass)}
                                        </td>
                                    ))}
                                </tr>
                            ))}
                        </tbody>
                    </table>
                    {codes.length > failing.length && (
                        <p className="text-xs text-ink-faint">
                            {plural(`${FIELD}.measuresGreen`, codes.length - failing.length)}
                        </p>
                    )}
                </>
            )}
        </section>
    );
}

/**
 * The objects to open, the least healthy first as the server orders them. With
 * no health in the address these are the red and the amber ones.
 */
function Objects({
    view,
    health,
    counts,
}: {
    readonly view: ProducedObjects;
    readonly health: ProducedHealth | '';
    readonly counts: Counts;
}): ReactNode {
    const { t, plural } = useTranslation();
    const rows =
        health === ''
            ? view.objects.filter((one) => one.health === 'red' || one.health === 'amber')
            : view.objects;
    const whole = health === '' ? counts.red + counts.amber : view.total;
    const parties = new Set(rows.map((one) => one.partyId)).size > 1;
    const columns = [
        'object',
        ...(parties ? ['party'] : []),
        'assetClass',
        'kind',
        'health',
        'notGreenOn',
        'source',
    ];
    return (
        <section className="space-y-3">
            <div className="flex flex-wrap items-baseline justify-between gap-3">
                <h2 className="text-sm font-medium">{t(`${FIELD}.objectsTitle`)}</h2>
                {health !== '' && (
                    <span className="flex items-center gap-3 text-xs text-ink-muted">
                        {t(`${FIELD}.showing`, { health: t(`${FIELD}.grade.${health}`) })}
                        <Link to="?" className="text-accent hover:text-accent-bright">
                            {t(`${FIELD}.clear`)}
                        </Link>
                    </span>
                )}
            </div>
            {rows.length === 0 ? (
                <Notice tone={health === '' ? 'success' : 'info'}>
                    {t(health === '' ? `${FIELD}.objectsNone` : `${FIELD}.objectsNoneOf`)}
                </Notice>
            ) : (
                <table className="w-full text-left text-sm">
                    <thead className="text-xs uppercase tracking-wide text-ink-faint">
                        <tr>
                            {columns.map((column) => (
                                <th key={column} className="py-1 pr-4 font-normal">
                                    {t(`${FIELD}.col.${column}`)}
                                </th>
                            ))}
                        </tr>
                    </thead>
                    <tbody className="divide-y divide-line">
                        {rows.map((one) => (
                            <ObjectRow
                                key={`${one.kind}/${one.publishId}`}
                                one={one}
                                party={parties}
                            />
                        ))}
                    </tbody>
                </table>
            )}
            {whole > rows.length && (
                <p className="text-xs text-ink-faint">
                    {plural(`${FIELD}.objectsMore`, whole - rows.length)}
                </p>
            )}
        </section>
    );
}

/** One object: what it is, its health, the measures it is not green on, and whose fault each is. */
function ObjectRow({
    one,
    party,
}: {
    readonly one: ProducedObject;
    /** Whether the row names its party, which it does when the list holds more than one. */
    readonly party: boolean;
}): ReactNode {
    const { t } = useTranslation();
    const nameOf = useMeasureName();
    const own = one.measures.filter((measure) => measure.grade !== 'green');
    const measures = [
        ...new Set([
            ...own.map((measure) => measure.code),
            ...one.inherited.map((issue) => issue.measure),
        ]),
    ];
    const sources = one.inherited
        .map((issue) => issue.source)
        .filter(
            (source, index, list) =>
                list.findIndex(
                    (other) => other.kind === source.kind && other.subjectId === source.subjectId,
                ) === index,
        );
    return (
        <tr>
            <td className="py-2 pr-4">
                <Link to={pathOf(one)} className="text-accent hover:text-accent-bright">
                    {one.name}
                </Link>
            </td>
            {party && <td className="py-2 pr-4 text-ink-muted">{one.party}</td>}
            <td className="py-2 pr-4">{t(`${FIELD}.assetClass.${one.assetClass}`)}</td>
            <td className="py-2 pr-4">{t(`${FIELD}.kind.${one.kind}`)}</td>
            <td className="py-2 pr-4">
                <Tag tone={TONE[one.health]}>{t(`${FIELD}.grade.${one.health}`)}</Tag>
                {one.health !== one.ownHealth && (
                    <span className="ml-2 text-xs text-ink-faint">{t(`${FIELD}.inherited`)}</span>
                )}
            </td>
            <td className="py-2 pr-4 text-ink-muted">{measures.map(nameOf).join(', ')}</td>
            <td className="py-2 pr-4 text-ink-muted">
                <span className="flex flex-wrap gap-x-3">
                    {own.length > 0 && <span>{t(`${FIELD}.thisObject`)}</span>}
                    {sources.map((source) => {
                        const to = pathOfRef(source);
                        return to === undefined ? (
                            <span key={`${source.kind}/${source.subjectId}`}>{source.name}</span>
                        ) : (
                            <Link
                                key={`${source.kind}/${source.subjectId}`}
                                to={to}
                                className="text-accent hover:text-accent-bright"
                            >
                                {source.name}
                            </Link>
                        );
                    })}
                </span>
            </td>
        </tr>
    );
}
