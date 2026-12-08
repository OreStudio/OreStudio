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
import { useIsFetching, useQuery, useQueryClient } from '@tanstack/react-query';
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
import {
    HEALTHS,
    HEALTH_SWATCH,
    HEALTH_TONE,
    healthCountsOf,
    healthOf,
    type HealthCounts,
} from './listHealth.js';
import { producedPath, producedRefPath } from './producedPaths.js';
import { AreaTrail } from '../shell/AreaTrail.js';
import {
    PATHS,
    publishedCurvePath,
    publishedIrSurfacePath,
    publishedSurfacePath,
} from '../shell/paths.js';
import { Button, Notice, PageHeader, Tag } from '../ui/Primitives.js';
import { useTabs } from '../ui/Tabs.js';
import { NotSetUpNotices } from './notSetUp.js';

const FIELD = 'marketdata.health';

/** The most objects the screen lists, which is one page of the read. */
export const MARKET_HEALTH_ROWS = 100;

const ASSET_CLASSES: readonly ProducedAssetClass[] = ['fx', 'rates'];

/** The tab that states the whole market. It is the first, so it is the address of the page. */
const OVERVIEW = 'overview';

/** The tabs of the page: the whole market, and then one for each asset class. */
export const MARKET_HEALTH_TABS: readonly string[] = [OVERVIEW, ...ASSET_CLASSES];

const HEALTH_KEY = ['produced-objects', 'market-health'] as const;

/**
 * The key the health of one tab is cached under, for the health the address
 * names. The overview lists no object, so it names no health.
 */
export function marketHealthKey(
    tab: string = OVERVIEW,
    health: ProducedHealth | '' = '',
): readonly string[] {
    return [...HEALTH_KEY, tab, health];
}

/** The address of the tab of an asset class, with one health selected or none. */
function tabOf(assetClass: ProducedAssetClass, health: ProducedHealth | '' = ''): string {
    return health === '' ? `?tab=${assetClass}` : `?tab=${assetClass}&health=${health}`;
}

/** The kinds of each asset class, and the list that holds each kind. */
const KINDS: Readonly<Record<ProducedAssetClass, readonly ProducedKind[]>> = {
    fx: ['fx_spot', 'fx_forward', 'fx_vol_surface'],
    rates: ['curve', 'ir_vol_surface'],
};

/** The list that holds each kind. The spots have none: the tab lists them. */
const LIST_OF: Readonly<Partial<Record<ProducedKind, string>>> = {
    curve: PATHS.publishedCurves,
    fx_forward: PATHS.fxForwards,
    fx_vol_surface: PATHS.publishedSurfaces,
    ir_vol_surface: PATHS.publishedIrSurfaces,
};

function sumOf(counts: HealthCounts): number {
    return counts.green + counts.amber + counts.red + counts.none;
}

/** The health a set of objects has as a whole: its worst, and none when nothing is graded. */
function worstOf(counts: HealthCounts): ProducedHealth {
    if (counts.red > 0) return 'red';
    if (counts.amber > 0) return 'amber';
    return counts.green > 0 ? 'green' : 'none';
}

/**
 * The list of a kind with one health selected. The forward ladders have no list:
 * their screen draws one pair, so a count opens it as it is. A kind with no
 * screen of its own is listed on the tab of its asset class.
 */
function listOfHealth(
    assetClass: ProducedAssetClass,
    kind: ProducedKind,
    health: ProducedHealth,
): string {
    const list = LIST_OF[kind];
    if (list === undefined) return tabOf(assetClass, health);
    return kind === 'fx_forward' ? list : `${list}?f.health=${health}`;
}

/**
 * Whether the curves, the ladders and the surfaces in use can be trusted.
 *
 * The page reads in steps. The overview states the health of the whole market
 * and of each asset class. The tab of an asset class draws one ring for each
 * kind of object and lists the objects to open.
 *
 * The counts, the grades and the sources of a fault are the server's own, so
 * this screen grades nothing: it adds the counts it was given and draws them.
 * The address names the tab and the health of the objects listed, so a reader
 * can send the view.
 */
export function MarketHealthPage(): ReactNode {
    const { t } = useTranslation();
    const [params] = useSearchParams();
    const client = useQueryClient();
    const fetching = useIsFetching({ queryKey: HEALTH_KEY }) > 0;
    const { tab, bar } = useTabs({
        label: t(`${FIELD}.views`),
        tabs: MARKET_HEALTH_TABS,
        titleOf: (one) =>
            one === OVERVIEW ? t(`${FIELD}.overview`) : t(`${FIELD}.assetClass.${one}`),
    });
    const assetClass = ASSET_CLASSES.find((one) => one === tab);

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
                                pending={fetching}
                                onClick={() =>
                                    void client.invalidateQueries({ queryKey: HEALTH_KEY })
                                }
                            >
                                {t(`${FIELD}.refresh`)}
                            </Button>
                        </div>
                    }
                />
            </div>
            {bar}
            {assetClass === undefined ? (
                <Overview />
            ) : (
                <AssetClassHealth
                    key={assetClass}
                    assetClass={assetClass}
                    health={healthOf(params.get('health'))}
                />
            )}
        </div>
    );
}

/** What a tab draws while its read is not answered, or the read's failure. */
function Unread({
    pending,
    error,
    onRetry,
}: {
    readonly pending: boolean;
    readonly error: unknown;
    readonly onRetry: () => void;
}): ReactNode {
    const { t } = useTranslation();
    return pending ? (
        <p className="text-sm text-ink-muted">{t('common.loading')}</p>
    ) : (
        <ReadFailure error={error} onRetry={onRetry} />
    );
}

/**
 * The health of the whole market and of each asset class. It lists no object,
 * so it asks for one: the counts are over every object whatever the page holds.
 */
function Overview(): ReactNode {
    const { t } = useTranslation();
    const read = useQuery({
        queryKey: marketHealthKey(),
        queryFn: () => api.producedObjects({ limit: 1 }),
        meta: { quiet: true },
    });
    if (read.data === undefined) {
        return (
            <Unread
                pending={read.isPending}
                error={read.error}
                onRetry={() => void read.refetch()}
            />
        );
    }
    const view = read.data;
    const all = healthCountsOf(view, () => true);
    if (sumOf(all) === 0) {
        return (
            <div className="space-y-4">
                <NotSetUpNotices lacks={view.lacks} />
                <Notice tone="info">{t(`${FIELD}.empty`)}</Notice>
            </div>
        );
    }
    return (
        <div className="space-y-8">
            <NotSetUpNotices lacks={view.lacks} />
            <section className="space-y-3">
                <div className="grid gap-4 md:grid-cols-3">
                    <Ring name={t(`${FIELD}.all`)} counts={all}>
                        <CountLine counts={all} />
                    </Ring>
                    {ASSET_CLASSES.map((assetClass) => {
                        const counts = healthCountsOf(
                            view,
                            (entry) => entry.assetClass === assetClass,
                        );
                        return (
                            <Ring
                                key={assetClass}
                                name={t(`${FIELD}.assetClass.${assetClass}`)}
                                to={tabOf(assetClass)}
                                counts={counts}
                            >
                                <CountLine counts={counts} to={(one) => tabOf(assetClass, one)} />
                            </Ring>
                        );
                    })}
                </div>
                <p className="text-xs text-ink-faint">{t(`${FIELD}.overviewHint`)}</p>
                {all.none > 0 && (
                    <p className="text-xs text-ink-faint">{t(`${FIELD}.noHealthReason`)}</p>
                )}
            </section>
            <Measures view={view} assetClasses={ASSET_CLASSES} />
        </div>
    );
}

/**
 * The health of one asset class: one ring for each kind of object, the
 * measures that fail, and the objects to open.
 */
function AssetClassHealth({
    assetClass,
    health,
}: {
    readonly assetClass: ProducedAssetClass;
    readonly health: ProducedHealth | '';
}): ReactNode {
    const { t } = useTranslation();
    const read = useQuery({
        queryKey: marketHealthKey(assetClass, health),
        queryFn: () =>
            api.producedObjects({
                assetClass,
                ...(health === '' ? {} : { health }),
                limit: MARKET_HEALTH_ROWS,
            }),
        meta: { quiet: true },
    });
    if (read.data === undefined) {
        return (
            <Unread
                pending={read.isPending}
                error={read.error}
                onRetry={() => void read.refetch()}
            />
        );
    }
    const view = read.data;
    const counts = healthCountsOf(view, (entry) => entry.assetClass === assetClass);
    const lacks = view.lacks.filter((lack) => lack.assetClass === assetClass);
    if (sumOf(counts) === 0) {
        return (
            <div className="space-y-4">
                <NotSetUpNotices lacks={lacks} />
                <Notice tone="info">{t(`${FIELD}.emptyOf`)}</Notice>
            </div>
        );
    }
    return (
        <div className="space-y-8">
            <NotSetUpNotices lacks={lacks} />
            <section className="space-y-3">
                <div className="grid gap-4 md:grid-cols-3">
                    {KINDS[assetClass].map((kind) => {
                        const ofKind = healthCountsOf(view, (entry) => entry.kind === kind);
                        return (
                            <Ring
                                key={kind}
                                name={t(`${FIELD}.kinds.${kind}`)}
                                to={LIST_OF[kind]}
                                counts={ofKind}
                            >
                                <CountLine
                                    counts={ofKind}
                                    to={(one) => listOfHealth(assetClass, kind, one)}
                                />
                            </Ring>
                        );
                    })}
                </div>
                <p className="text-xs text-ink-faint">{t(`${FIELD}.countsHint`)}</p>
                {counts.none > 0 && (
                    <p className="text-xs text-ink-faint">{t(`${FIELD}.noHealthReason`)}</p>
                )}
            </section>
            <Measures view={view} assetClasses={[assetClass]} />
            <Objects view={view} assetClass={assetClass} health={health} counts={counts} />
        </div>
    );
}

const RING_RADIUS = 15.915;

/** One set of objects as a ring of its healths, with its worst health named. */
function Ring({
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
function CountLine({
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

/** The word a measure is shown as. A code this build does not know is shown as itself. */
function useMeasureName(): (code: string) => string {
    const { t, has } = useTranslation();
    return (code) => (has(`${FIELD}.measure.${code}`) ? t(`${FIELD}.measure.${code}`) : code);
}

/**
 * The measures that are not green in one of the asset classes named, with how
 * many objects state each. The overview names every class, and a tab its own.
 */
function Measures({
    view,
    assetClasses,
}: {
    readonly view: ProducedObjects;
    readonly assetClasses: readonly ProducedAssetClass[];
}): ReactNode {
    const { t, plural } = useTranslation();
    const nameOf = useMeasureName();
    const stated = view.measureCounts.filter((one) => assetClasses.includes(one.assetClass));
    const codes = [...new Set(stated.map((one) => one.code))];
    const failing = codes.filter((code) =>
        stated.some((one) => one.code === code && one.notGreen > 0),
    );
    const whole = assetClasses.length > 1;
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
                <Notice tone="success">
                    {t(whole ? `${FIELD}.measuresNone` : `${FIELD}.measuresNoneOf`)}
                </Notice>
            ) : (
                <>
                    <table className="w-full text-left text-sm">
                        <thead className="text-xs uppercase tracking-wide text-ink-faint">
                            <tr>
                                <th className="py-1 pr-4 font-normal">
                                    {t(`${FIELD}.col.measure`)}
                                </th>
                                {assetClasses.map((assetClass) => (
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
                                    {assetClasses.map((assetClass) => (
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
                            {plural(
                                whole ? `${FIELD}.measuresGreen` : `${FIELD}.measuresGreenOf`,
                                codes.length - failing.length,
                            )}
                        </p>
                    )}
                </>
            )}
        </section>
    );
}

/**
 * The objects of one asset class to open, the least healthy first as the server
 * orders them. With no health in the address these are the red and the amber
 * ones. The counts of the class select a health.
 */
function Objects({
    view,
    assetClass,
    health,
    counts,
}: {
    readonly view: ProducedObjects;
    readonly assetClass: ProducedAssetClass;
    readonly health: ProducedHealth | '';
    readonly counts: HealthCounts;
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
        'kind',
        'health',
        'notGreenOn',
        'source',
    ];
    return (
        <section className="space-y-3">
            <div className="flex flex-wrap items-baseline justify-between gap-3">
                <h2 className="text-sm font-medium">{t(`${FIELD}.objectsTitle`)}</h2>
                <CountLine counts={counts} to={(one) => tabOf(assetClass, one)} />
                {health !== '' && (
                    <span className="flex items-center gap-3 text-xs text-ink-muted">
                        {t(`${FIELD}.showing`, { health: t(`${FIELD}.grade.${health}`) })}
                        <Link
                            to={tabOf(assetClass)}
                            className="text-accent hover:text-accent-bright"
                        >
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
                                key={`${one.kind}/${one.partyId}/${one.subjectId}/${one.publishId}`}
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

/**
 * One object: what it is, its health, the measures it is not green on, and whose
 * fault each is. An object with no set in use has no page, so its name is not a
 * link, and the line states why its last build moved no set. A spot is observed
 * and not built, so it states no set and opens the page of its series.
 */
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
                {one.publishId === '' && one.kind !== 'fx_spot' ? (
                    <>
                        <span>{one.name}</span>
                        <p className="text-xs text-ink-muted">
                            {t(`${FIELD}.neverBuilt`, { reason: one.messages[0]?.text ?? '' })}
                        </p>
                    </>
                ) : (
                    <Link to={producedPath(one)} className="text-accent hover:text-accent-bright">
                        {one.name}
                    </Link>
                )}
            </td>
            {party && <td className="py-2 pr-4 text-ink-muted">{one.party}</td>}
            <td className="py-2 pr-4">{t(`${FIELD}.kind.${one.kind}`)}</td>
            <td className="py-2 pr-4">
                <Tag tone={HEALTH_TONE[one.health]}>{t(`${FIELD}.grade.${one.health}`)}</Tag>
                {one.health !== one.ownHealth && (
                    <span className="ml-2 text-xs text-ink-faint">{t(`${FIELD}.inherited`)}</span>
                )}
            </td>
            <td className="py-2 pr-4 text-ink-muted">{measures.map(nameOf).join(', ')}</td>
            <td className="py-2 pr-4 text-ink-muted">
                <span className="flex flex-wrap gap-x-3">
                    {own.length > 0 && <span>{t(`${FIELD}.thisObject`)}</span>}
                    {sources.map((source) => {
                        const to = producedRefPath(source, one);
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
