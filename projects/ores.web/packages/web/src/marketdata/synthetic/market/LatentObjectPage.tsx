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
import { Link, useParams } from 'react-router';
import { api, type LatentGrade, type LatentObject } from '../../../api/client.js';
import { useTranslation } from '../../../i18n/Provider.js';
import { ReadFailure } from '../../../operations/GridJobs.js';
import { logTime } from '../../../operations/LogsPage.js';
import { AreaTrail } from '../../../shell/AreaTrail.js';
import { syntheticStore } from '../../../refdata/store.js';
import { PATHS } from '../../../shell/paths.js';
import { Card } from '../../../ui/Card.js';
import { Notice, PageHeader, Tag } from '../../../ui/Primitives.js';
import { useTabs } from '../../../ui/Tabs.js';
import { HEALTH_SWATCH, HEALTH_TONE } from '../../listHealth.js';
import { FeedGraphTab, FeedMessagesTab, nodePage, useFeedGraph } from '../feedNode.js';
import { useSyntheticStep } from '../syntheticTrail.js';
import { LATENT_MARKET_KEY, READ_EVERY_MS, useCodeName } from './LatentHealthView.js';
import { LatentShapePlot } from './latentShape.js';
import { LawTab } from './LatentLawTab.js';
import { TraceTab } from './LatentTraceTab.js';
import { wireMillis } from '@ores/wire-protocol/browser';

const FIELD = 'marketdata.health.latent.object';

const TABS = ['dashboard', 'shape', 'trace', 'messages', 'madeFrom'] as const;

/** The tabs of an object that follows a law: the law sits beside the shape it gives. */
const LAW_TABS = ['dashboard', 'shape', 'law', 'trace', 'messages', 'madeFrom'] as const;

/** The tabs of an object the generator states no sample of: what its node says, and its fixes. */
const NODE_TABS = ['madeFrom', 'messages'] as const;

/**
 * The hour the tiles draw. The generator keeps the changes of a grade for one
 * hour, so a longer window would draw a first span it cannot know.
 */
export const HOUR_MS = 3_600_000;

export type LatentCheck = LatentObject['checks'][number];
type LatentChange = LatentObject['changes'][number];

/** One stretch of the last hour in which a check kept one grade, or was not watched. */
export interface GradeSpan {
    readonly grade: LatentGrade | 'none';
    readonly from: number;
    readonly to: number;
}

/**
 * The grades of one check over the hour that ends at `asOf`, in order. The
 * generator states each change of the grade with the grade before it, so the
 * hour is the present grade walked back through the changes. The time before
 * the generator held the object has no grade.
 */
export function hourSpans(
    check: LatentCheck,
    changes: readonly LatentChange[],
    watchedSince: string,
    asOf: string,
): readonly GradeSpan[] {
    const end = wireMillis(asOf);
    if (Number.isNaN(end)) return [];
    const start = end - HOUR_MS;
    const since = wireMillis(watchedSince);
    const watched = Number.isNaN(since) ? start : Math.min(Math.max(since, start), end);
    const own = changes
        .filter((change) => change.code === check.code)
        .map((change) => ({ ...change, at: wireMillis(change.at) }))
        .filter((change) => change.at > watched && change.at <= end)
        .sort((left, right) => left.at - right.at);
    const spans: GradeSpan[] = [];
    if (watched > start) spans.push({ grade: 'none', from: start, to: watched });
    let from = watched;
    let grade: LatentGrade = own[0]?.from ?? check.grade;
    for (const change of own) {
        if (change.at > from) spans.push({ grade, from, to: change.at });
        from = change.at;
        grade = change.grade;
    }
    if (end > from) spans.push({ grade, from, to: end });
    return spans;
}

/** The checks that name a part of an object, by the part they name. */
export function failsByPart(
    checks: readonly LatentCheck[],
): ReadonlyMap<string, readonly LatentCheck[]> {
    const parts = new Map<string, LatentCheck[]>();
    for (const check of checks) {
        if (check.grade === 'green') continue;
        for (const part of check.where) parts.set(part, [...(parts.get(part) ?? []), check]);
    }
    return parts;
}

/**
 * The checks a value fails. A check names a value by its label, or by the
 * expiry its label starts with, as the arbitrage checks of a surface do.
 */
export function failsOfValue(
    label: string,
    parts: ReadonlyMap<string, readonly LatentCheck[]>,
): readonly LatentCheck[] {
    const [expiry = label] = label.split(' ');
    const fails = [...(parts.get(label) ?? [])];
    if (expiry !== label) fails.push(...(parts.get(expiry) ?? []));
    return fails;
}

/** The picture of the object the generator names, read from the latent market. */
export function LatentShapeOf({ name }: { readonly name: string }): ReactNode {
    const market = useQuery({
        queryKey: LATENT_MARKET_KEY,
        queryFn: () => api.latentMarket(),
        refetchInterval: READ_EVERY_MS,
        meta: { quiet: true },
        enabled: name !== '',
    });
    const object = market.data?.objects.find((one) => one.name === name);
    return object === undefined ? null : <LatentShapePlot object={object} />;
}

/** The page of one latent object: why it has its grade, and what repairs it. */
export function LatentObjectPage(): ReactNode {
    const { t, has } = useTranslation();
    const name = useParams()['name'] ?? '';
    const synthetic = useSyntheticStep();
    const market = useQuery({
        queryKey: LATENT_MARKET_KEY,
        queryFn: () => api.latentMarket(),
        refetchInterval: READ_EVERY_MS,
        meta: { quiet: true },
    });
    const listed = market.data?.objects.find((one) => one.name === name);
    // An object that states no sample, such as one whose node is stopped, has no checks and no
    // values to show. Its node is still in the graph, so its messages and its fixes stay.
    const object = listed?.health === 'none' ? undefined : listed;
    const { tab, bar } = useTabs({
        label: name,
        tabs:
            object === undefined && market.data !== undefined
                ? NODE_TABS
                : object?.law !== undefined
                  ? LAW_TABS
                  : TABS,
        titleOf: (one) =>
            has(`${FIELD}.tab.${one}`)
                ? t(`${FIELD}.tab.${one}`)
                : t(`marketdata.health.tab.${one}`),
    });
    const health = `${PATHS.synthetic}?tab=regime&view=health`;
    return (
        <div className="space-y-6">
            <div>
                <AreaTrail
                    area="marketdata"
                    steps={[synthetic, { label: t(`${FIELD}.back`), to: health }]}
                    screen={name}
                />
                <PageHeader title={name} description={t(`${FIELD}.lead`)} />
            </div>
            {market.error !== null && (
                <ReadFailure error={market.error} onRetry={() => void market.refetch()} />
            )}
            {market.data !== undefined && object === undefined && (
                <Notice tone="info">
                    {t(`${FIELD}.unknown`)}
                    {listed !== undefined && listed.reason !== '' && (
                        <span className="mt-1 block" data-latent-no-sample>
                            {listed.reason}
                        </span>
                    )}
                </Notice>
            )}
            {market.data !== undefined && (
                <>
                    {bar}
                    {object !== undefined && tab === 'dashboard' && (
                        <DashboardTab object={object} asOf={market.data.asOf} />
                    )}
                    {object !== undefined && tab === 'shape' && <ShapeTab object={object} />}
                    {object !== undefined && tab === 'law' && <LawTab object={object} />}
                    {object !== undefined && tab === 'trace' && <TraceTab object={object} />}
                    {tab === 'messages' && <FeedMessagesTab name={name} />}
                    {tab === 'madeFrom' && <FeedGraphTab name={name} repair />}
                </>
            )}
        </div>
    );
}

/** The health of the object, one tile for each check with its last hour, and the way to its settings. */
function DashboardTab({
    object,
    asOf,
}: {
    readonly object: LatentObject;
    readonly asOf: string;
}): ReactNode {
    const { t } = useTranslation();
    const kindName = useCodeName('kind');
    return (
        <div className="space-y-6">
            <dl className="grid gap-4 sm:grid-cols-2">
                <div className="rounded-md border border-line p-4">
                    <dt className="text-xs uppercase tracking-wide text-ink-faint">
                        {t(`${FIELD}.health`)}
                    </dt>
                    <dd className="mt-2">
                        <Tag tone={HEALTH_TONE[object.health]}>
                            {t(`marketdata.health.grade.${object.health}`)}
                        </Tag>
                    </dd>
                    <p className="mt-2 text-xs text-ink-muted">{t(`${FIELD}.healthHint`)}</p>
                </div>
                <div className="rounded-md border border-line p-4">
                    <dt className="text-xs uppercase tracking-wide text-ink-faint">
                        {kindName(object.kind)}
                    </dt>
                    <dd className="mt-2">
                        <Tag tone={object.state === 'running' ? 'neutral' : 'muted'}>
                            {t(`marketdata.health.latent.state.${object.state}`)}
                        </Tag>
                    </dd>
                    <p className="mt-2 text-xs text-ink-muted">
                        {t(`${FIELD}.observedAt`)}: {logTime(object.observedAt) ?? '—'} ·{' '}
                        {t(`${FIELD}.watchedSince`)}: {logTime(object.watchedSince) ?? '—'}
                    </p>
                </div>
            </dl>

            <section className="space-y-3">
                <h2 className="text-sm font-medium">{t(`${FIELD}.checks`)}</h2>
                <ul className="grid gap-3 sm:grid-cols-2 lg:grid-cols-3">
                    {object.checks.map((check) => (
                        <CheckTile key={check.code} object={object} check={check} asOf={asOf} />
                    ))}
                </ul>
            </section>

            <SettingsCard name={object.name} />
        </div>
    );
}

/** One check: its grade, why it is not green, where it fails, and its grades over the last hour. */
function CheckTile({
    object,
    check,
    asOf,
}: {
    readonly object: LatentObject;
    readonly check: LatentCheck;
    readonly asOf: string;
}): ReactNode {
    const { t } = useTranslation();
    const checkName = useCodeName('check');
    const name = checkName(check.code);
    return (
        <li className="rounded-md border border-line p-4" data-latent-check={check.code}>
            <div className="flex items-start justify-between gap-2">
                <span className="text-sm">{name}</span>
                <Tag tone={HEALTH_TONE[check.grade]}>
                    {t(`marketdata.health.grade.${check.grade}`)}
                </Tag>
            </div>
            <p className="mt-2 text-sm text-ink-muted">
                {check.grade === 'green' ? t(`${FIELD}.green`) : check.reason}
            </p>
            {check.where.length > 0 && (
                <p className="mt-2 text-xs text-ink-muted">
                    {t(`${FIELD}.where`, { cells: check.where.join(', ') })}
                </p>
            )}
            <p className="mt-3 text-xs uppercase tracking-wide text-ink-faint">
                {t(`${FIELD}.lastHour`)}
            </p>
            <HourStrip
                name={name}
                spans={hourSpans(check, object.changes, object.watchedSince, asOf)}
            />
        </li>
    );
}

/** The grades of a check over the last hour, as one band from the oldest to now. */
function HourStrip({
    name,
    spans,
}: {
    readonly name: string;
    readonly spans: readonly GradeSpan[];
}): ReactNode {
    const { t } = useTranslation();
    const [first] = spans;
    if (first === undefined) return null;
    const words = spans
        .map((span) =>
            t(`${FIELD}.span`, {
                grade:
                    span.grade === 'none'
                        ? t(`${FIELD}.notWatched`)
                        : t(`marketdata.health.grade.${span.grade}`),
                minutes: Math.max(1, Math.round((span.to - span.from) / 60_000)),
            }),
        )
        .join(', ');
    return (
        <svg
            viewBox="0 0 100 4"
            preserveAspectRatio="none"
            role="img"
            aria-label={t(`${FIELD}.hourOf`, { name, spans: words })}
            className="mt-1 h-2 w-full"
        >
            {spans.map((span) => (
                <rect
                    key={`${span.from}-${span.grade}`}
                    x={((span.from - first.from) / HOUR_MS) * 100}
                    width={((span.to - span.from) / HOUR_MS) * 100}
                    y="0"
                    height="4"
                    fill="currentColor"
                    className={HEALTH_SWATCH[span.grade]}
                />
            ))}
        </svg>
    );
}

/**
 * The way to the settings of the object. They are on the page of its feed, or
 * of its provider for a derived source, and this page states none of them.
 */
function SettingsCard({ name }: { readonly name: string }): ReactNode {
    const { t } = useTranslation();
    const graph = useFeedGraph(name);
    const node = graph.data?.nodes.find((one) => one.name === name);
    const page = node === undefined ? undefined : nodePage(node);
    return (
        <Card title={t(`${FIELD}.settingsTitle`)}>
            <p className="text-sm text-ink-muted">{t(`${FIELD}.settingsLead`)}</p>
            <p className="mt-2 text-sm">
                {page === undefined ? (
                    <span className="text-ink-faint">{t(`${FIELD}.noSettings`)}</span>
                ) : (
                    <Link className="text-accent hover:text-accent-bright" to={page}>
                        {t(`${FIELD}.settings`)}
                    </Link>
                )}
            </p>
        </Card>
    );
}

/** The values of the object now and its vendor views, each with the checks it fails. */
/**
 * The vendor and surface kind each contributor row names, by its id: a view is recorded under
 * the id of the row it reads, which a reader does not recognise.
 */
function useViewNames(): ReadonlyMap<string, string> {
    const rows = useQuery({
        queryKey: ['records', 'vol-contributors'],
        queryFn: () => syntheticStore.records('vol-contributors'),
    });
    return new Map(
        (rows.data ?? []).map((row) => [
            String(row['id']),
            `${String(row['provider_code'])} ${String(row['surface_kind'])}`,
        ]),
    );
}

function ShapeTab({ object }: { readonly object: LatentObject }): ReactNode {
    const { t } = useTranslation();
    const names = useViewNames();
    const checkName = useCodeName('check');
    const parts = failsByPart(object.checks);
    const note = (fails: readonly LatentCheck[]): ReactNode =>
        fails.length === 0
            ? null
            : t(`${FIELD}.fails`, {
                  checks: fails.map((check) => checkName(check.code)).join(', '),
              });
    return (
        <div className="space-y-6">
            <LatentShapePlot object={object} />
            <Card title={t(`${FIELD}.values`)}>
                {object.values.length === 0 ? (
                    <p className="text-sm text-ink-muted">{t(`${FIELD}.noValues`)}</p>
                ) : (
                    <table className="w-full text-sm" aria-label={t(`${FIELD}.values`)}>
                        <thead>
                            <tr className="text-left text-xs text-ink-faint">
                                <th className="py-1 pr-4 font-normal">{t(`${FIELD}.col.point`)}</th>
                                <th className="py-1 pr-4 font-normal">{t(`${FIELD}.col.value`)}</th>
                                <th className="py-1 font-normal">{t(`${FIELD}.col.note`)}</th>
                            </tr>
                        </thead>
                        <tbody>
                            {object.values.map((value) => {
                                const fails = failsOfValue(value.label, parts);
                                return (
                                    <tr
                                        key={value.label}
                                        className="border-t border-line-subtle"
                                        {...(fails.length > 0 && { 'data-latent-fails': true })}
                                    >
                                        <td className="py-1 pr-4 font-mono text-xs">
                                            {value.label}
                                        </td>
                                        <td
                                            className={`py-1 pr-4 font-mono tabular-nums ${fails.length > 0 ? 'text-down' : ''}`}
                                        >
                                            {value.value.toFixed(5)}
                                        </td>
                                        <td className="py-1 text-ink-muted">{note(fails)}</td>
                                    </tr>
                                );
                            })}
                        </tbody>
                    </table>
                )}
            </Card>
            {object.views.length > 0 && (
                <Card title={t(`${FIELD}.views`)}>
                    <table className="w-full text-sm" aria-label={t(`${FIELD}.views`)}>
                        <thead>
                            <tr className="text-left text-xs text-ink-faint">
                                <th className="py-1 pr-4 font-normal">{t(`${FIELD}.col.view`)}</th>
                                <th className="py-1 pr-4 font-normal">
                                    {t(`${FIELD}.col.delivered`)}
                                </th>
                                <th className="py-1 pr-4 font-normal">{t(`${FIELD}.col.stale`)}</th>
                                <th className="py-1 pr-4 font-normal">
                                    {t(`${FIELD}.col.distance`)}
                                </th>
                                <th className="py-1 pr-4 font-normal">
                                    {t(`${FIELD}.col.allowed`)}
                                </th>
                                <th className="py-1 font-normal">{t(`${FIELD}.col.note`)}</th>
                            </tr>
                        </thead>
                        <tbody>
                            {object.views.map((view) => {
                                const fails = parts.get(view.name) ?? [];
                                return (
                                    <tr
                                        key={view.name}
                                        className="border-t border-line-subtle"
                                        {...(fails.length > 0 && { 'data-latent-fails': true })}
                                    >
                                        <td
                                            className={`py-1 pr-4 font-mono text-xs ${fails.length > 0 ? 'text-down' : ''}`}
                                        >
                                            {names.get(view.name) ?? view.name}
                                        </td>
                                        <td className="py-1 pr-4 tabular-nums">
                                            {view.delivered} / {view.expected}
                                        </td>
                                        <td className="py-1 pr-4 tabular-nums">{view.stale}</td>
                                        <td className="py-1 pr-4 font-mono tabular-nums">
                                            {view.distance.toFixed(4)}
                                        </td>
                                        <td className="py-1 pr-4 font-mono tabular-nums">
                                            {view.allowed.toFixed(4)}
                                        </td>
                                        <td className="py-1 text-ink-muted">{note(fails)}</td>
                                    </tr>
                                );
                            })}
                        </tbody>
                    </table>
                </Card>
            )}
            {object.views.length > 0 && <ProfilesCard views={object.views} names={names} />}
        </div>
    );
}

/** A volatility in basis points, as a noise profile states its sizes. */
function bp(volatility: number): string {
    return (volatility * 10000).toFixed(2);
}

function percent(chance: number): string {
    return `${(chance * 100).toFixed(1)}%`;
}

/**
 * The noise profile each vendor view applies, beside the views it explains: a view's allowed
 * distance is read from these numbers, so a reader sees what each vendor was set to do.
 */
export function ProfilesCard({
    views,
    names = new Map(),
}: {
    readonly views: LatentObject['views'];
    readonly names?: ReadonlyMap<string, string>;
}): ReactNode {
    const { t } = useTranslation();
    const columns = [
        'view',
        'noise',
        'wingWidening',
        'expiryWidening',
        'quoteStep',
        'missing',
        'repeats',
        'outliers',
        'bias',
    ] as const;
    return (
        <Card title={t(`${FIELD}.profiles`)}>
            <p className="mb-2 text-sm text-ink-muted">{t(`${FIELD}.profilesLead`)}</p>
            <table className="w-full text-sm" aria-label={t(`${FIELD}.profiles`)}>
                <thead>
                    <tr className="text-left text-xs text-ink-faint">
                        {columns.map((column) => (
                            <th key={column} className="py-1 pr-4 font-normal">
                                {t(`${FIELD}.col.${column}`)}
                            </th>
                        ))}
                    </tr>
                </thead>
                <tbody>
                    {views.map(({ name, profile }) => (
                        <tr key={name} className="border-t border-line-subtle">
                            <td className="py-1 pr-4 font-mono text-xs">
                                {names.get(name) ?? name}
                            </td>
                            <td className="py-1 pr-4 font-mono tabular-nums">
                                {bp(profile.noise)}
                            </td>
                            <td className="py-1 pr-4 font-mono tabular-nums">
                                {profile.wingWidening.toFixed(2)}
                            </td>
                            <td className="py-1 pr-4 font-mono tabular-nums">
                                {profile.expiryWidening.toFixed(2)}
                            </td>
                            <td className="py-1 pr-4 font-mono tabular-nums">
                                {bp(profile.quoteStep)}
                            </td>
                            <td className="py-1 pr-4 tabular-nums">
                                {percent(profile.missingProbability)}
                            </td>
                            <td className="py-1 pr-4 tabular-nums">
                                {percent(profile.staleProbability)}
                            </td>
                            <td className="py-1 pr-4 tabular-nums">
                                {t(`${FIELD}.col.outlierOf`, {
                                    chance: percent(profile.outlierProbability),
                                    size: bp(profile.outlierSize),
                                })}
                            </td>
                            <td className="py-1 font-mono tabular-nums">{bp(profile.bias)}</td>
                        </tr>
                    ))}
                </tbody>
            </table>
        </Card>
    );
}
