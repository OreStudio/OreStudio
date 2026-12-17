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

import { LatentMiniPlot, latentCubeOf } from './latentShape.js';
import type { ReactNode } from 'react';
import { useQuery } from '@tanstack/react-query';
import { Link } from 'react-router';
import {
    api,
    LATENT_KINDS,
    type LatentKind,
    type LatentMarket,
    type LatentObject,
} from '../../../api/client.js';
import { useTranslation } from '../../../i18n/Provider.js';
import { ReadFailure } from '../../../operations/GridJobs.js';
import { PATHS } from '../../../shell/paths.js';
import { Notice, Tag } from '../../../ui/Primitives.js';
import { CountLine, Ring } from '../../HealthRing.js';
import { HEALTH_TONE, type HealthCounts } from '../../listHealth.js';
import { Sparkline } from '../../Sparkline.js';
import { MarketCard } from './MarketCard.js';
import {
    chosen,
    nameMatches,
    NarrowBar,
    RowsPager,
    useNarrowing,
    usePagedRows,
} from './narrowing.js';

const FIELD = 'marketdata.health.latent';

export const LATENT_MARKET_KEY = ['latent-market'] as const;

/** The address of the page of one latent object. */
export function latentObjectPath(name: string): string {
    return `${PATHS.latentObject}/${encodeURIComponent(name)}`;
}

/** How often the grades are read again, in milliseconds: the generator samples every ten seconds. */
export const READ_EVERY_MS = 10_000;

/**
 * The order of concern: the worst grade is first. An object the generator holds no sample of
 * is a part of the market that is missing, so it comes before a doubt.
 */
const RANK: Readonly<Record<LatentObject['health'], number>> = {
    red: 0,
    none: 1,
    amber: 2,
    green: 3,
};

/** How many objects have each grade. None counts the objects that state no sample. */
export function latentCounts(objects: readonly LatentObject[]): HealthCounts {
    const counts = { green: 0, amber: 0, red: 0, none: 0 };
    for (const object of objects) counts[object.health] += 1;
    return counts;
}

/** The objects with the worst grade first, and then by kind and by name. */
export function latentRows(objects: readonly LatentObject[]): readonly LatentObject[] {
    return [...objects].sort(
        (left, right) =>
            RANK[left.health] - RANK[right.health] ||
            left.kind.localeCompare(right.kind) ||
            left.name.localeCompare(right.name),
    );
}

/** The asset class of each kind of latent object. */
const LATENT_CLASS: Readonly<Record<LatentKind, string>> = {
    fx_spot: 'fx',
    fx_vol_surface: 'fx',
    swaption_vol_surface: 'interest_rates',
    cap_floor_vol_surface: 'interest_rates',
    derived_fx_vol: 'fx',
    ir_curve: 'interest_rates',
    derived_ir_vol: 'interest_rates',
};

/** The asset class of a latent object, or empty for a kind this build does not know. */
export function latentClassOf(object: LatentObject): string {
    return (LATENT_CLASS as Readonly<Record<string, string>>)[object.kind] ?? '';
}

const GRADES = ['red', 'none', 'amber', 'green'] as const;

/** How many of the vendor views of an object stated a point in its last step. */
export function deliveringViews(object: LatentObject): number {
    return object.views.filter((view) => view.delivered > 0).length;
}

/**
 * The Health tab of the market: whether the latent market is sound, and which
 * object to open when it is not.
 *
 * The generator grades each object it runs, so this tab grades nothing: it
 * counts the grades it was given and lists the objects, the worst first. The
 * grades depend on no party and on no use of an object.
 */
export function LatentHealthView(): ReactNode {
    const { t } = useTranslation();
    const read = useQuery({
        queryKey: LATENT_MARKET_KEY,
        queryFn: () => api.latentMarket(),
        refetchInterval: READ_EVERY_MS,
        meta: { quiet: true },
    });
    if (read.data === undefined) {
        return read.isPending ? (
            <p className="text-sm text-ink-muted">{t('common.loading')}</p>
        ) : (
            <ReadFailure error={read.error} onRetry={() => void read.refetch()} />
        );
    }
    return <LatentHealth market={read.data} />;
}

/** The rings of the latent market and its objects, from one answer of the generator. */
export function LatentHealth({ market }: { readonly market: LatentMarket }): ReactNode {
    const { t, language } = useTranslation();
    const narrowing = useNarrowing();
    const kindName = useCodeName('kind');
    const rows = latentRows(market.objects).filter(
        (object) =>
            chosen(latentClassOf(object), narrowing.assetClass) &&
            chosen(object.kind, narrowing.kind) &&
            chosen(object.health, narrowing.grade) &&
            nameMatches(object.name, narrowing.name),
    );
    const paged = usePagedRows(rows, [
        narrowing.assetClass,
        narrowing.kind,
        narrowing.grade,
        narrowing.name,
    ]);
    if (market.objects.length === 0) {
        return <Notice tone="info">{t(`${FIELD}.empty`)}</Notice>;
    }
    const all = latentCounts(market.objects);
    const graded = new Date(market.asOf);
    return (
        <div className="grid gap-4">
            <MarketCard
                title={t(`${FIELD}.tab`)}
                lead={t(`${FIELD}.lead`)}
                glyph="health"
                action={
                    Number.isNaN(graded.getTime()) ? undefined : (
                        <span className="text-xs text-ink-faint tabular-nums">
                            {t(`${FIELD}.gradedAt`, { time: graded.toLocaleTimeString(language) })}
                        </span>
                    )
                }
            >
                <div className="grid gap-4 md:grid-cols-3">
                    <Ring name={t(`${FIELD}.all`)} counts={all}>
                        <CountLine counts={all} />
                    </Ring>
                    {LATENT_KINDS.map((kind) => {
                        const counts = latentCounts(
                            market.objects.filter((object) => object.kind === kind),
                        );
                        return (
                            <Ring key={kind} name={t(`${FIELD}.kinds.${kind}`)} counts={counts}>
                                <CountLine counts={counts} />
                            </Ring>
                        );
                    })}
                </div>
            </MarketCard>
            <MarketCard title={t(`${FIELD}.objectsTitle`)} lead={t(`${FIELD}.objectsHint`)}>
                <NarrowBar
                    narrowing={narrowing}
                    classes={[...new Set(market.objects.map(latentClassOf))]
                        .filter((c) => c !== '')
                        .sort()}
                    kinds={LATENT_KINDS.filter((kind) =>
                        market.objects.some((object) => object.kind === kind),
                    )}
                    grades={GRADES}
                    kindName={kindName}
                    gradeName={(grade) => t(`marketdata.health.grade.${grade}`)}
                />
                {rows.length === 0 ? (
                    <Notice tone="info">{t('marketdata.market.narrow.none')}</Notice>
                ) : null}
                <div className="overflow-x-auto">
                    <table className="w-full text-sm" aria-label={t(`${FIELD}.table`)}>
                        <thead>
                            <tr className="text-left text-xs text-ink-faint">
                                <th className="py-1 pr-4 font-medium">
                                    {t(`${FIELD}.col.object`)}
                                </th>
                                <th className="py-1 pr-4 font-medium">{t(`${FIELD}.col.kind`)}</th>
                                <th className="py-1 pr-4 font-medium">{t(`${FIELD}.col.state`)}</th>
                                <th className="py-1 pr-4 font-medium">{t(`${FIELD}.col.plot`)}</th>
                                <th className="py-1 pr-4 font-medium">
                                    {t(`${FIELD}.col.health`)}
                                </th>
                                <th className="py-1 pr-4 font-medium">{t(`${FIELD}.col.views`)}</th>
                                <th className="py-1 font-medium">{t(`${FIELD}.col.fails`)}</th>
                            </tr>
                        </thead>
                        <tbody>
                            {paged.page.map((object) => (
                                <LatentRow key={object.name} object={object} />
                            ))}
                        </tbody>
                    </table>
                </div>
                <RowsPager paged={paged} />
            </MarketCard>
        </div>
    );
}

/**
 * The word a check or a kind is shown as. A code this build does not know is
 * shown as itself.
 */
export function useCodeName(group: 'check' | 'kind'): (code: string) => string {
    const { t, has } = useTranslation();
    return (code) => (has(`${FIELD}.${group}.${code}`) ? t(`${FIELD}.${group}.${code}`) : code);
}

/** One latent object: its state, its values now, its grade, its views and the checks it fails. */
function LatentRow({ object }: { readonly object: LatentObject }): ReactNode {
    const { t } = useTranslation();
    const checkName = useCodeName('check');
    const kindName = useCodeName('kind');
    const fails = object.checks.filter((check) => check.grade !== 'green');
    return (
        <tr className="border-t border-line-subtle align-top" data-latent-health={object.health}>
            <td className="py-1.5 pr-4 font-mono text-xs break-all">
                <Link
                    className="text-accent hover:text-accent-bright"
                    to={latentObjectPath(object.name)}
                >
                    {object.name}
                </Link>
            </td>
            <td className="py-1.5 pr-4 whitespace-nowrap">{kindName(object.kind)}</td>
            <td className="py-1.5 pr-4">
                <Tag tone={object.state === 'running' ? 'neutral' : 'muted'} small>
                    {t(`marketdata.feedGraph.state.${object.state}`)}
                </Tag>
            </td>
            <td className="py-1.5 pr-4">
                <ValuesNow object={object} />
            </td>
            <td className="py-1.5 pr-4">
                <Tag tone={HEALTH_TONE[object.health]}>
                    {t(`marketdata.health.grade.${object.health}`)}
                </Tag>
            </td>
            <td className="py-1.5 pr-4 tabular-nums whitespace-nowrap">
                {object.views.length === 0 ? (
                    <span className="text-ink-faint">{t(`${FIELD}.noViews`)}</span>
                ) : (
                    t(`${FIELD}.viewsOf`, {
                        delivering: deliveringViews(object),
                        total: object.views.length,
                    })
                )}
            </td>
            <td className="py-1.5">
                {object.health === 'none' ? (
                    <span className="text-ink-muted" data-latent-no-sample>
                        {object.reason}
                    </span>
                ) : fails.length === 0 ? (
                    <span className="text-ink-faint">{t(`${FIELD}.allGreen`)}</span>
                ) : (
                    <ul className="grid gap-1">
                        {fails.map((check) => (
                            <li key={check.code}>
                                <Tag tone={HEALTH_TONE[check.grade]} small>
                                    {checkName(check.code)}
                                </Tag>{' '}
                                <span className="text-ink-muted">{check.reason}</span>
                            </li>
                        ))}
                    </ul>
                )}
            </td>
        </tr>
    );
}

/**
 * The values of an object now: their shape when there is more than one, the
 * number when there is one, and a word when the object states none.
 */
function ValuesNow({ object }: { readonly object: LatentObject }): ReactNode {
    const { t } = useTranslation();
    const [first] = object.values;
    if (first === undefined) {
        return <span className="text-ink-faint">{t(`${FIELD}.noPlot`)}</span>;
    }
    if (object.values.length === 1) {
        return <span className="tabular-nums">{first.value.toPrecision(6)}</span>;
    }
    const cube = latentCubeOf(object.values, object.kind);
    if (cube !== undefined && cube.expiries.length > 1) {
        return <LatentMiniPlot cube={cube} label={t(`${FIELD}.plotOf`, { name: object.name })} />;
    }
    return (
        <Sparkline
            points={object.values.map((one) => one.value)}
            label={t(`${FIELD}.plotOf`, { name: object.name })}
        />
    );
}
