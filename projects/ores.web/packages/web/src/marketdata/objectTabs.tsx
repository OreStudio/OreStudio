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

import { useQuery, type UseQueryResult } from '@tanstack/react-query';
import type { ReactNode } from 'react';
import { Link } from 'react-router';
import {
    api,
    type ProducedKind,
    type ProducedMeasure,
    type ProducedMessage,
    type ProducedObject,
    type ProducedObjects,
    type ProducedRef,
} from '../api/client.js';
import { useTranslation } from '../i18n/Provider.js';
import { Notice, Tag } from '../ui/Primitives.js';
import { formatDateTime } from '../ui/Time.js';
import { HEALTH_TONE, HealthMark } from './listHealth.js';
import { messageAboutPath, producedPath, producedRefPath } from './producedPaths.js';

/**
 * The tabs every page of a produced object has, from the signed-off map of
 * doc/prototypes/market_data/see-the-latent-market.org: the Dashboard of its
 * health, how its last build went, and what it is made from. The Shape tab is
 * each page's own drawing, so it is not here.
 *
 * The three read the object from the read of produced objects, which holds the
 * sets in use. A page that draws a set no longer in use says so in each tab.
 */

const FIELD = 'marketdata.health';

/** The tabs a page of an object adds, in the order the map states them around its own. */
export const DASHBOARD_TAB = 'dashboard';
export const SHAPE_TAB = 'shape';
export const BUILDING_TAB = 'building';
export const MADE_FROM_TAB = 'madeFrom';

/** The most objects one read answers. */
const MOST_OBJECTS = 500;

/** The key of the read that finds the object of one name. */
export function namedObjectKey(kind: ProducedKind, name: string): readonly string[] {
    return ['produced-objects', 'named', kind, name];
}

/** The key of the read of the objects of one party, in which the readers of an object are found. */
export function partyObjectsKey(partyId: string): readonly string[] {
    return ['produced-objects', 'party', partyId];
}

/** The title of a tab this module owns, or nothing for a tab that is the page's own. */
export function objectTabTitle(
    t: (key: string) => string,
    has: (key: string) => boolean,
    tab: string,
): string | undefined {
    return has(`${FIELD}.tab.${tab}`) ? t(`${FIELD}.tab.${tab}`) : undefined;
}

/** What a page knows of its object: the read, and the object when the read holds it. */
export interface FoundObject {
    readonly read: UseQueryResult<ProducedObjects>;
    readonly object: ProducedObject | undefined;
}

/**
 * The produced object a page draws. The read finds the objects of the name, and
 * the page says which of them is its own, because two parties can hold a set of
 * one name.
 */
export function useProducedObject(
    kind: ProducedKind,
    name: string,
    isMine: (object: ProducedObject) => boolean,
): FoundObject {
    const read = useQuery({
        queryKey: namedObjectKey(kind, name),
        queryFn: () => api.producedObjects({ kind, search: name, limit: 50 }),
        enabled: name !== '',
        retry: false,
    });
    return { read, object: read.data?.objects.find(isMine) };
}

/**
 * What a tab says in place of its content while the object is not known. The
 * read finds the objects whose name holds the name of the page, so a short name
 * can match more objects than one read answers. The tab then says the search
 * was cut, because "not in use" would be a guess.
 */
function Unknown({ found }: { readonly found: FoundObject }): ReactNode {
    const { t } = useTranslation();
    if (found.read.isError) return <Notice tone="error">{found.read.error.message}</Notice>;
    if (found.read.isPending)
        return <p className="text-sm text-ink-muted">{t('common.loading')}</p>;
    if (found.read.data.total > found.read.data.objects.length) {
        return (
            <Notice tone="warn">
                {t(`${FIELD}.object.searchCut`, {
                    shown: found.read.data.objects.length,
                    total: found.read.data.total,
                })}
            </Notice>
        );
    }
    return <Notice tone="info">{t(`${FIELD}.object.notInUse`)}</Notice>;
}

function useMeasureName(): (code: string) => string {
    const { t, has } = useTranslation();
    return (code) => (has(`${FIELD}.measure.${code}`) ? t(`${FIELD}.measure.${code}`) : code);
}

/**
 * A number of a measure, at the precision a person reads: six significant
 * digits, written in full. A small jump of a rate is never shown as an exponent.
 */
export function measureNumber(value: number, unit: string): string {
    const text = value.toLocaleString('en-US', {
        maximumSignificantDigits: 6,
        useGrouping: false,
    });
    return unit === '' ? text : `${text} ${unit}`;
}

/** The health of the object, one tile for each measure, and each inherited fault. */
export function DashboardTab({ found }: { readonly found: FoundObject }): ReactNode {
    const { t } = useTranslation();
    const nameOf = useMeasureName();
    const { object } = found;
    if (object === undefined) return <Unknown found={found} />;
    return (
        <div className="space-y-6">
            <dl className="grid gap-4 sm:grid-cols-2">
                <Grade
                    label={t(`${FIELD}.object.effectiveHealth`)}
                    hint={t(`${FIELD}.object.effectiveHint`)}
                    health={object.health}
                />
                <Grade
                    label={t(`${FIELD}.object.ownHealth`)}
                    hint={t(`${FIELD}.object.ownHint`)}
                    health={object.ownHealth}
                />
            </dl>

            <section className="space-y-3">
                <h2 className="text-sm font-medium">{t(`${FIELD}.object.measures`)}</h2>
                {object.measures.length === 0 ? (
                    <p className="text-sm text-ink-muted">{t(`${FIELD}.object.noMeasures`)}</p>
                ) : (
                    <ul className="grid gap-3 sm:grid-cols-2 lg:grid-cols-3">
                        {object.measures.map((measure) => (
                            <Tile
                                key={measure.code}
                                measure={measure}
                                name={nameOf(measure.code)}
                            />
                        ))}
                    </ul>
                )}
            </section>

            <section className="space-y-3">
                <h2 className="text-sm font-medium">{t(`${FIELD}.object.inheritedTitle`)}</h2>
                {object.inherited.length === 0 ? (
                    <p className="text-sm text-ink-muted">{t(`${FIELD}.object.inheritedNone`)}</p>
                ) : (
                    <ul className="divide-y divide-line text-sm">
                        {object.inherited.map((issue) => (
                            <li
                                key={`${issue.source.kind}/${issue.source.subjectId}/${issue.measure}`}
                                className="flex flex-wrap items-center gap-x-3 gap-y-1 py-2"
                            >
                                <Tag tone={HEALTH_TONE[issue.grade]}>
                                    {t(`${FIELD}.grade.${issue.grade}`)}
                                </Tag>
                                <span>{nameOf(issue.measure)}</span>
                                <span className="text-ink-muted">
                                    {t(`${FIELD}.object.of`)}{' '}
                                    <RefLink named={issue.source} owner={object} />
                                </span>
                                {issue.chain.length > 0 && (
                                    <span className="text-xs text-ink-faint">
                                        {t(`${FIELD}.object.through`, {
                                            chain: issue.chain.map((step) => step.name).join(' → '),
                                        })}
                                    </span>
                                )}
                            </li>
                        ))}
                    </ul>
                )}
            </section>
        </div>
    );
}

function Grade({
    label,
    hint,
    health,
}: {
    readonly label: string;
    readonly hint: string;
    readonly health: ProducedObject['health'];
}): ReactNode {
    const { t } = useTranslation();
    return (
        <div className="rounded-md border border-line p-4">
            <dt className="text-xs uppercase tracking-wide text-ink-faint">{label}</dt>
            <dd className="mt-2">
                <Tag tone={HEALTH_TONE[health]}>{t(`${FIELD}.grade.${health}`)}</Tag>
            </dd>
            <p className="mt-2 text-xs text-ink-muted">{hint}</p>
        </div>
    );
}

/** One measure: what it is, its value against its limit, its grade, and where it fails. */
function Tile({
    measure,
    name,
}: {
    readonly measure: ProducedMeasure;
    readonly name: string;
}): ReactNode {
    const { t } = useTranslation();
    const limit = measureNumber(measure.limit, measure.unit);
    return (
        <li className="rounded-md border border-line p-4">
            <div className="flex items-start justify-between gap-2">
                <span className="text-sm">{name}</span>
                <Tag tone={HEALTH_TONE[measure.grade]}>{t(`${FIELD}.grade.${measure.grade}`)}</Tag>
            </div>
            <p className="mt-2 font-mono text-lg tabular-nums">
                {measureNumber(measure.value, measure.unit)}
            </p>
            <p className="text-xs text-ink-muted">
                {t(`${FIELD}.object.${measure.sense === 'at_least' ? 'atLeast' : 'atMost'}`, {
                    limit,
                })}
            </p>
            {measure.where.length > 0 && (
                <p className="mt-2 text-xs text-ink-muted">
                    {t(`${FIELD}.object.where`, { cells: measure.where.join(', ') })}
                </p>
            )}
        </li>
    );
}

/** The name of another object, as a link where it has a page. */
function RefLink({
    named,
    owner,
}: {
    readonly named: ProducedRef;
    readonly owner: ProducedObject;
}): ReactNode {
    const { t } = useTranslation();
    const to = producedRefPath(named, owner);
    return (
        <>
            {to === undefined ? (
                <span>{named.name}</span>
            ) : (
                <Link to={to} className="text-accent hover:text-accent-bright">
                    {named.name}
                </Link>
            )}
            {!named.inUse && (
                <span className="ml-2 text-xs text-ink-faint">
                    {t(`${FIELD}.object.notInUseRef`)}
                </span>
            )}
        </>
    );
}

/** The link to the data a message is about, where the message names data with a page. */
function MessageAbout({
    message,
    owner,
}: {
    readonly message: ProducedMessage;
    readonly owner: ProducedObject;
}): ReactNode {
    const to = messageAboutPath(message.about, owner);
    if (to === undefined || message.about === undefined) return null;
    return (
        <Link className="mt-1 inline-block text-accent" to={to}>
            {message.about.name}
        </Link>
    );
}

/**
 * How the last build of the object went: when it was built, its state, and the
 * measures that give the state its reason. A build does not record its messages
 * yet, and the tab says so in place of an empty list.
 */
export function BuildingTab({ found }: { readonly found: FoundObject }): ReactNode {
    const { t, has, language } = useTranslation();
    const nameOf = useMeasureName();
    const labelOf = (key: string, code: string): string =>
        has(`${FIELD}.object.${key}`) ? t(`${FIELD}.object.${key}`) : code;
    const { object } = found;
    if (object === undefined) return <Unknown found={found} />;
    const reasons = [
        ...object.measures
            .filter((measure) => measure.grade !== 'green')
            .map((measure) => ({ code: measure.code, grade: measure.grade, source: '', of: '' })),
        ...object.inherited.map((issue) => ({
            code: issue.measure,
            grade: issue.grade,
            source: issue.source.name,
            of: `${issue.source.kind}/${issue.source.subjectId}`,
        })),
    ];
    return (
        <div className="space-y-4">
            <dl className="grid gap-4 rounded-md border border-line p-4 sm:grid-cols-3">
                <div>
                    <dt className="text-xs uppercase tracking-wide text-ink-faint">
                        {t(`${FIELD}.object.builtAt`)}
                    </dt>
                    <dd className="font-mono text-sm">
                        {object.builtAt === '' ? '—' : formatDateTime(object.builtAt, language)}
                    </dd>
                </div>
                <div>
                    <dt className="text-xs uppercase tracking-wide text-ink-faint">
                        {t(`${FIELD}.object.asOf`)}
                    </dt>
                    <dd className="font-mono text-sm">
                        {object.asOf === '' ? '—' : formatDateTime(object.asOf, language)}
                    </dd>
                </div>
                <div>
                    <dt className="text-xs uppercase tracking-wide text-ink-faint">
                        {t(`${FIELD}.object.state`)}
                    </dt>
                    <dd>
                        <HealthMark object={object} />
                    </dd>
                </div>
            </dl>
            <section className="space-y-2">
                <h2 className="text-sm font-medium">{t(`${FIELD}.object.reason`)}</h2>
                {reasons.length === 0 ? (
                    <p className="text-sm text-ink-muted">{t(`${FIELD}.object.reasonNone`)}</p>
                ) : (
                    <ul className="space-y-1 text-sm">
                        {reasons.map((reason) => (
                            <li
                                key={`${reason.of}/${reason.code}`}
                                className="flex flex-wrap items-center gap-x-3"
                            >
                                <Tag tone={HEALTH_TONE[reason.grade]}>
                                    {t(`${FIELD}.grade.${reason.grade}`)}
                                </Tag>
                                <span>{nameOf(reason.code)}</span>
                                {reason.source !== '' && (
                                    <span className="text-xs text-ink-muted">
                                        {t(`${FIELD}.from`, { sources: reason.source })}
                                    </span>
                                )}
                            </li>
                        ))}
                    </ul>
                )}
            </section>
            <section className="space-y-2">
                <h2 className="text-sm font-medium">{t(`${FIELD}.object.messages`)}</h2>
                {object.messages.length === 0 ? (
                    <p className="text-sm text-ink-muted">{t(`${FIELD}.object.noMessages`)}</p>
                ) : (
                    <ul className="space-y-2 text-sm">
                        {object.messages.map((message) => (
                            <li
                                key={`${message.at}/${message.step}/${message.code}/${message.text}`}
                                className="rounded-md border border-line p-3"
                            >
                                <div className="flex flex-wrap items-center gap-x-3 gap-y-1">
                                    <Tag
                                        tone={
                                            HEALTH_TONE[
                                                message.severity === 'error' ? 'red' : 'amber'
                                            ]
                                        }
                                    >
                                        {t(`${FIELD}.object.severity_${message.severity}`)}
                                    </Tag>
                                    <span className="font-mono text-xs">
                                        {message.at === ''
                                            ? '—'
                                            : formatDateTime(message.at, language)}
                                    </span>
                                    <span className="text-xs text-ink-muted">
                                        {labelOf(`step_${message.step}`, message.step)}
                                    </span>
                                    <span className="text-xs text-ink-muted">
                                        {labelOf(`code_${message.code}`, message.code)}
                                    </span>
                                </div>
                                <p className="mt-1">{message.text}</p>
                                <MessageAbout message={message} owner={object} />
                            </li>
                        ))}
                    </ul>
                )}
            </section>
        </div>
    );
}

/**
 * The object between what it reads and what reads it. The inputs are the
 * object's own. The readers are found among the objects in use of its party:
 * each object that names this one as an input.
 */
export function MadeFromTab({ found }: { readonly found: FoundObject }): ReactNode {
    const { t } = useTranslation();
    const { object } = found;
    const partyId = object?.partyId ?? '';
    const others = useQuery({
        queryKey: partyObjectsKey(partyId),
        queryFn: () => api.producedObjects({ partyId, limit: MOST_OBJECTS }),
        enabled: object !== undefined && partyId !== '',
        retry: false,
    });
    if (object === undefined) return <Unknown found={found} />;
    const readers = (others.data?.objects ?? []).filter((one) =>
        one.inputs.some(
            (input) => input.kind === object.kind && input.subjectId === object.subjectId,
        ),
    );
    return (
        <div className="grid gap-6 lg:grid-cols-3">
            <section className="space-y-2">
                <h2 className="text-sm font-medium">{t(`${FIELD}.object.inputs`)}</h2>
                {object.inputs.length === 0 ? (
                    <p className="text-sm text-ink-muted">{t(`${FIELD}.object.inputsNone`)}</p>
                ) : (
                    <ul className="space-y-1 text-sm">
                        {object.inputs.map((input) => (
                            <li key={`${input.kind}/${input.subjectId}`}>
                                <RefLink named={input} owner={object} />
                                <span className="ml-2 text-xs text-ink-faint">
                                    {t(`${FIELD}.kind.${input.kind}`)}
                                </span>
                            </li>
                        ))}
                    </ul>
                )}
            </section>
            <section className="rounded-md border border-accent/40 p-4">
                <p className="text-xs uppercase tracking-wide text-ink-faint">
                    {t(`${FIELD}.kind.${object.kind}`)}
                </p>
                <p className="mt-1 font-medium">{object.name}</p>
                <p className="mt-2">
                    <HealthMark object={object} />
                </p>
            </section>
            <section className="space-y-2">
                <h2 className="text-sm font-medium">{t(`${FIELD}.object.readers`)}</h2>
                {others.isError ? (
                    <Notice tone="error">{others.error.message}</Notice>
                ) : others.isPending ? (
                    <p className="text-sm text-ink-muted">{t('common.loading')}</p>
                ) : readers.length === 0 ? (
                    <p className="text-sm text-ink-muted">{t(`${FIELD}.object.readersNone`)}</p>
                ) : (
                    <ul className="space-y-1 text-sm">
                        {readers.map((reader) => (
                            <li
                                key={`${reader.kind}/${reader.publishId}`}
                                className="flex flex-wrap items-center gap-x-2"
                            >
                                <Link
                                    to={producedPath(reader)}
                                    className="text-accent hover:text-accent-bright"
                                >
                                    {reader.name}
                                </Link>
                                <span className="text-xs text-ink-faint">
                                    {t(`${FIELD}.kind.${reader.kind}`)}
                                </span>
                                <HealthMark object={reader} />
                            </li>
                        ))}
                    </ul>
                )}
                {others.data !== undefined && others.data.total > others.data.objects.length && (
                    <p className="text-xs text-ink-faint">
                        {t(`${FIELD}.object.readersCut`, {
                            shown: others.data.objects.length,
                            total: others.data.total,
                        })}
                    </p>
                )}
            </section>
        </div>
    );
}
