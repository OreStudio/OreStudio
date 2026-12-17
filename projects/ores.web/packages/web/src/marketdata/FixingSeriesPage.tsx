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
 */

/**
 * One item in the market data store, named by its oresmd URI: the series, the
 * fixings written against it and the feeds that carried them. This is the page
 * an oresmd link opens; the publisher and the feeds are provenance, not the item.
 */

import { toWireDate } from '@ores/wire-protocol/browser';
import { useState, type ReactNode } from 'react';
import { Link, useSearchParams } from 'react-router';
import { useMutation, useQuery, useQueryClient } from '@tanstack/react-query';
import { api, type FixingSeries } from '../api/client.js';
import { PERMISSION } from '../access/permissions.js';
import { useHolds } from '../access/holds.js';
import { useTranslation } from '../i18n/Provider.js';
import { useReason } from '../refdata/shared.js';
import { AreaTrail } from '../shell/AreaTrail.js';
import { PATHS } from '../shell/paths.js';
import {
    Button,
    Detail,
    Field,
    Input,
    Notice,
    PageHeader,
    Select,
    Tag,
    Textarea,
} from '../ui/Primitives.js';
import { LineChart, SERIES_COLOURS } from './LineChart.js';
import { methodOf } from './derivationKind.js';
import { MethodNote } from './MethodNote.js';
import { ProjectionPanel, projectionTarget } from './ProjectionPanel.js';
import { SeriesGenerator } from './seriesGenerator.js';
import { SeriesSources } from './seriesSources.js';

/** The most values the table lists; the count states the rest. */
const LATEST = 100;

/** The source a fixing carries when a party stated it rather than the source. */
const STATED_SOURCE = 'manual.operator';

/**
 * The form a party's operations manager states a day with, and the rule it obeys.
 *
 * The day, its value, the reason and an explanation travel together, because a
 * fixing that states nothing but a number leaves the record unable to say why the
 * platform never stated the day. A person without the fixing write permission does
 * not see the form at all: the server checks the permission again on every call.
 */
function StateDay({ uri }: { readonly uri: string }): ReactNode {
    const { t } = useTranslation();
    const queries = useQueryClient();
    const mayWrite = useHolds()(PERMISSION.fixingsWrite);
    const reason = useReason('amend', true);
    const [day, setDay] = useState('');
    const [value, setValue] = useState('');
    const [commentary, setCommentary] = useState('');
    const state = useMutation({
        mutationFn: () =>
            api.stateFixing({
                item: uri,
                fixingDate: day,
                value: value.trim(),
                reasonCode: reason.code,
                commentary: commentary.trim(),
            }),
        onSuccess: () => {
            setDay('');
            setValue('');
            setCommentary('');
        },
        onSettled: () => {
            void queries.invalidateQueries({ queryKey: ['fixing-series', uri] });
        },
    });
    if (!mayWrite) return null;
    // The reason list loads after the form draws, so the statement waits for it: a
    // day stated with no reason code is one the record cannot say why for.
    const ready =
        day !== '' && value.trim() !== '' && commentary.trim() !== '' && reason.code !== '';
    return (
        <section className="card space-y-4 p-6">
            <header className="space-y-1">
                <h2 className="text-sm font-medium">{t('marketdata.fixingSeries.state.title')}</h2>
                <span className="block text-xs text-ink-muted">
                    {t('marketdata.fixingSeries.state.lead')}
                </span>
            </header>
            <div className="grid gap-3 sm:grid-cols-2 lg:grid-cols-4">
                <Field label={t('marketdata.fixingSeries.state.day')}>
                    <Input type="date" value={day} onChange={(e) => setDay(e.target.value)} />
                </Field>
                <Field
                    label={t('marketdata.fixingSeries.state.value')}
                    hint={t('marketdata.fixingSeries.state.valueHint')}
                >
                    <Input
                        inputMode="decimal"
                        value={value}
                        onChange={(e) => setValue(e.target.value)}
                    />
                </Field>
                <Field label={t('marketdata.fixingSeries.state.reason')}>
                    <Select value={reason.code} onChange={(e) => reason.setCode(e.target.value)}>
                        {reason.reasons.map((one) => (
                            <option key={one.code} value={one.code}>
                                {one.description}
                            </option>
                        ))}
                    </Select>
                </Field>
                <Field label={t('marketdata.fixingSeries.state.commentary')}>
                    <Textarea
                        rows={1}
                        value={commentary}
                        onChange={(e) => setCommentary(e.target.value)}
                    />
                </Field>
            </div>
            <div className="flex items-center gap-3">
                <Button
                    size="sm"
                    pending={state.isPending}
                    disabled={!ready}
                    onClick={() => state.mutate()}
                >
                    {t('marketdata.fixingSeries.state.submit')}
                </Button>
                {state.error !== null && <Notice tone="error">{state.error.message}</Notice>}
                {state.isSuccess && (
                    <Notice tone="success">
                        {t('marketdata.fixingSeries.state.stated', { day: state.data.day })}
                    </Notice>
                )}
            </div>
        </section>
    );
}

/**
 * Releases one day the party stated, so the source's value shows again.
 *
 * A release is a write like the statement, so a person who may not write a fixing
 * is not offered it; the server refuses the call either way.
 */
function ReleaseDay({ uri, day }: { readonly uri: string; readonly day: string }): ReactNode {
    const { t } = useTranslation();
    const queries = useQueryClient();
    const mayWrite = useHolds()(PERMISSION.fixingsWrite);
    const release = useMutation({
        mutationFn: () => api.clearStatedFixing(uri, day),
        onSettled: () => {
            void queries.invalidateQueries({ queryKey: ['fixing-series', uri] });
        },
    });
    if (!mayWrite) return null;
    return (
        <>
            <Button
                size="sm"
                variant="ghost"
                pending={release.isPending}
                onClick={() => release.mutate()}
            >
                {t('marketdata.fixingSeries.release')}
            </Button>
            {release.error !== null && <Notice tone="error">{release.error.message}</Notice>}
        </>
    );
}

export function FixingSeriesPage(): ReactNode {
    const { t } = useTranslation();
    const [params] = useSearchParams();
    const uri = params.get('uri') ?? '';
    const projected = projectionTarget(uri);
    const label = params.get('label') ?? '';
    const provider = params.get('provider') ?? '';
    /*
     * The page states the item, not the shape of the page: a reader arrives
     * from a list that named the item, so the name they clicked is the name the
     * page and the trail keep. The URI stands in for a name an address did not
     * carry, because a name invented here would be a different one.
     */
    const item = label !== '' ? label : uri;
    const isFixing = uri.includes('type=fixing');
    const query = useQuery({
        queryKey: provider === '' ? ['fixing-series', uri] : ['fixing-series', uri, provider],
        queryFn: () => api.fixingSeries(uri, provider),
        enabled: uri !== '',
    });
    const trail =
        uri === '' ? (
            <AreaTrail area="marketdata" screen={t('marketdata.fixingSeries.title')} />
        ) : (
            <AreaTrail
                area="marketdata"
                steps={
                    isFixing
                        ? [
                              {
                                  label: t('marketdata.fixingObservations.title'),
                                  to: PATHS.fixingObservations,
                              },
                          ]
                        : []
                }
                screen={item}
            />
        );
    const back = isFixing ? PATHS.fixingObservations : '/market-data';
    const backLabel = isFixing
        ? t('marketdata.fixingSeries.backToObservations')
        : t('marketdata.fixingSeries.back');
    const data = query.data;
    return (
        <div className="space-y-6">
            <div>
                {trail}
                <PageHeader
                    title={uri === '' ? t('marketdata.fixingSeries.title') : item}
                    description={t('marketdata.fixingSeries.lead')}
                />
            </div>
            {uri === '' ? (
                <Notice tone="warn">{t('marketdata.fixingSeries.noUri')}</Notice>
            ) : query.isError ? (
                <Notice tone="error">{query.error.message}</Notice>
            ) : query.isPending ? (
                <p className="text-sm text-ink-muted">{t('common.loading')}</p>
            ) : data?.series == null ? (
                <Notice tone="warn">{t('marketdata.fixingSeries.notStored', { uri })}</Notice>
            ) : (
                <>
                    <section className="card space-y-4 p-6">
                        <p className="break-all font-mono text-xs text-ink-muted">{uri}</p>
                        <dl className="grid gap-x-6 gap-y-3 sm:grid-cols-2 lg:grid-cols-4">
                            <Detail
                                label={t('marketdata.fixingSeries.columns.provider')}
                                value={data.publisher?.name ?? data.series.provider_code}
                            />
                            <Detail
                                label={t('marketdata.fixingSeries.columns.derivation')}
                                value={
                                    data.series.derivation_kind === 'OBSERVED'
                                        ? t('marketdata.fixingSeries.observed')
                                        : methodOf(data.series.derivation_kind)
                                }
                            />
                            <Detail
                                label={t('marketdata.fixingSeries.columns.first')}
                                value={
                                    data.values?.first === '' ? '—' : (data.values?.first ?? '—')
                                }
                                mono
                            />
                            <Detail
                                label={t('marketdata.fixingSeries.columns.last')}
                                value={data.values?.last === '' ? '—' : (data.values?.last ?? '—')}
                                mono
                            />
                            <Detail
                                label={t('marketdata.fixingSeries.columns.count')}
                                value={(data.values?.count ?? 0).toLocaleString()}
                                mono
                            />
                        </dl>
                        {(data.values?.rows.length ?? 0) === 0 ? (
                            <p className="text-sm text-ink-muted">
                                {t('marketdata.fixingSeries.noValues')}
                            </p>
                        ) : (
                            <>
                                <LineChart
                                    label={t('marketdata.fixingSeries.chart', { item })}
                                    xs={(data.values?.rows ?? []).map((row) =>
                                        Date.parse(`${row.date}T12:00:00Z`),
                                    )}
                                    xFormat={(epoch) => toWireDate(new Date(epoch))}
                                    format={(value) =>
                                        Math.abs(value) >= 100
                                            ? value.toFixed(2)
                                            : value.toPrecision(5)
                                    }
                                    series={[
                                        {
                                            points: (data.values?.rows ?? []).map((row) =>
                                                Number(row.value),
                                            ),
                                            colour: SERIES_COLOURS[0] ?? 'var(--color-accent)',
                                            strong: true,
                                            fill: true,
                                        },
                                    ]}
                                />
                                <table className="w-full text-sm">
                                    <thead className="text-left text-xs text-ink-faint">
                                        <tr>
                                            <th className="py-1 font-normal">
                                                {t('marketdata.fixingSeries.columns.date')}
                                            </th>
                                            <th className="py-1 text-right font-normal">
                                                {t('marketdata.fixingSeries.columns.value')}
                                            </th>
                                            <th className="py-1 text-right font-normal">
                                                {t('marketdata.fixingSeries.columns.source')}
                                            </th>
                                        </tr>
                                    </thead>
                                    <tbody>
                                        {[...(data.values?.rows ?? [])]
                                            .reverse()
                                            .slice(0, LATEST)
                                            .map((row) => (
                                                <tr
                                                    key={row.date}
                                                    className="border-t border-line-subtle"
                                                >
                                                    <td className="py-1 font-mono text-xs">
                                                        {row.date}
                                                    </td>
                                                    <td className="py-1 text-right font-mono text-xs tabular-nums">
                                                        {row.value}
                                                    </td>
                                                    {/* A day a party stated reads as its own, so no
                                                        reader mistakes it for one the source stated. */}
                                                    <td className="py-1 text-right text-xs">
                                                        {row.source === STATED_SOURCE ? (
                                                            <span className="inline-flex items-center gap-2">
                                                                <Tag tone="warn" small>
                                                                    {t(
                                                                        'marketdata.fixingSeries.stated',
                                                                    )}
                                                                </Tag>
                                                                <ReleaseDay
                                                                    uri={uri}
                                                                    day={row.date}
                                                                />
                                                            </span>
                                                        ) : (
                                                            <span className="text-ink-faint">
                                                                {row.source === ''
                                                                    ? '—'
                                                                    : row.source}
                                                            </span>
                                                        )}
                                                    </td>
                                                </tr>
                                            ))}
                                    </tbody>
                                </table>
                            </>
                        )}
                    </section>
                    <StateDay uri={uri} />
                    <MethodNote
                        kind={data.series.derivation_kind}
                        version={data.series.derivation_config_version}
                    />
                    {data.series.derivation_kind === 'IR_VOL_DERIVATION' && projected && (
                        <ProjectionPanel target={projected} />
                    )}
                    <SeriesSources
                        sources={data.sources}
                        asOf={data.sources_as_of}
                        read={data.sources_read}
                        derived={data.series.derivation_kind !== 'OBSERVED'}
                    />
                    <SeriesGenerator
                        uri={data.series.oresmd_uri}
                        provider={data.series.provider_code}
                    />
                    <section className="card space-y-3 p-6">
                        <h2 className="text-sm font-medium">
                            {t('marketdata.fixingSeries.provenance')}
                        </h2>
                        {data.feeds.length === 0 ? (
                            <p className="text-sm text-ink-muted">
                                {t('marketdata.fixingSeries.noFeeds')}
                            </p>
                        ) : (
                            <table className="w-full text-sm">
                                <thead className="text-left text-xs text-ink-faint">
                                    <tr>
                                        <th className="py-1 font-normal">
                                            {t('marketdata.fixingSeries.columns.feed')}
                                        </th>
                                        <th className="py-1 font-normal">
                                            {t('marketdata.fixingSeries.columns.service')}
                                        </th>
                                        <th className="py-1 font-normal">
                                            {t('marketdata.fixingSeries.columns.session')}
                                        </th>
                                        <th className="py-1 font-normal">
                                            {t('marketdata.fixingSeries.columns.supplier')}
                                        </th>
                                    </tr>
                                </thead>
                                <tbody>
                                    {data.feeds.map((feed) => (
                                        <tr key={feed.id} className="border-t border-line-subtle">
                                            <td className="py-1 font-mono text-xs">
                                                <Link
                                                    to={`/market-data/connectivity?feed=${encodeURIComponent(
                                                        feed.id,
                                                    )}`}
                                                    className="text-accent hover:underline"
                                                >
                                                    {feed.name}
                                                </Link>
                                            </td>
                                            <td className="py-1 text-xs">{feed.service}</td>
                                            <td className="py-1 font-mono text-xs">
                                                {feed.session_code}
                                            </td>
                                            <td className="py-1 text-xs">{feed.supplier_name}</td>
                                        </tr>
                                    ))}
                                </tbody>
                            </table>
                        )}
                    </section>
                </>
            )}
            <Link to={back} className="text-sm text-accent hover:underline">
                {backLabel}
            </Link>
        </div>
    );
}
