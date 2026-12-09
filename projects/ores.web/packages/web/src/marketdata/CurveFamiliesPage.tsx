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

import { useState, type ReactNode } from 'react';
import { useSearchParams } from 'react-router';
import { useMutation, useQueries, useQuery, useQueryClient } from '@tanstack/react-query';
import { useHolds } from '../access/holds.js';
import { PERMISSION } from '../access/permissions.js';
import {
    api,
    type CurrencyCurveFamilies,
    type CurveFamilyBuild,
    type CurveFamilyMember,
} from '../api/client.js';
import { useTranslation } from '../i18n/Provider.js';
import { ReasonFields, useReason } from '../refdata/shared.js';
import { AreaTrail } from '../shell/AreaTrail.js';
import { ScreenFrame } from '../shell/ScreenFrame.js';
import { Button, Dialog, Notice, Tag } from '../ui/Primitives.js';
import { formatDateTime } from '../ui/Time.js';
import { familyGrid, memberStateOf, membersOf, type MemberState } from './curveFamilies.js';

function toneOf(state: MemberState): 'up' | 'accent' | 'warn' | 'down' | 'muted' {
    if (state === 'published') return 'up';
    if (state === 'candidate') return 'accent';
    if (state === 'blocked') return 'warn';
    if (state === 'failed') return 'down';
    return 'muted';
}

function StateTag({ member }: { readonly member: CurveFamilyMember }): ReactNode {
    const { t } = useTranslation();
    const state = memberStateOf(member);
    return <Tag tone={toneOf(state)}>{t(`marketdata.curveFamilies.state.${state}`)}</Tag>;
}

/** The families band: one row per funding basis the currency holds. */
function Families({
    answer,
    selected,
    onSelect,
}: {
    readonly answer: CurrencyCurveFamilies;
    readonly selected: string;
    readonly onSelect: (anchorId: string) => void;
}): ReactNode {
    const { t } = useTranslation();
    return (
        <section className="card p-4 space-y-3">
            <h2 className="text-lg font-medium">{t('marketdata.curveFamilies.families.title')}</h2>
            <table className="w-full text-sm">
                <thead className="text-left text-xs text-ink-faint">
                    <tr>
                        <th>{t('marketdata.curveFamilies.families.basis')}</th>
                        <th>{t('marketdata.curveFamilies.families.anchor')}</th>
                        <th>{t('marketdata.curveFamilies.families.members')}</th>
                        <th>{t('marketdata.curveFamilies.families.state')}</th>
                    </tr>
                </thead>
                <tbody>
                    {answer.families.map((family) => {
                        const anchor = answer.members.find(
                            (m) => m.config_id === family.anchor_config_id,
                        );
                        const isSelected = family.anchor_config_id === selected;
                        return (
                            <tr
                                key={family.anchor_config_id}
                                className={isSelected ? 'bg-accent/10' : undefined}
                            >
                                <td>
                                    <button
                                        type="button"
                                        className="text-accent hover:underline"
                                        aria-pressed={isSelected}
                                        onClick={() => onSelect(family.anchor_config_id)}
                                    >
                                        {family.funding_basis_code}
                                    </button>
                                </td>
                                <td className="font-mono text-xs">{family.anchor_name}</td>
                                <td className="tabular-nums">{family.member_count}</td>
                                <td>{anchor !== undefined && <StateTag member={anchor} />}</td>
                            </tr>
                        );
                    })}
                </tbody>
            </table>
        </section>
    );
}

/** The relations band: which member reads which, as the build plans them. */
function Relations({ answer }: { readonly answer: CurrencyCurveFamilies }): ReactNode {
    const { t } = useTranslation();
    const nameOf = (id: string): string =>
        answer.members.find((m) => m.config_id === id)?.name ?? id;
    const anchors = answer.families.map((f) => f.anchor_name);
    const blocked = answer.members.filter((m) => m.blocked_by !== '');
    return (
        <section className="card p-4 space-y-2">
            <h2 className="text-lg font-medium">{t('marketdata.curveFamilies.relations.title')}</h2>
            <p className="text-xs text-ink-faint">{t('marketdata.curveFamilies.relations.lead')}</p>
            <ul className="text-sm space-y-1">
                {anchors.map((name) => (
                    <li key={name}>
                        {t('marketdata.curveFamilies.relations.selfDiscounting', { name })}
                    </li>
                ))}
                {answer.edges.map((edge) => (
                    <li key={edge.config_id} className="font-mono text-xs">
                        {nameOf(edge.config_id)} → {nameOf(edge.input_config_id)}
                    </li>
                ))}
            </ul>
            {blocked.map((m) => (
                <Notice key={m.config_id} tone="warn">
                    {t('marketdata.curveFamilies.relations.blocked', {
                        name: m.name,
                        input: m.blocked_by,
                    })}
                </Notice>
            ))}
        </section>
    );
}

/** The family band: the selected family's members, their state, and the points each published. */
function Family({
    answer,
    anchorId,
}: {
    readonly answer: CurrencyCurveFamilies;
    readonly anchorId: string;
}): ReactNode {
    const { t, language } = useTranslation();
    const mayRemove = useHolds()(PERMISSION.curveBlueprintsDelete);
    const [removing, setRemoving] = useState<CurveFamilyMember | undefined>(undefined);
    const members = membersOf(answer.members, anchorId);
    const sets = useQueries({
        queries: members.map((member) => ({
            queryKey: ['curve-family-points', member.output_series_id],
            queryFn: () =>
                api.publishedCurveSets({
                    seriesId: member.output_series_id,
                    limit: 1,
                    includeCandidates: false,
                }),
            enabled: member.published_as_of !== null,
        })),
    });
    // The read counts its limit from the newest set and returns oldest first, so the last is the newest.
    const grid = familyGrid(sets.map((result) => result.data?.sets.at(-1)));
    const when = (at: string | null): string =>
        at === null ? t('marketdata.curveFamilies.member.never') : formatDateTime(at, language);
    return (
        <section className="card p-4 space-y-3 overflow-x-auto">
            <h2 className="text-lg font-medium">{t('marketdata.curveFamilies.family.title')}</h2>
            <p className="text-xs text-ink-faint">{t('marketdata.curveFamilies.family.lead')}</p>
            <table className="text-sm">
                <thead className="text-left text-xs text-ink-faint">
                    <tr>
                        <th>{t('marketdata.curveFamilies.family.pillar')}</th>
                        {members.map((m) => (
                            <th key={m.config_id} className="px-3 font-mono">
                                {m.name}
                            </th>
                        ))}
                    </tr>
                </thead>
                <tbody>
                    <tr>
                        <th className="text-left text-xs text-ink-faint">
                            {t('marketdata.curveFamilies.family.state')}
                        </th>
                        {members.map((m) => (
                            <td key={m.config_id} className="px-3">
                                <StateTag member={m} />
                                {m.candidate_failure !== '' && (
                                    <p className="text-xs text-ink-faint">{m.candidate_failure}</p>
                                )}
                            </td>
                        ))}
                    </tr>
                    <tr>
                        <th className="text-left text-xs text-ink-faint">
                            {t('marketdata.curveFamilies.family.published')}
                        </th>
                        {members.map((m) => (
                            <td key={m.config_id} className="px-3 text-xs">
                                {when(m.published_as_of)}
                            </td>
                        ))}
                    </tr>
                    <tr>
                        <th className="text-left text-xs text-ink-faint">
                            {t('marketdata.curveFamilies.family.built')}
                        </th>
                        {members.map((m) => (
                            <td key={m.config_id} className="px-3 text-xs">
                                {when(m.candidate_as_of)}
                            </td>
                        ))}
                    </tr>
                    {mayRemove && (
                        <tr>
                            <th />
                            {members.map((m) => (
                                <td key={m.config_id} className="px-3">
                                    <button
                                        type="button"
                                        className="text-xs text-accent hover:underline"
                                        onClick={() => setRemoving(m)}
                                    >
                                        {t('marketdata.curveFamilies.remove.action')}
                                    </button>
                                </td>
                            ))}
                        </tr>
                    )}
                    {grid.pillars.map((pillar, row) => (
                        <tr key={pillar}>
                            <th className="text-left font-mono text-xs">{pillar}</th>
                            {(grid.cells[row] ?? []).map((value, column) => (
                                <td
                                    key={members[column]?.config_id ?? column}
                                    className="px-3 tabular-nums font-mono text-xs"
                                >
                                    {value === '' ? '' : Number(value).toFixed(6)}
                                </td>
                            ))}
                        </tr>
                    ))}
                </tbody>
            </table>
            {removing !== undefined && (
                <RemoveMemberDialog
                    member={removing}
                    currency={answer.currency_code}
                    onClose={() => setRemoving(undefined)}
                />
            )}
        </section>
    );
}

/** Builds the currency's members now and says how each ended; nothing is published. */
function BuildBand({ currency }: { readonly currency: string }): ReactNode {
    const { t } = useTranslation();
    const queries = useQueryClient();
    const mayBuild = useHolds()(PERMISSION.curveBootstrapCompute);
    const build = useMutation({
        mutationFn: () => api.buildCurveFamilies(currency),
        onSuccess: () => void queries.invalidateQueries({ queryKey: ['curve-families', currency] }),
    });
    return (
        <section className="card p-4 space-y-3">
            <header className="flex flex-wrap items-baseline justify-between gap-2">
                <div>
                    <h2 className="text-lg font-medium">
                        {t('marketdata.curveFamilies.build.title')}
                    </h2>
                    <p className="text-xs text-ink-faint">
                        {t('marketdata.curveFamilies.build.lead')}
                    </p>
                </div>
                <Button disabled={!mayBuild || build.isPending} onClick={() => build.mutate()}>
                    {build.isPending
                        ? t('marketdata.curveFamilies.build.running')
                        : t('marketdata.curveFamilies.build.start')}
                </Button>
            </header>
            {build.error !== null && <Notice tone="error">{build.error.message}</Notice>}
            {build.data !== undefined && <BuildOutcomes build={build.data} />}
        </section>
    );
}

function BuildOutcomes({ build }: { readonly build: CurveFamilyBuild }): ReactNode {
    const { t } = useTranslation();
    const tone = (state: string): 'up' | 'warn' | 'down' =>
        state === 'solved' ? 'up' : state === 'deferred' ? 'warn' : 'down';
    return (
        <ul className="space-y-1 text-sm">
            {build.outcomes.map((outcome) => (
                <li key={outcome.config_id} className="flex flex-wrap items-baseline gap-2">
                    <span className="font-mono text-xs">{outcome.name}</span>
                    <Tag tone={tone(outcome.state)}>
                        {t(`marketdata.curveFamilies.build.state.${outcome.state}`)}
                    </Tag>
                    {outcome.reason !== '' && (
                        <span className="text-xs text-ink-faint">{outcome.reason}</span>
                    )}
                </li>
            ))}
        </ul>
    );
}

/** The question a removal asks: which member goes, and why. */
function RemoveMemberDialog({
    member,
    currency,
    onClose,
}: {
    readonly member: CurveFamilyMember;
    readonly currency: string;
    readonly onClose: () => void;
}): ReactNode {
    const { t } = useTranslation();
    const queries = useQueryClient();
    const reason = useReason('delete');
    const [commentary, setCommentary] = useState('');
    const missing = reason.needsCommentary && commentary.trim() === '';
    const remove = useMutation({
        mutationFn: () =>
            api.removeCurveFamilyMember(member.config_id, {
                reason_code: reason.code,
                commentary: commentary.trim(),
            }),
        onSuccess: () => {
            void queries.invalidateQueries({ queryKey: ['curve-families', currency] });
            onClose();
        },
    });
    return (
        <Dialog
            title={t('marketdata.curveFamilies.remove.title', { name: member.name })}
            name="remove-curve-family-member"
            onClose={onClose}
            footer={
                <>
                    <Button onClick={onClose}>{t('refdata.records.cancel')}</Button>
                    <Button
                        variant="danger"
                        disabled={reason.code === '' || missing || remove.isPending}
                        onClick={() => remove.mutate()}
                    >
                        {t('marketdata.curveFamilies.remove.confirm')}
                    </Button>
                </>
            }
        >
            <p className="text-sm">{t('marketdata.curveFamilies.remove.lead')}</p>
            <ReasonFields
                reason={reason}
                commentary={commentary}
                onCommentary={setCommentary}
                missing={missing}
            />
            {remove.error !== null && <Notice tone="error">{remove.error.message}</Notice>}
        </Dialog>
    );
}

export function CurveFamiliesPage(): ReactNode {
    const { t } = useTranslation();
    const [params, setParams] = useSearchParams();
    const currency = params.get('currency') ?? '';
    const answer = useQuery({
        queryKey: ['curve-families', currency],
        queryFn: () => api.curveFamilies(currency),
    });
    const trail = <AreaTrail area="marketdata" screen={t('marketdata.curveFamilies.title')} />;
    const frame = (children: ReactNode): ReactNode => (
        <ScreenFrame
            trail={trail}
            title={t('marketdata.curveFamilies.title')}
            description={t('marketdata.curveFamilies.lead')}
        >
            {children}
        </ScreenFrame>
    );
    if (answer.data === undefined) {
        return frame(
            answer.isError ? (
                <Notice tone="error">{answer.error.message}</Notice>
            ) : (
                <p className="text-sm text-ink-muted">{t('common.loading')}</p>
            ),
        );
    }
    const data = answer.data;
    const named = params.get('family') ?? '';
    const anchorId = data.families.some((f) => f.anchor_config_id === named)
        ? named
        : (data.families[0]?.anchor_config_id ?? '');
    const choose = (next: { currency?: string; family?: string }): void =>
        setParams({
            currency: next.currency ?? currency,
            ...(next.family !== undefined ? { family: next.family } : {}),
        });
    return frame(
        <div className="space-y-4">
            <label className="flex items-center gap-2 text-sm">
                <span>{t('marketdata.curveFamilies.currency')}</span>
                <select
                    value={currency}
                    onChange={(event) => choose({ currency: event.target.value })}
                    className="input w-auto"
                >
                    <option value="">{t('marketdata.curveFamilies.chooseCurrency')}</option>
                    {data.currencies.map((code) => (
                        <option key={code} value={code}>
                            {code}
                        </option>
                    ))}
                </select>
            </label>
            {currency === '' ? (
                <p className="text-sm text-ink-muted">{t('marketdata.curveFamilies.noCurrency')}</p>
            ) : data.families.length === 0 ? (
                <Notice tone="info">{t('marketdata.curveFamilies.noFamilies')}</Notice>
            ) : (
                <>
                    <Families
                        answer={data}
                        selected={anchorId}
                        onSelect={(family) => choose({ family })}
                    />
                    <Relations answer={data} />
                    <BuildBand currency={currency} />
                    {anchorId !== '' && <Family answer={data} anchorId={anchorId} />}
                </>
            )}
        </div>,
    );
}
