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
 *
 */

import { useState, type ReactNode } from 'react';
import { useMutation, useQuery, useQueryClient } from '@tanstack/react-query';
import { Link, useSearchParams } from 'react-router';
import { api, type PartyFixing } from '../api/client.js';
import { useTranslation } from '../i18n/Provider.js';
import { AreaTrail } from '../shell/AreaTrail.js';
import { requestPath } from '../shell/paths.js';
import {
    Button,
    cx,
    Detail,
    Dialog,
    Field,
    Input,
    Notice,
    PageHeader,
    Select,
    Tag,
    Textarea,
} from '../ui/Primitives.js';
import { formatDateTime } from '../ui/Time.js';
import {
    approvedByPolicy,
    assetClassesOf,
    assetClassName,
    assetClassOf,
    canWithdraw,
    filtered,
    groupOf,
    isDecimal,
    waitingByClass,
    withdrawalWaits,
    type FixingGroup,
} from './fixingsManager.js';

/**
 * The fixings manager: what one party's trades fix on, where the party decided.
 *
 * One row is one statement, and the request that states it is its identity. A
 * day stated twice is two rows, one in force and one overridden, so the
 * history of a day is read here. The state is the server's, taken from the read
 * a valuation uses.
 *
 * The page states a fixing and asks for an authorised one to leave force. It
 * decides neither: each act raises a request a second person answers in the
 * requests, and the row opens that request. The platform's value stands beside
 * the party's and is never written here.
 *
 * The first choice is the asset class, because each desk works its own
 * fixings. The page names no class itself: it offers every class the party's
 * fixings and the platform's series hold.
 */

type Translate = ReturnType<typeof useTranslation>['t'];

const KNOWN_STATES = [
    'waiting',
    'held',
    'in_force',
    'overridden',
    'out_of_force',
    'declined',
    'withdrawn',
    'expired',
] as const;

/** The state as a person reads it; a state this build does not know keeps its code. */
function stateLabel(t: Translate, fixing: PartyFixing): string {
    if (fixing.state === 'in_force' && approvedByPolicy(fixing)) {
        return t('operations.fixingsManager.state.in_force_by_policy');
    }
    return (KNOWN_STATES as readonly string[]).includes(fixing.state)
        ? t(`operations.fixingsManager.state.${fixing.state}`)
        : fixing.state;
}

function StateCell({ fixing }: { readonly fixing: PartyFixing }): ReactNode {
    const { t } = useTranslation();
    const group = groupOf(fixing);
    const tone = group === 'waiting' ? 'warn' : group === 'in_force' ? 'up' : 'muted';
    return (
        <>
            <Tag tone={tone} small>
                {stateLabel(t, fixing)}
            </Tag>
            {withdrawalWaits(fixing) && (
                <p className="mt-1 text-xs text-ink-faint">
                    <Link
                        className="hover:underline"
                        to={requestPath(fixing.withdrawal.request_id)}
                    >
                        {t('operations.fixingsManager.withdrawalWaits')}
                    </Link>
                </p>
            )}
        </>
    );
}

/** The two filter rows are sets of buttons, one pressed. */
function Choice({
    pressed,
    onClick,
    children,
}: {
    readonly pressed: boolean;
    readonly onClick: () => void;
    readonly children: ReactNode;
}): ReactNode {
    return (
        <button
            type="button"
            aria-pressed={pressed}
            onClick={onClick}
            className={cx(
                'rounded-md border px-3 py-1 text-sm transition-colors',
                pressed
                    ? 'border-accent bg-accent/10 text-ink'
                    : 'border-line text-ink-muted hover:border-line-strong',
            )}
        >
            {children}
        </button>
    );
}

/**
 * The dialog that states a fixing.
 *
 * The fixing is picked from the ones the page knows, in the class it shows: the
 * series the platform holds, where this person may read them, and the fixings
 * the party already stated. A person who may not read the platform's series, or
 * who needs a fixing neither list holds, names it by its address.
 *
 * The sentence above the buttons says what the act does before the person
 * asks: the value reaches this party's trades alone, a second person must
 * approve it, and the platform's value is not changed.
 */
const ANOTHER = 'another';

function StateDialog({
    series,
    onClose,
}: {
    readonly series: readonly { readonly uri: string; readonly label: string }[];
    readonly onClose: () => void;
}): ReactNode {
    const { t } = useTranslation();
    const queries = useQueryClient();
    const reasons = useQuery({
        queryKey: ['fixing-reasons', 'state'],
        queryFn: () => api.fixingReasons('state'),
    });
    const [picked, setPicked] = useState(series[0]?.uri ?? ANOTHER);
    const [typed, setTyped] = useState('');
    const uri = picked === ANOTHER ? typed.trim() : picked;
    const addressError =
        picked === ANOTHER && typed.trim() !== '' && assetClassOf(typed.trim()) === ''
            ? t('operations.fixingsManager.stateDialog.addressNotOne')
            : undefined;
    const [day, setDay] = useState('');
    const [value, setValue] = useState('');
    const [reason, setReason] = useState('');
    const [explanation, setExplanation] = useState('');
    const state = useMutation({
        mutationFn: () =>
            api.statePartyFixing({
                oresmdUri: uri,
                fixingDate: day,
                value: value.trim(),
                reasonCode: reason,
                explanation: explanation.trim(),
            }),
        onSuccess: async () => {
            await queries.invalidateQueries({ queryKey: ['party-fixings'] });
            onClose();
        },
    });
    const valueError =
        value.trim() !== '' && !isDecimal(value)
            ? t('operations.fixingsManager.stateDialog.valueNotDecimal')
            : undefined;
    const ready =
        assetClassOf(uri) !== '' &&
        day !== '' &&
        isDecimal(value) &&
        reason !== '' &&
        explanation.trim() !== '';
    return (
        <Dialog
            title={t('operations.fixingsManager.stateDialog.title')}
            name="state-party-fixing"
            onClose={onClose}
            footer={
                <>
                    <Button onClick={onClose}>{t('common.cancel')}</Button>
                    <Button
                        variant="primary"
                        disabled={!ready}
                        pending={state.isPending}
                        onClick={() => state.mutate()}
                    >
                        {t('operations.fixingsManager.stateDialog.submit')}
                    </Button>
                </>
            }
        >
            {state.isError && <Notice tone="error">{state.error.message}</Notice>}
            <div className="space-y-3">
                <Field label={t('operations.fixingsManager.stateDialog.fixing')}>
                    <Select value={picked} onChange={(event) => setPicked(event.target.value)}>
                        {series.map((one) => (
                            <option key={one.uri} value={one.uri}>
                                {one.label}
                            </option>
                        ))}
                        <option value={ANOTHER}>
                            {t('operations.fixingsManager.stateDialog.another')}
                        </option>
                    </Select>
                </Field>
                {picked === ANOTHER && (
                    <Field
                        label={t('operations.fixingsManager.stateDialog.address')}
                        hint={t('operations.fixingsManager.stateDialog.addressHint')}
                        {...(addressError === undefined ? {} : { error: addressError })}
                    >
                        <Input
                            className="font-mono"
                            value={typed}
                            aria-invalid={addressError !== undefined}
                            onChange={(event) => setTyped(event.target.value)}
                        />
                    </Field>
                )}
                <div className="grid gap-3 sm:grid-cols-2">
                    <Field label={t('operations.fixingsManager.stateDialog.day')}>
                        <Input
                            type="date"
                            value={day}
                            onChange={(event) => setDay(event.target.value)}
                        />
                    </Field>
                    <Field
                        label={t('operations.fixingsManager.stateDialog.value')}
                        hint={t('operations.fixingsManager.stateDialog.valueHint')}
                        {...(valueError === undefined ? {} : { error: valueError })}
                    >
                        <Input
                            inputMode="decimal"
                            value={value}
                            aria-invalid={valueError !== undefined}
                            onChange={(event) => setValue(event.target.value)}
                        />
                    </Field>
                </div>
                <Field label={t('operations.fixingsManager.stateDialog.reason')}>
                    <Select value={reason} onChange={(event) => setReason(event.target.value)}>
                        <option value="">
                            {t('operations.fixingsManager.stateDialog.chooseReason')}
                        </option>
                        {(reasons.data ?? []).map((one) => (
                            <option key={one.code} value={one.code}>
                                {one.description}
                            </option>
                        ))}
                    </Select>
                </Field>
                <Field
                    label={t('operations.fixingsManager.stateDialog.explanation')}
                    hint={t('operations.fixingsManager.stateDialog.explanationHint')}
                >
                    <Textarea
                        rows={3}
                        maxLength={500}
                        value={explanation}
                        onChange={(event) => setExplanation(event.target.value)}
                    />
                </Field>
                <p className="text-sm text-ink-muted">
                    {t('operations.fixingsManager.stateDialog.effect')}
                </p>
            </div>
        </Dialog>
    );
}

/**
 * The dialog that asks for a fixing to leave force.
 *
 * The fixing stays in force until a second person approves, and the sentence
 * says so, because a person who withdraws expects the value to be gone.
 */
function WithdrawDialog({
    fixing,
    label,
    onClose,
}: {
    readonly fixing: PartyFixing;
    readonly label: string;
    readonly onClose: () => void;
}): ReactNode {
    const { t } = useTranslation();
    const queries = useQueryClient();
    const reasons = useQuery({
        queryKey: ['fixing-reasons', 'withdraw'],
        queryFn: () => api.fixingReasons('withdraw'),
    });
    const [reason, setReason] = useState('');
    const [explanation, setExplanation] = useState('');
    const withdraw = useMutation({
        mutationFn: () =>
            api.withdrawPartyFixing({
                fixingRequestId: fixing.request_id,
                reasonCode: reason,
                explanation: explanation.trim(),
            }),
        onSuccess: async () => {
            await queries.invalidateQueries({ queryKey: ['party-fixings'] });
            onClose();
        },
    });
    return (
        <Dialog
            title={t('operations.fixingsManager.withdrawDialog.title')}
            name="withdraw-party-fixing"
            onClose={onClose}
            footer={
                <>
                    <Button onClick={onClose}>{t('common.cancel')}</Button>
                    <Button
                        variant="danger"
                        disabled={reason === '' || explanation.trim() === ''}
                        pending={withdraw.isPending}
                        onClick={() => withdraw.mutate()}
                    >
                        {t('operations.fixingsManager.withdrawDialog.submit')}
                    </Button>
                </>
            }
        >
            {withdraw.isError && <Notice tone="error">{withdraw.error.message}</Notice>}
            <div className="space-y-3">
                <dl className="grid gap-3 sm:grid-cols-3">
                    <Detail label={t('operations.fixingsManager.columns.fixing')} value={label} />
                    <Detail
                        label={t('operations.fixingsManager.columns.day')}
                        value={fixing.fixing_date}
                        mono
                    />
                    <Detail
                        label={t('operations.fixingsManager.columns.value')}
                        value={fixing.value}
                        mono
                    />
                </dl>
                <Field label={t('operations.fixingsManager.withdrawDialog.reason')}>
                    <Select value={reason} onChange={(event) => setReason(event.target.value)}>
                        <option value="">
                            {t('operations.fixingsManager.stateDialog.chooseReason')}
                        </option>
                        {(reasons.data ?? []).map((one) => (
                            <option key={one.code} value={one.code}>
                                {one.description}
                            </option>
                        ))}
                    </Select>
                </Field>
                <Field label={t('operations.fixingsManager.withdrawDialog.explanation')}>
                    <Textarea
                        rows={3}
                        maxLength={500}
                        value={explanation}
                        onChange={(event) => setExplanation(event.target.value)}
                    />
                </Field>
                <p className="text-sm text-ink-muted">
                    {t('operations.fixingsManager.withdrawDialog.effect')}
                </p>
            </div>
        </Dialog>
    );
}

function FixingRow({
    fixing,
    label,
    reason,
    onWithdraw,
}: {
    readonly fixing: PartyFixing;
    readonly label: string;
    readonly reason: string;
    readonly onWithdraw: () => void;
}): ReactNode {
    const { t, language } = useTranslation();
    return (
        <tr className={groupOf(fixing) === 'ended' ? 'text-ink-muted' : undefined}>
            <td className="px-3 py-2">
                {label === fixing.oresmd_uri ? (
                    <span className="break-all font-mono text-xs text-ink">{label}</span>
                ) : (
                    <>
                        <span className="font-medium text-ink">{label}</span>
                        <p className="break-all font-mono text-xs text-ink-faint">
                            {fixing.oresmd_uri}
                        </p>
                    </>
                )}
            </td>
            <td className="px-3 py-2">
                <Tag tone="muted" small>
                    {assetClassName(fixing.asset_class)}
                </Tag>
            </td>
            <td className="px-3 py-2 whitespace-nowrap tabular-nums">{fixing.fixing_date}</td>
            <td className="px-3 py-2 tabular-nums">{fixing.value}</td>
            <td className="px-3 py-2 tabular-nums">
                {fixing.platform_value === '' ? (
                    <span className="text-ink-faint">
                        {fixing.platform_reason === 'not_subscribed'
                            ? t('operations.fixingsManager.notSubscribed')
                            : fixing.platform_reason === 'before_subscription'
                              ? t('operations.fixingsManager.beforeSubscription')
                              : t('operations.fixingsManager.noPlatformDay')}
                    </span>
                ) : (
                    fixing.platform_value
                )}
            </td>
            <td className="px-3 py-2">
                <StateCell fixing={fixing} />
            </td>
            <td className="px-3 py-2">
                {fixing.stated_by}
                <p className="text-xs text-ink-faint">
                    {formatDateTime(fixing.stated_at, language)}
                </p>
            </td>
            <td className="px-3 py-2">
                {reason}
                <p className="text-xs text-ink-faint">{fixing.explanation}</p>
            </td>
            <td className="px-3 py-2 text-right whitespace-nowrap">
                <Link
                    className="text-sm text-ink-muted hover:underline"
                    to={requestPath(fixing.request_id)}
                >
                    {t('operations.fixingsManager.openRequest')}
                </Link>
                {canWithdraw(fixing) && (
                    <Button size="sm" className="ml-3" onClick={onWithdraw}>
                        {t('operations.fixingsManager.withdraw')}
                    </Button>
                )}
            </td>
        </tr>
    );
}

export function FixingsManagerPage(): ReactNode {
    const { t, plural } = useTranslation();
    const [params, setParams] = useSearchParams();
    const assetClass = params.get('class') ?? '';
    const group = (params.get('show') ?? 'all') as FixingGroup | 'all';
    const find = params.get('find') ?? '';
    const [stating, setStating] = useState(false);
    const [withdrawing, setWithdrawing] = useState<PartyFixing | null>(null);

    // Every class is read once and narrowed here, so the choice of a class costs
    // no read and the count of what waits is the party's, not one desk's.
    const fixings = useQuery({
        queryKey: ['party-fixings'],
        queryFn: () => api.partyFixings(''),
    });
    const observed = useQuery({
        queryKey: ['fixing-observations', '', '', ''],
        queryFn: () => api.fixingObservations({}),
        retry: false,
    });
    const all = fixings.data ?? [];
    const reasons = useQuery({
        queryKey: ['fixing-reasons', 'all'],
        queryFn: async () => [
            ...(await api.fixingReasons('state')),
            ...(await api.fixingReasons('withdraw')),
        ],
    });

    // The platform's series name a fixing, where this person may read them. A
    // person who may not still picks among the fixings the party already stated.
    const named = new Map(
        (observed.data ?? []).map((one) => [one.oresmd_uri, one.index_label] as const),
    );
    for (const one of all) {
        if (!named.has(one.oresmd_uri)) {
            named.set(one.oresmd_uri, one.oresmd_uri);
        }
    }
    const series = [...named.entries()].map(([uri, label]) => ({ uri, label }));
    const labels = named;
    const labelOf = (uri: string) => labels.get(uri) ?? uri;
    const reasonOf = (code: string) =>
        (reasons.data ?? []).find((one) => one.code === code)?.description ?? code;

    const classes = assetClassesOf(
        all,
        series.map((one) => one.uri),
    );
    const inClass = assetClass === '' ? all : all.filter((one) => one.asset_class === assetClass);
    const rows = filtered(inClass, group, find, labelOf);
    const offered =
        assetClass === '' ? series : series.filter((one) => assetClassOf(one.uri) === assetClass);
    const waiting = waitingByClass(all);
    const waitingTotal = [...waiting.values()].reduce((sum, count) => sum + count, 0);

    const choose = (name: string, value: string) => {
        const next = new URLSearchParams(params);
        if (value === '') {
            next.delete(name);
        } else {
            next.set(name, value);
        }
        setParams(next, { replace: true });
    };

    return (
        <div className="space-y-6">
            <div className="flex flex-wrap items-start justify-between gap-3">
                <div>
                    <AreaTrail area="operations" screen={t('operations.screens.fixingsManager')} />
                    <PageHeader
                        title={t('operations.fixingsManager.title')}
                        description={t('operations.fixingsManager.lead')}
                    />
                </div>
                <div className="flex gap-2">
                    <Button
                        icon="refresh"
                        onClick={() => void fixings.refetch()}
                        pending={fixings.isFetching}
                    >
                        {t('common.refresh')}
                    </Button>
                    <Button variant="primary" onClick={() => setStating(true)}>
                        {t('operations.fixingsManager.stateFixing')}
                    </Button>
                </div>
            </div>
            {waitingTotal > 0 && (
                <Notice tone="warn">
                    {plural('operations.fixingsManager.waiting', waitingTotal, {
                        byClass: [...waiting.entries()]
                            .sort(([a], [b]) => a.localeCompare(b))
                            .map(([code, count]) => `${count} ${assetClassName(code)}`)
                            .join(', '),
                    })}
                </Notice>
            )}
            <section className="card space-y-4 p-6">
                <div className="flex flex-wrap items-center gap-2">
                    <Choice pressed={assetClass === ''} onClick={() => choose('class', '')}>
                        {t('operations.fixingsManager.allAssetClasses')}
                    </Choice>
                    {classes.map((code) => (
                        <Choice
                            key={code}
                            pressed={assetClass === code}
                            onClick={() => choose('class', code)}
                        >
                            {assetClassName(code)}
                        </Choice>
                    ))}
                    <span aria-hidden className="mx-1 text-ink-faint">
                        ·
                    </span>
                    {(['all', 'waiting', 'in_force', 'ended'] as const).map((one) => (
                        <Choice
                            key={one}
                            pressed={group === one}
                            onClick={() => choose('show', one === 'all' ? '' : one)}
                        >
                            {t(`operations.fixingsManager.groups.${one}`)}
                        </Choice>
                    ))}
                    <div className="ml-auto w-56">
                        <Input
                            type="search"
                            aria-label={t('operations.fixingsManager.find')}
                            placeholder={t('operations.fixingsManager.find')}
                            value={find}
                            onChange={(event) => choose('find', event.target.value)}
                        />
                    </div>
                </div>
                {fixings.isError ? (
                    <Notice tone="error">{fixings.error.message}</Notice>
                ) : fixings.isPending ? (
                    <p className="text-sm text-ink-muted">{t('common.loading')}</p>
                ) : all.length === 0 ? (
                    <Notice tone="info">{t('operations.fixingsManager.none')}</Notice>
                ) : rows.length === 0 ? (
                    <Notice tone="info">{t('operations.fixingsManager.noneShown')}</Notice>
                ) : (
                    <div className="overflow-x-auto">
                        <table className="w-full text-sm">
                            <thead>
                                <tr className="border-b border-line-subtle text-left text-xs uppercase text-ink-faint">
                                    {(
                                        [
                                            'fixing',
                                            'assetClass',
                                            'day',
                                            'value',
                                            'platformValue',
                                            'state',
                                            'stated',
                                            'reason',
                                        ] as const
                                    ).map((column) => (
                                        <th key={column} className="px-3 py-2">
                                            {t(`operations.fixingsManager.columns.${column}`)}
                                        </th>
                                    ))}
                                    <th className="px-3 py-2" />
                                </tr>
                            </thead>
                            <tbody>
                                {rows.map((one) => (
                                    <FixingRow
                                        key={one.request_id}
                                        fixing={one}
                                        label={labelOf(one.oresmd_uri)}
                                        reason={reasonOf(one.reason_code)}
                                        onWithdraw={() => setWithdrawing(one)}
                                    />
                                ))}
                            </tbody>
                        </table>
                    </div>
                )}
                <div className="space-y-1 text-xs text-ink-faint">
                    <p>{t('operations.fixingsManager.legendInForce')}</p>
                    <p>{t('operations.fixingsManager.legendEnded')}</p>
                    <p>{t('operations.fixingsManager.legendPlatform')}</p>
                </div>
            </section>
            {stating && <StateDialog series={offered} onClose={() => setStating(false)} />}
            {withdrawing !== null && (
                <WithdrawDialog
                    fixing={withdrawing}
                    label={labelOf(withdrawing.oresmd_uri)}
                    onClose={() => setWithdrawing(null)}
                />
            )}
        </div>
    );
}
