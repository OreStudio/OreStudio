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

import { useMutation, useQuery, useQueryClient } from '@tanstack/react-query';
import { useState, type ReactNode } from 'react';
import { Link, useNavigate, useParams } from 'react-router';
import { useTranslation } from '../i18n/Provider.js';
import { PATHS, personPath } from '../shell/paths.js';
import { formatDateTime } from '../ui/Time.js';
import { api } from '../api/client.js';
import { decisionRefusal, signUps } from '../api/signUps.js';
import { Button, Detail, Field, Input, Notice, Select } from '../ui/Primitives.js';
import { displayName } from './names.js';
import { roleLabel } from './words.js';
import { RecordHeader } from '../refdata/records.js';

/**
 * The decision on a waiting sign-up, on a page of its own.
 *
 * The decision has four parts, and each needs room the record page cannot give
 * it: who the person is and what the provider proved, the parties and the roles
 * the account starts with, the reason the record keeps, and a review that
 * restates what approving writes. The parts are steps rather than one long form,
 * so a decider moving between them keeps their answers.
 *
 * The parts are not a sequence a person must walk: a decider who already knows
 * the roles goes straight to them. The decision itself is taken on the review
 * alone, so nobody approves or refuses before reading what the decision writes.
 * What it still needs is said beside the buttons, because a control that cannot
 * be used owes the reader a reason.
 */
export function SignOffPage(): ReactNode {
    const { t, language } = useTranslation();
    const navigate = useNavigate();
    const queries = useQueryClient();
    const { username = '' } = useParams();
    const account = useQuery({
        queryKey: ['account', username],
        queryFn: () => api.account(username),
        meta: { quiet: true },
    });

    if (account.isPending) {
        return <p className="text-sm text-ink-muted">{t('common.loading')}</p>;
    }
    if (account.isError) {
        return <Notice tone="error">{account.error.message}</Notice>;
    }
    if (account.data === null) {
        return <Notice tone="warn">{t('access.person.notFound')}</Notice>;
    }
    if (account.data.accountStatus !== 'pending') {
        return <Notice tone="warn">{t('access.signOff.noLongerWaits')}</Notice>;
    }
    return (
        <Decision
            account={account.data}
            onDone={() => {
                void queries.invalidateQueries({ queryKey: ['account', username] });
                void navigate(personPath(username));
            }}
        />
    );
}

function Decision({
    account,
    onDone,
}: {
    readonly account: import('@ores/wire-protocol/browser').Account;
    readonly onDone: () => void;
}): ReactNode {
    const { t, language, plural } = useTranslation();
    const [step, setStep] = useState(0);
    const [partyIds, setPartyIds] = useState<readonly string[]>([]);
    const [roleIds, setRoleIds] = useState<readonly string[]>([]);
    const [partySearch, setPartySearch] = useState('');
    const [roleSearch, setRoleSearch] = useState('');
    const [reasonCode, setReasonCode] = useState('');
    const [note, setNote] = useState('');
    const [failure, setFailure] = useState<string | undefined>(undefined);

    const evidence = useQuery({
        queryKey: ['waiting-account', account.id],
        queryFn: () => signUps.waitingFor(account.id),
        meta: { quiet: true },
    });
    const parties = useQuery({
        queryKey: ['parties', 'sign-up', partySearch],
        queryFn: () => api.parties({ offset: 0, limit: 50, search: partySearch }),
        meta: { quiet: true },
    });
    const roles = useQuery({ queryKey: ['roles'], queryFn: api.roles, meta: { quiet: true } });
    const reasons = useQuery({
        queryKey: ['access-reasons'],
        queryFn: api.accessReasons,
        meta: { quiet: true },
    });

    const offeredReasons = reasons.data ?? [];
    const reason = reasonCode !== '' ? reasonCode : (offeredReasons[0]?.code ?? '');
    const decide = useMutation({
        mutationFn: (approve: boolean) =>
            signUps.decide({
                accountId: account.id,
                approve,
                partyIds,
                roleIds,
                reasonCode: reason,
                note,
            }),
        onSuccess: onDone,
        onError: (error: unknown) =>
            setFailure(error instanceof Error ? error.message : String(error)),
    });

    const toggle = (
        ids: readonly string[],
        id: string,
        set: (next: readonly string[]) => void,
    ): void => {
        set(ids.includes(id) ? ids.filter((held) => held !== id) : [...ids, id]);
    };
    const partyRows = parties.data?.parties ?? [];
    const offeredRoles = (roles.data ?? []).filter((role) => !role.service);
    const searchable = roleSearch.trim().toLowerCase();
    const shownRoles =
        searchable === ''
            ? offeredRoles
            : offeredRoles.filter(
                  (role) =>
                      roleLabel(t, role.name).toLowerCase().includes(searchable) ||
                      role.description.toLowerCase().includes(searchable),
              );
    const chosenParties = partyRows
        .filter((party) => partyIds.includes(party.id))
        .map((party) => party.name);
    const chosenRoles = offeredRoles
        .filter((role) => roleIds.includes(role.id))
        .map((role) => roleLabel(t, role.name));
    const refusal = decisionRefusal({ approve: true, partyIds, reasonCode: reason, note });
    const mayApprove = refusal === undefined;
    const mayRefuse =
        decisionRefusal({ approve: false, partyIds, reasonCode: reason, note }) === undefined;
    const missing =
        refusal === 'no_reason'
            ? t('access.person.waiting.reasonRequired')
            : refusal === 'no_note'
              ? t('access.person.waiting.noteRequired')
              : refusal === 'no_party'
                ? t('access.person.waiting.partyRequired')
                : undefined;
    const link = evidence.data;
    const name = displayName(account, account.username);
    const steps = [
        t('access.signOff.stepPerson'),
        t('access.signOff.stepAccess'),
        t('access.signOff.stepRecord'),
        t('access.signOff.stepReview'),
    ];
    const last = step === steps.length - 1;

    return (
        <div className="space-y-4">
            <RecordHeader
                crumbs={[
                    { label: t('shell.menu.home'), to: '/' },
                    { label: t('access.hub.title'), to: PATHS.organisation },
                    { label: t('access.people.title'), to: PATHS.people },
                    { label: name, to: personPath(account.username) },
                    { label: t('access.signOff.title') },
                ]}
                title={t('access.signOff.heading', { name })}
                recordKey={account.id}
                version={null}
                subdued
                access={null}
            />
            <ol className="flex flex-wrap items-center gap-1.5">
                {steps.map((label, index) => {
                    const here = index === step;
                    return (
                        <li key={label}>
                            <button
                                type="button"
                                onClick={() => setStep(index)}
                                aria-current={here ? 'step' : undefined}
                                className={`flex items-center gap-2 rounded-md border px-3 py-1.5 text-sm ${
                                    here
                                        ? 'border-line-strong bg-surface-raised font-medium text-ink'
                                        : 'border-line text-ink-muted hover:border-line-strong'
                                }`}
                            >
                                <span className="text-xs tabular-nums">{index + 1}</span>
                                {label}
                            </button>
                        </li>
                    );
                })}
            </ol>

            {step === 0 && (
                <section className="card space-y-3 p-4">
                    <div>
                        <h2 className="text-sm font-semibold">{t('access.signOff.person')}</h2>
                        <p className="mt-1 text-xs text-ink-muted">
                            {t('access.signOff.personHint')}
                        </p>
                    </div>
                    {evidence.isPending && (
                        <p className="text-sm text-ink-muted">{t('common.loading')}</p>
                    )}
                    {evidence.isError && (
                        <p className="text-sm text-down">{evidence.error.message}</p>
                    )}
                    {link !== undefined && (
                        <dl className="grid gap-3 sm:grid-cols-3">
                            {link.provider_display_name !== '' && (
                                <Detail
                                    label={t('access.person.waiting.provider')}
                                    value={link.provider_display_name}
                                />
                            )}
                            <Detail
                                label={t('access.person.waiting.address')}
                                value={
                                    <>
                                        {link.email}{' '}
                                        <span className="text-xs text-ink-muted">
                                            {link.email_verified
                                                ? t('access.person.waiting.verified')
                                                : t('access.person.waiting.unverified')}
                                        </span>
                                    </>
                                }
                            />
                            <Detail
                                label={t('access.person.waiting.linked')}
                                value={formatDateTime(link.linked_at, language)}
                            />
                        </dl>
                    )}
                </section>
            )}

            {step === 1 && (
                <section className="card space-y-4 p-4">
                    <div>
                        <h2 className="text-sm font-semibold">{t('access.signOff.access')}</h2>
                        <p className="mt-1 text-xs text-ink-muted">
                            {t('access.person.waiting.accessHint')}
                        </p>
                    </div>
                    <div>
                        <div className="flex items-baseline justify-between gap-3">
                            <span className="text-sm font-medium">
                                {t('access.person.waiting.parties')}
                            </span>
                            <span className="text-xs text-ink-muted">
                                {t('access.person.waiting.chosen', {
                                    count: String(partyIds.length),
                                })}
                            </span>
                        </div>
                        <div className="mt-2">
                            <Input
                                value={partySearch}
                                placeholder={t('access.person.waiting.searchParties')}
                                onChange={(event) => setPartySearch(event.target.value)}
                            />
                        </div>
                        <div className="mt-2 max-h-64 space-y-0.5 overflow-y-auto rounded-md border border-line p-1">
                            {parties.isPending && (
                                <p className="px-2 py-1.5 text-sm text-ink-muted">
                                    {t('common.loading')}
                                </p>
                            )}
                            {parties.isError && (
                                <p className="px-2 py-1.5 text-sm text-down">
                                    {t('access.signOff.noPartiesHere')}
                                </p>
                            )}
                            {parties.isSuccess && partyRows.length === 0 && (
                                <p className="px-2 py-1.5 text-sm text-ink-muted">
                                    {t('access.person.waiting.noParty')}
                                </p>
                            )}
                            {partyRows.map((party) => (
                                <label
                                    key={party.id}
                                    className="flex cursor-pointer items-center gap-2 rounded-md px-2 py-1 text-sm hover:bg-surface-hover"
                                >
                                    <input
                                        type="checkbox"
                                        checked={partyIds.includes(party.id)}
                                        onChange={() => toggle(partyIds, party.id, setPartyIds)}
                                    />
                                    <span className="font-medium">{party.name}</span>
                                    <span className="ml-auto text-xs text-ink-faint">
                                        {party.code}
                                    </span>
                                </label>
                            ))}
                        </div>
                    </div>
                    <div>
                        <div className="flex items-baseline justify-between gap-3">
                            <span className="text-sm font-medium">
                                {t('access.person.waiting.roles')}
                            </span>
                            <span className="text-xs text-ink-muted">
                                {t('access.person.waiting.chosen', {
                                    count: String(roleIds.length),
                                })}
                            </span>
                        </div>
                        <p className="text-xs text-ink-muted">
                            {t('access.person.waiting.rolesHint')}
                        </p>
                        <div className="mt-2">
                            <Input
                                value={roleSearch}
                                placeholder={t('access.signOff.searchRoles')}
                                onChange={(event) => setRoleSearch(event.target.value)}
                            />
                        </div>
                        <div className="mt-2 max-h-72 space-y-0.5 overflow-y-auto rounded-md border border-line p-1">
                            {roles.isPending && (
                                <p className="px-2 py-1.5 text-sm text-ink-muted">
                                    {t('common.loading')}
                                </p>
                            )}
                            {roles.isError && (
                                <p className="px-2 py-1.5 text-sm text-down">
                                    {roles.error.message}
                                </p>
                            )}
                            {roles.isSuccess && shownRoles.length === 0 && (
                                <p className="px-2 py-1.5 text-sm text-ink-muted">
                                    {t('access.person.waiting.noRole')}
                                </p>
                            )}
                            {shownRoles.map((role) => (
                                <div
                                    key={role.id}
                                    className="flex items-start gap-2 rounded-md px-2 py-1.5 text-sm hover:bg-surface-hover"
                                >
                                    <input
                                        type="checkbox"
                                        className="mt-1"
                                        checked={roleIds.includes(role.id)}
                                        onChange={() => toggle(roleIds, role.id, setRoleIds)}
                                    />
                                    <span className="min-w-0">
                                        <span className="flex items-baseline gap-2">
                                            <span className="font-medium">
                                                {roleLabel(t, role.name)}
                                            </span>
                                            {/* A role is read before it is granted, so the page that
                                                states what it grants opens beside this one. */}
                                            <Link
                                                to={`${PATHS.roles}/${role.id}`}
                                                target="_blank"
                                                rel="noreferrer"
                                                className="text-xs font-medium text-accent-bright hover:underline"
                                            >
                                                {t('access.signOff.roleGrants')}
                                            </Link>
                                        </span>
                                        <span className="block text-xs text-ink-muted">
                                            {role.description}
                                        </span>
                                        <span className="block text-xs text-ink-faint">
                                            {role.permissionCodes.includes('*')
                                                ? t('access.lets.everything')
                                                : plural(
                                                      'access.lets.count',
                                                      role.permissionCodes.length,
                                                  )}
                                        </span>
                                    </span>
                                </div>
                            ))}
                        </div>
                    </div>
                </section>
            )}

            {step === 2 && (
                <section className="card space-y-3 p-4">
                    <div>
                        <h2 className="text-sm font-semibold">{t('access.signOff.record')}</h2>
                        <p className="mt-1 text-xs text-ink-muted">
                            {t('access.person.waiting.recordHint')}
                        </p>
                    </div>
                    <div className="grid gap-3 sm:grid-cols-2">
                        <Field label={t('access.person.waiting.reason')}>
                            <Select
                                value={reason}
                                onChange={(event) => setReasonCode(event.target.value)}
                            >
                                {offeredReasons.map((entry) => (
                                    <option key={entry.code} value={entry.code}>
                                        {entry.description}
                                    </option>
                                ))}
                            </Select>
                        </Field>
                        <Field
                            label={t('access.person.waiting.note')}
                            hint={t('access.person.waiting.noteHint')}
                        >
                            <Input value={note} onChange={(event) => setNote(event.target.value)} />
                        </Field>
                    </div>
                    {reasons.isError && (
                        <p className="text-xs text-down">{reasons.error.message}</p>
                    )}
                </section>
            )}

            {step === 3 && (
                <section className="card space-y-3 p-4">
                    <div>
                        <h2 className="text-sm font-semibold">{t('access.signOff.review')}</h2>
                        <p className="mt-1 text-xs text-ink-muted">
                            {t('access.signOff.reviewHint')}
                        </p>
                    </div>
                    <dl className="grid gap-x-6 gap-y-1 text-sm sm:grid-cols-[10rem_1fr]">
                        <dt className="text-ink-faint">
                            {t('access.person.waiting.writeAccount')}
                        </dt>
                        <dd>{t('access.person.waiting.writeAccountValue')}</dd>
                        <dt className="text-ink-faint">
                            {t('access.person.waiting.summaryParties')}
                        </dt>
                        <dd>
                            {chosenParties.length === 0
                                ? t('access.person.waiting.summaryNone')
                                : chosenParties.join(', ')}
                        </dd>
                        <dt className="text-ink-faint">
                            {t('access.person.waiting.summaryRoles')}
                        </dt>
                        <dd>
                            {chosenRoles.length === 0
                                ? t('access.person.waiting.summaryNone')
                                : chosenRoles.join(', ')}
                        </dd>
                        <dt className="text-ink-faint">{t('access.person.waiting.reason')}</dt>
                        <dd>
                            {offeredReasons.find((entry) => entry.code === reason)?.description ??
                                t('access.person.waiting.summaryNone')}
                        </dd>
                        <dt className="text-ink-faint">{t('access.person.waiting.note')}</dt>
                        <dd>
                            {note.trim() === '' ? t('access.person.waiting.summaryNone') : note}
                        </dd>
                    </dl>
                </section>
            )}

            {failure !== undefined && <Notice tone="error">{failure}</Notice>}
            <div className="flex flex-wrap items-center gap-2">
                {step > 0 && (
                    <Button variant="ghost" onClick={() => setStep(step - 1)}>
                        {t('access.signOff.back')}
                    </Button>
                )}
                {!last && (
                    <Button variant="secondary" onClick={() => setStep(step + 1)}>
                        {t('access.signOff.next')}
                    </Button>
                )}
                {last && (
                    <>
                        <span className="ml-auto text-sm text-ink-muted">{missing}</span>
                        <Button
                            variant="ghost"
                            disabled={!mayRefuse || decide.isPending}
                            pending={decide.isPending && decide.variables === false}
                            pendingLabel={t('access.person.waiting.refusing')}
                            onClick={() => decide.mutate(false)}
                        >
                            {t('access.person.waiting.refuse')}
                        </Button>
                        <Button
                            variant="primary"
                            disabled={!mayApprove || decide.isPending}
                            pending={decide.isPending && decide.variables === true}
                            pendingLabel={t('access.person.waiting.approving')}
                            onClick={() => decide.mutate(true)}
                        >
                            {t('access.person.waiting.approve')}
                        </Button>
                    </>
                )}
            </div>
        </div>
    );
}
