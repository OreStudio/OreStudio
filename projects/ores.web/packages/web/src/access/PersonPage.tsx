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
import { useMemo, useState, type ReactNode } from 'react';
import { useParams } from 'react-router';
import type { Account, HeldRole, TimelineEvent } from '@ores/wire-protocol/browser';
import { useTranslation } from '../i18n/Provider.js';
import { PATHS } from '../shell/paths.js';
import { formatDateTime } from '../ui/Time.js';
import { api } from '../api/client.js';
import { decisionRefusal, signUps } from '../api/signUps.js';
import { AccountPicture, Avatar, imageUrl } from '../ui/Images.js';
import { Button, Detail, Dialog, Field, Input, Notice, Select } from '../ui/Primitives.js';
import { CanIPanel, RolesAllow } from './Allowances.js';
import { SignInsPanel } from './SignIns.js';
import { displayName } from './names.js';
import { roleLabel } from './words.js';
import { ContactTab, IdentityTab, useAccountWrites } from './PersonForms.js';
import { ACCOUNT_ENTITY, PersonRevertDialog, isRevertable, latestVersion } from './PersonRevert.js';
import { Timeline, timelineEntryKey } from '../timeline/Timeline.js';
import type { WatchedEntity } from '../events/EntityEvents.js';
import { useEntityChanges } from '../events/useEntityChanges.js';
import { useLoadState } from '../events/useLoadState.js';
import { useChangedRows } from '../refdata/changedRows.js';
import { RefreshButton } from '../ui/RefreshButton.js';
import { useHolds, usePermissions } from './holds.js';
import { PERMISSION } from './permissions.js';
import { tabsFor } from './screens.js';
import { actorPathFor } from './PeoplePage.js';
import { useActorPictures, usePeopleDirectory } from './PersonRef.js';
import { RecordHeader } from '../refdata/records.js';
import { useTabs } from '../ui/Tabs.js';
import { AccountDoors } from '../pages/AccountDoors.js';

/**
 * One person's access: the roles they hold, who gave each one and why, and
 * what those roles let them do.
 *
 * Giving a role asks for a reason, which the grant records. Taking one away
 * closes the grant, so who held it and when stays on record; the server keeps
 * no reason for that, so none is asked. Nobody takes a role away from
 * themselves, and the screen says so before the server would.
 */
export function PersonPage({ me }: { readonly me: string }): ReactNode {
    const { t } = useTranslation();
    const { username = '' } = useParams();
    const account = useQuery({
        queryKey: ['account', username],
        queryFn: () => api.account(username),
        // The page states a refused read itself, so the banner stays quiet.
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
    return <Person account={account.data} self={account.data.username === me} />;
}

/**
 * What a person's page shows: the account, the contact record, the roles, the
 * sign-ins and the history.
 *
 * The account is named by its username, so another person's change to their own
 * account does not make this page stale. The others are not named: a contact
 * record is keyed by its email, a role by its name, and a session by its id,
 * none of which the page can state before it has read them, so they stay stale
 * for any change to the entity.
 */
function personWatches(account: Account): readonly WatchedEntity[] {
    return [
        { component: 'iam', entity: 'accounts', record: { username: account.username } },
        { component: 'iam', entity: 'account_contact_informations' },
        { component: 'iam', entity: 'roles' },
        { component: 'iam', entity: 'account_roles', record: { account_id: account.id } },
        { component: 'iam', entity: 'account_parties', record: { account_id: account.id } },
        { component: 'iam', entity: 'login_info' },
        { component: 'iam', entity: 'sessions' },
    ];
}

/** The links in a person's story, named by what they point at rather than by their ids. */
const LINK_RECORDS: Readonly<Record<string, { readonly label: string; readonly field: string }>> = {
    'ores.iam.account_role': { label: 'access.person.recordRole', field: 'Role' },
    'ores.iam.account_party': { label: 'access.person.recordParty', field: 'Party' },
};

/** The reads that make up a person's page, named by the start of their keys. */
function personQueries(account: Account): readonly (readonly string[])[] {
    return [
        ['account', account.username],
        ['contact-information'],
        ['account-access', account.id],
        ['account-sign-ins', account.username],
        ['timeline', 'person', account.username],
    ];
}

function Person({
    account,
    self,
}: {
    readonly account: Account;
    readonly self: boolean;
}): ReactNode {
    const { t, language } = useTranslation();
    const queries = useQueryClient();
    const [giving, setGiving] = useState(false);
    const [taking, setTaking] = useState<HeldRole | null>(null);
    const [reverting, setReverting] = useState<TimelineEvent | null>(null);
    const writes = useAccountWrites();
    const actorPicture = useActorPictures();
    const { isService } = usePeopleDirectory();
    /*
     * Each tab reads something of its own, and each of those reads is its own
     * permission. A member may open a colleague's page to see who they are,
     * which is the account read, and may not read their grants, their address
     * or their sign-ins. A tab the caller cannot read is not offered: showing a
     * tab and then answering it with a refusal teaches them only that something
     * is broken.
     */
    const holds = useHolds();
    const { can } = usePermissions();
    const mayReadRoles = holds('iam::roles:read');
    /*
     * Your own contact record is read and written through the session, not
     * through your account id, so it needs no permission at all: a person who
     * may read no colleague's address still owns their own, and an empty record
     * is a form waiting to be filled rather than an absence.
     */
    const access = useQuery({
        queryKey: ['account-access', account.id],
        queryFn: () => api.accountAccess(account.id),
        enabled: mayReadRoles,
    });
    const catalogue = useQuery({ queryKey: ['permissions'], queryFn: api.permissions });
    const story = useQuery({
        queryKey: ['timeline', 'person', account.username],
        queryFn: () => api.timeline('person', account.username),
    });
    const name = displayName(account, account.username);
    /*
     * The page never reloads by itself. A change to anything it shows makes
     * Refresh stale, and one Refresh reads the cards and the history again.
     */
    const load = useLoadState(personQueries(account));
    const news = useEntityChanges(personWatches(account), load);
    const newEntries = useChangedRows(
        'person-history',
        story.data?.events ?? [],
        (event) => timelineEntryKey(event),
        { dataUpdatedAt: story.dataUpdatedAt, isPlaceholder: story.isPlaceholderData },
    );
    const refreshPage = (): void => {
        for (const key of personQueries(account)) {
            void queries.invalidateQueries({ queryKey: key });
        }
    };
    const { tab, bar } = useTabs({
        label: name,
        tabs: tabsFor(
            [
                { name: 'details' },
                { name: 'contact', needs: self ? {} : { all: [PERMISSION.contactsRead] } },
                { name: 'roles', needs: { all: [PERMISSION.rolesRead] } },
                { name: 'signIns', needs: { all: [PERMISSION.sessionsRead] } },
                { name: 'timeline' },
            ],
            can,
        ),
        titleOf: (part) => t(`access.person.tabs.${part}`),
    });
    const roles = access.data?.roles ?? [];
    const newRoles = useChangedRows('person-roles', roles, (role) => role.roleId, {
        dataUpdatedAt: access.dataUpdatedAt,
        isPlaceholder: access.isPlaceholderData,
    });

    return (
        <div className="space-y-4">
            <RecordHeader
                crumbs={[
                    { label: t('shell.menu.home'), to: '/' },
                    { label: t('access.hub.title'), to: PATHS.organisation },
                    { label: t('access.people.title'), to: PATHS.people },
                    { label: name },
                ]}
                title={name}
                recordKey={account.id}
                version={null}
                subdued
                access={null}
                own={<RefreshButton onClick={refreshPage} load={load} news={news} />}
                mark={
                    <Avatar
                        name={name}
                        size="lg"
                        src={account.imageId === null ? null : imageUrl(account.imageId)}
                    />
                }
            />
            {/* Above the tabs: the wait is the record's state, not a tab's content. */}
            {account.accountStatus === 'pending' && (
                <WaitingSignUp account={account} name={name} onDone={refreshPage} />
            )}
            {bar}
            {tab === 'details' && (
                <IdentityTab username={account.username} me={self} fallbackEmail={account.email} />
            )}
            {tab === 'contact' && (
                <ContactTab username={account.username} me={self} fallbackEmail={account.email} />
            )}
            {tab === 'signIns' && (
                <SignInsPanel
                    queryKey={['account-sign-ins', account.username]}
                    read={(page) => api.accountSignIns(account.username, page)}
                />
            )}
            {tab === 'timeline' && (
                <>
                    {story.isPending && (
                        <p className="text-sm text-ink-muted">{t('common.loading')}</p>
                    )}
                    {story.isError && <Notice tone="error">{story.error.message}</Notice>}
                    {story.data !== undefined && (
                        <Timeline
                            timeline={story.data}
                            actorPath={actorPathFor(holds('iam::accounts:read'))}
                            actorPicture={actorPicture}
                            isService={isService}
                            marked={newEntries}
                            recordName={(event) => {
                                const link = LINK_RECORDS[event.entityType];
                                if (link === undefined) return undefined;
                                const named = event.fields.find(
                                    (field) => field.name === link.field,
                                )?.value;
                                return [t(link.label), named]
                                    .filter((part) => part !== undefined && part !== '')
                                    .join(' ');
                            }}
                            /*
                             * Two entries can be acted on. A grant is taken
                             * away, which closes it and is the write the roles
                             * tab already makes. A version of the account or of
                             * its contact record is written back as a new
                             * version, through the same writes as an edit. The
                             * newest version is the record as it stands, so it
                             * says so rather than offering to revert to itself.
                             */
                            renderActions={(event) => {
                                if (event.kind === 'granted') {
                                    const held = roles.find(
                                        (role) => role.roleId === event.entityId,
                                    );
                                    if (held === undefined) return undefined;
                                    return (
                                        <div className="mt-2 flex justify-end">
                                            <Button size="sm" onClick={() => setTaking(held)}>
                                                {t('access.person.takeAway')}
                                            </Button>
                                        </div>
                                    );
                                }
                                if (!isRevertable(event)) return undefined;
                                const mayWrite =
                                    self ||
                                    (event.entityType === ACCOUNT_ENTITY
                                        ? writes.accounts
                                        : writes.contacts);
                                if (!mayWrite) return undefined;
                                const latest = latestVersion(
                                    story.data?.events ?? [],
                                    event.entityType,
                                );
                                // The newest version is marked beside its time, and has nothing to revert to.
                                if (event.version >= latest) return undefined;
                                return (
                                    <div className="mt-2 flex justify-end">
                                        <Button
                                            size="sm"
                                            icon="revert"
                                            onClick={() => setReverting(event)}
                                        >
                                            {t('history.revert')}
                                        </Button>
                                    </div>
                                );
                            }}
                        />
                    )}
                </>
            )}
            {tab === 'roles' && (
                <div className="space-y-4">
                    <div className="flex justify-end">
                        <Button variant="primary" icon="add" onClick={() => setGiving(true)}>
                            {t('access.person.give')}
                        </Button>
                    </div>
                    {access.isError && <Notice tone="error">{access.error.message}</Notice>}
                    <section className="overflow-x-auto rounded-md border border-line">
                        <table className="w-full text-left text-sm">
                            <thead>
                                <tr className="border-b border-line text-xs text-ink-muted">
                                    <th className="px-4 py-2 font-medium">
                                        {t('access.person.role')}
                                    </th>
                                    <th className="px-4 py-2 font-medium">{t('access.givenBy')}</th>
                                    <th className="px-4 py-2 font-medium">
                                        {t('access.person.on')}
                                    </th>
                                    <th className="px-4 py-2 font-medium">
                                        {t('access.person.why')}
                                    </th>
                                    <th className="px-4 py-2" />
                                </tr>
                            </thead>
                            <tbody>
                                {roles.length === 0 && (
                                    <tr>
                                        <td colSpan={5} className="px-4 py-3 text-ink-muted">
                                            {access.isPending
                                                ? t('common.loading')
                                                : t('access.person.noRole')}
                                        </td>
                                    </tr>
                                )}
                                {roles.map((role) => (
                                    <tr
                                        key={role.roleId}
                                        className={`border-b border-line-subtle last:border-b-0${newRoles.has(role.roleId) ? ' row-changed' : ''}`}
                                    >
                                        <td className="px-4 py-2">
                                            <span className="block font-medium">
                                                {roleLabel(t, role.name)}
                                            </span>
                                            <span className="block text-xs text-ink-faint">
                                                {role.description}
                                            </span>
                                        </td>
                                        <td className="px-4 py-2">
                                            <span className="flex items-center gap-2">
                                                <AccountPicture
                                                    username={role.givenBy}
                                                    name={role.givenBy}
                                                    size="sm"
                                                />
                                                {role.givenBy}
                                            </span>
                                        </td>
                                        <td className="px-4 py-2 text-ink-muted">
                                            {formatDateTime(role.givenAt, language)}
                                        </td>
                                        <td className="px-4 py-2">
                                            <span className="block">{role.reasonCode}</span>
                                            {role.commentary !== '' && (
                                                <span className="block text-xs text-ink-faint">
                                                    {role.commentary}
                                                </span>
                                            )}
                                        </td>
                                        <td className="px-4 py-2 text-right">
                                            <Button
                                                variant="danger"
                                                size="sm"
                                                disabled={self}
                                                title={
                                                    self
                                                        ? t('access.person.notYourself')
                                                        : undefined
                                                }
                                                onClick={() => setTaking(role)}
                                            >
                                                {t('access.person.takeAway')}
                                            </Button>
                                        </td>
                                    </tr>
                                ))}
                            </tbody>
                        </table>
                    </section>
                    <CanIPanel roles={roles} catalogue={catalogue.data ?? []} />
                    <section className="space-y-3">
                        <h2 className="text-sm font-semibold">
                            {t('access.person.whatTheyAllow')}
                        </h2>
                        <RolesAllow
                            queryKey={['account', account.id]}
                            read={(query) => api.accountPermissions(account.id, query)}
                            everythingBy={
                                roles.find((role) => role.permissionCodes.includes('*'))?.name
                            }
                        />
                    </section>
                </div>
            )}

            {self && <AccountDoors />}

            {giving && (
                <GiveRoleDialog
                    account={account}
                    name={name}
                    held={roles}
                    onClose={() => setGiving(false)}
                    onDone={() => setGiving(false)}
                />
            )}
            {reverting !== null && (
                <PersonRevertDialog
                    event={reverting}
                    now={(story.data?.events ?? []).find(
                        (e) =>
                            e.entityType === reverting.entityType &&
                            e.version ===
                                latestVersion(story.data?.events ?? [], reverting.entityType),
                    )}
                    current={latestVersion(story.data?.events ?? [], reverting.entityType)}
                    username={account.username}
                    accountId={account.id}
                    me={self}
                    onClose={() => setReverting(null)}
                />
            )}
            {taking !== null && (
                <TakeAwayDialog
                    account={account}
                    name={name}
                    role={taking}
                    onClose={() => setTaking(null)}
                    onDone={() => setTaking(null)}
                />
            )}
        </div>
    );
}

/**
 * The waiting account, on the page that owns the person.
 *
 * A registration writes an account that cannot sign in, and the decision that
 * finishes it names parties the requester could not propose, so it is taken on
 * this page rather than in the inbox that raised the request: the inbox routes,
 * and this page writes.
 *
 * The page gives the wait one line, above the tabs, because a record page is a
 * record and the decision is an act a person takes on purpose. The dialog states
 * the evidence, the access the account starts with and what approving writes, so
 * the decider can check the act before making it.
 */
function WaitingSignUp({
    account,
    name,
    onDone,
}: {
    readonly account: Account;
    readonly name: string;
    readonly onDone: () => void;
}): ReactNode {
    const { t } = useTranslation();
    const [reviewing, setReviewing] = useState(false);
    return (
        <>
            <div className="card flex flex-wrap items-center gap-x-3 gap-y-2 px-4 py-3 text-sm">
                <span className="rounded-full border border-warn/50 bg-warn/10 px-2 py-0.5 text-xs font-medium text-ink">
                    {t('access.person.waiting.badge')}
                </span>
                <span className="text-ink-muted">{t('access.person.waiting.banner')}</span>
                <Button
                    className="ml-auto"
                    size="sm"
                    variant="primary"
                    onClick={() => setReviewing(true)}
                >
                    {t('access.person.waiting.review')}
                </Button>
            </div>
            {reviewing && (
                <SignOffDialog
                    account={account}
                    name={name}
                    onClose={() => setReviewing(false)}
                    onDone={() => {
                        setReviewing(false);
                        onDone();
                    }}
                />
            )}
        </>
    );
}

/**
 * The decision on a waiting sign-up, as a dialog over the person's record.
 *
 * Three things are written, so the dialog states them in that order: the
 * evidence the provider left, the access the account starts with, and what
 * approving writes of both. The reason and the note follow, next to the buttons
 * that send them. Approving names at least one party, because an active account
 * without one is the state the sign-in refuses, and both decisions need a note,
 * because the note is what the record keeps after the account is gone.
 *
 * What the decision still needs is said in words. A pair of dead buttons with no
 * explanation is a screen that knows the answer and will not give it.
 */
function SignOffDialog({
    account,
    name,
    onClose,
    onDone,
}: {
    readonly account: Account;
    readonly name: string;
    readonly onClose: () => void;
    readonly onDone: () => void;
}): ReactNode {
    const { t, language, plural } = useTranslation();
    const [partyIds, setPartyIds] = useState<readonly string[]>([]);
    const [roleIds, setRoleIds] = useState<readonly string[]>([]);
    const [search, setSearch] = useState('');
    const [reasonCode, setReasonCode] = useState('');
    const [note, setNote] = useState('');
    const [failure, setFailure] = useState<string | undefined>(undefined);

    const evidence = useQuery({
        queryKey: ['waiting-account', account.id],
        queryFn: () => signUps.waitingFor(account.id),
    });
    const parties = useQuery({
        queryKey: ['parties', 'sign-up', search],
        queryFn: () => api.parties({ offset: 0, limit: 50, search }),
    });
    const roles = useQuery({ queryKey: ['roles'], queryFn: api.roles });
    const reasons = useQuery({ queryKey: ['access-reasons'], queryFn: api.accessReasons });

    /*
     * The server orders the reasons, so the first is the one a sign-up usually
     * carries. The choice belongs to the decider from then on.
     */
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
    const offeredRoles = (roles.data ?? []).filter((role) => !role.service);
    const partyRows = parties.data?.parties ?? [];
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
    /*
     * A tenant with a handful of parties needs no search over them. The box
     * appears when the list is longer than a decider can read at once.
     */
    const manyParties = (parties.data?.totalCount ?? 0) > 8;

    return (
        <Dialog
            wide
            fit
            name="sign-off-sign-up"
            title={t('access.person.waiting.dialogTitle', { name })}
            onClose={onClose}
            footer={
                /*
                 * What the decision still needs, and what the server said when
                 * it refused one, stand beside the buttons. Both are the reason
                 * an action is unavailable, and a reason below a long body is
                 * one a person has to go looking for.
                 */
                <div className="w-full space-y-2">
                    {failure !== undefined && (
                        <p className="rounded-md border border-down/50 bg-down/10 px-3 py-2 text-sm text-ink">
                            {failure}
                        </p>
                    )}
                    {missing !== undefined && <p className="text-sm text-ink-muted">{missing}</p>}
                    <div className="flex items-center justify-end gap-2">
                        <Button variant="ghost" onClick={onClose}>
                            {t('entity.cancel')}
                        </Button>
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
                    </div>
                </div>
            }
        >
            <div className="space-y-4">
                <section className="space-y-2">
                    <h3 className="text-sm font-semibold">{t('access.person.waiting.evidence')}</h3>
                    {evidence.isPending && (
                        <p className="text-sm text-ink-muted">{t('common.loading')}</p>
                    )}
                    {evidence.isError && (
                        <p className="text-sm text-down">{evidence.error.message}</p>
                    )}
                    {link !== undefined && (
                        <dl className="grid gap-3 sm:grid-cols-3">
                            {/* A provider the installation no longer states has no name to show. */}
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

                <section className="space-y-3">
                    <div>
                        <h3 className="text-sm font-semibold">
                            {t('access.person.waiting.access')}
                        </h3>
                        <p className="mt-1 text-xs text-ink-muted">
                            {t('access.person.waiting.accessHint')}
                        </p>
                    </div>
                    <div className="grid gap-4 sm:grid-cols-2">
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
                            {manyParties && (
                                <div className="mt-2">
                                    <Input
                                        value={search}
                                        placeholder={t('access.person.waiting.searchParties')}
                                        onChange={(event) => setSearch(event.target.value)}
                                    />
                                </div>
                            )}
                            {/* A list short enough to read whole is not given a scrollbar to hide in. */}
                            <div
                                className={`mt-2 space-y-0.5 overflow-y-auto rounded-md border border-line p-1 ${
                                    manyParties ? 'max-h-40' : ''
                                }`}
                            >
                                {parties.isPending && (
                                    <p className="px-2 py-1.5 text-sm text-ink-muted">
                                        {t('common.loading')}
                                    </p>
                                )}
                                {parties.isError && (
                                    <p className="px-2 py-1.5 text-sm text-down">
                                        {parties.error.message}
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
                            <div className="mt-2 max-h-40 space-y-0.5 overflow-y-auto rounded-md border border-line p-1">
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
                                {roles.isSuccess && offeredRoles.length === 0 && (
                                    <p className="px-2 py-1.5 text-sm text-ink-muted">
                                        {t('access.person.waiting.noRole')}
                                    </p>
                                )}
                                {offeredRoles.map((role) => (
                                    <label
                                        key={role.id}
                                        className="flex cursor-pointer items-start gap-2 rounded-md px-2 py-1.5 text-sm hover:bg-surface-hover"
                                    >
                                        <input
                                            type="checkbox"
                                            className="mt-0.5"
                                            checked={roleIds.includes(role.id)}
                                            onChange={() => toggle(roleIds, role.id, setRoleIds)}
                                        />
                                        <span>
                                            <span className="block font-medium">
                                                {roleLabel(t, role.name)}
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
                                    </label>
                                ))}
                            </div>
                        </div>
                    </div>
                </section>

                <section className="space-y-2">
                    <h3 className="text-sm font-semibold">
                        {t('access.person.waiting.whatWrites')}
                    </h3>
                    <dl className="grid gap-x-6 gap-y-1 rounded-md border border-line p-3 text-sm sm:grid-cols-[8rem_1fr]">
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
                    </dl>
                </section>

                <section className="space-y-3">
                    <h3 className="text-sm font-semibold">{t('access.person.waiting.record')}</h3>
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
            </div>
        </Dialog>
    );
}

function GiveRoleDialog({
    account,
    name,
    held,
    onClose,
    onDone,
}: {
    readonly account: Account;
    readonly name: string;
    readonly held: readonly HeldRole[];
    readonly onClose: () => void;
    readonly onDone: () => void;
}): ReactNode {
    const { t, plural } = useTranslation();
    const roles = useQuery({ queryKey: ['roles'], queryFn: api.roles });
    const reasons = useQuery({ queryKey: ['access-reasons'], queryFn: api.accessReasons });
    const [roleId, setRoleId] = useState('');
    const [reasonCode, setReasonCode] = useState('');
    const [note, setNote] = useState('');
    const give = useMutation({
        mutationFn: () => api.giveRole(account.id, { roleId, reasonCode, note }),
        onSuccess: onDone,
    });
    const offered = (roles.data ?? []).filter((role) => !role.service);
    const holds = new Set(held.map((role) => role.roleId));

    return (
        <Dialog
            title={t('access.person.giveTitle', { name })}
            onClose={onClose}
            footer={
                <>
                    <Button variant="ghost" onClick={onClose}>
                        {t('entity.cancel')}
                    </Button>
                    <Button
                        variant="primary"
                        disabled={roleId === '' || reasonCode === '' || give.isPending}
                        onClick={() => give.mutate()}
                    >
                        {t('access.person.give')}
                    </Button>
                </>
            }
        >
            <div className="space-y-4">
                <div className="max-h-72 space-y-2 overflow-y-auto">
                    {offered.map((role) => (
                        <label
                            key={role.id}
                            className={`flex cursor-pointer gap-3 rounded-md border border-line p-2.5 text-sm ${holds.has(role.id) ? 'opacity-50' : 'hover:border-line-strong'}`}
                        >
                            <input
                                type="radio"
                                name="role"
                                value={role.id}
                                disabled={holds.has(role.id)}
                                checked={roleId === role.id}
                                onChange={() => setRoleId(role.id)}
                            />
                            <span>
                                <span className="block font-medium">
                                    {roleLabel(t, role.name)}
                                    {holds.has(role.id) && (
                                        <span className="font-normal text-ink-faint">
                                            {' '}
                                            · {t('access.person.alreadyHeld')}
                                        </span>
                                    )}
                                </span>
                                <span className="block text-ink-muted">{role.description}</span>
                                <span className="block text-xs text-ink-faint">
                                    {role.permissionCodes.includes('*')
                                        ? t('access.lets.everything')
                                        : plural('access.lets.count', role.permissionCodes.length)}
                                </span>
                            </span>
                        </label>
                    ))}
                </div>
                <div className="grid gap-4 sm:grid-cols-2">
                    <Field label={t('access.person.why')}>
                        <Select
                            value={reasonCode}
                            onChange={(event) => setReasonCode(event.target.value)}
                        >
                            <option value="">{t('access.person.chooseReason')}</option>
                            {(reasons.data ?? []).map((reason) => (
                                <option key={reason.code} value={reason.code}>
                                    {reason.description}
                                </option>
                            ))}
                        </Select>
                    </Field>
                    <Field label={t('access.person.note')}>
                        <Input value={note} onChange={(event) => setNote(event.target.value)} />
                    </Field>
                </div>
                {give.isError && <Notice tone="error">{give.error.message}</Notice>}
            </div>
        </Dialog>
    );
}

function TakeAwayDialog({
    account,
    name,
    role,
    onClose,
    onDone,
}: {
    readonly account: Account;
    readonly name: string;
    readonly role: HeldRole;
    readonly onClose: () => void;
    readonly onDone: () => void;
}): ReactNode {
    const { t } = useTranslation();
    const take = useMutation({
        mutationFn: () => api.takeRoleAway(account.id, role.roleId),
        onSuccess: onDone,
    });
    return (
        <Dialog
            title={t('access.person.takeTitle', { role: roleLabel(t, role.name), name })}
            onClose={onClose}
            footer={
                <>
                    <Button variant="ghost" onClick={onClose}>
                        {t('entity.cancel')}
                    </Button>
                    <Button
                        variant="danger"
                        disabled={take.isPending}
                        onClick={() => take.mutate()}
                    >
                        {t('access.person.takeAway')}
                    </Button>
                </>
            }
        >
            <p className="text-sm text-ink-muted">{t('access.person.takeKept')}</p>
            {take.isError && <Notice tone="error">{take.error.message}</Notice>}
        </Dialog>
    );
}
