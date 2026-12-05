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

import { useMutation, useQuery, useQueryClient } from '@tanstack/react-query';
import { useState, type ReactNode } from 'react';
import { Link, useNavigate, useParams, useSearchParams } from 'react-router';
import type {
    BundleRosterBundle,
    BundleRosterMember,
} from '@ores/wire-protocol/generated/dq/protocol/bundle_roster_protocol';
import {
    imageSrc,
    readBundleRoster,
    readDatasetProfile,
    readDatasetPreview,
    readDatasetPublications,
    readDatasetRow,
    readDatasetRows,
    readDatasetTables,
    updateDatasetRow,
    reasonOf,
    type DatasetRowColumn,
    type DatasetRowsPage,
} from '../api/dq.js';
import type { DatasetProfileResponse } from '@ores/wire-protocol/generated/dq/protocol/dataset_profile_protocol';
import type { DatasetTable } from '@ores/wire-protocol/generated/dq/protocol/dataset_contents_protocol';
import { messagesOf } from './messages.js';
import { outcomeLabel, outcomeTone } from './outcome.js';
import { PublishDatasetTab } from './PublishDatasetTab.js';
import { OWNER_KEY, REASON_KEY } from './readiness.js';
import { useHeld } from '../access/holds.js';
import { PERMISSION } from '../access/permissions.js';
import { useTranslation } from '../i18n/Provider.js';
import { useAreaRoot } from '../shell/AreaTrail.js';
import { PATHS, bundlePublishPath, datasetPath, publicationRunPath } from '../shell/paths.js';
import { Button, Fact, Field, Input, LinkButton, Notice, Tag } from '../ui/Primitives.js';
import type { DatasetPublication } from '@ores/wire-protocol/generated/dq/protocol/dataset_publications_protocol';
import { DEFAULT_PAGE_SIZE, LOAD_ALL_LIMIT, Pager, pageBounds } from '../ui/Pager.js';
import { useTabs } from '../ui/Tabs.js';
import { RelativeTime } from '../ui/Time.js';
import { LastChanged, RecordHeader } from '../refdata/records.js';
import { CodedValue, ReasonFields, useLabelCatalogue, useReason } from '../refdata/shared.js';

/**
 * One dataset, on the page the Record screen standard shapes.
 *
 * A dataset is a record, so its page has the breadcrumb, the display field as
 * the title and the key as the lead. The Details tab states what the dataset is
 * and how it is classified, from its own row; Provenance states where that row
 * came from and the methodology its values are derived under; Publications
 * states what each run wrote and said; Contents states the tables it stages into;
 * Publish states the destination a run would write to, the mode it would write
 * with, and the receipt of the run it starts.
 *
 * The page reads two things: the dataset's own profile, which answers what the
 * dataset is, and the roster, which answers what a publish would do with it. The
 * roster also carries the bundle the dataset belongs to, so the page names the
 * dataset and the server resolves the bundle, and a saved address works without
 * the list having been read first.
 */
export function DatasetPage(): ReactNode {
    const { t } = useTranslation();
    const { code = '' } = useParams<{ code: string }>();
    const profile = useQuery({
        queryKey: ['dq-profile', code],
        queryFn: () => readDatasetProfile(code),
        enabled: code !== '',
    });
    const roster = useQuery({
        queryKey: ['dq-roster', 'dataset', code],
        queryFn: () => readBundleRoster('', code),
        enabled: code !== '',
    });
    const preview = useQuery({
        queryKey: ['dq-preview', code],
        queryFn: () => readDatasetPreview(code),
        enabled: code !== '',
    });
    const runs = useQuery({
        queryKey: ['dq-publications', code],
        queryFn: () => readDatasetPublications(code),
        enabled: code !== '',
    });
    const { tab, bar } = useTabs({
        label: code,
        tabs: ['details', 'provenance', 'publications', 'contents', 'publish'],
        titleOf: (one) => t(`dq.dataset.tabs.${one}`),
    });

    const found = memberOf(roster.data, code);
    /*
     * Whether this caller may start the run, decided by the two things that stop
     * it: the write the service checks, and the level the carrying bundle
     * publishes at. The preview states the level, so the refusal is read before
     * the publish is offered rather than discovered at the end of it.
     */
    const mayWrite = useHeld()(PERMISSION.dqDatasetsWrite);
    const mayPublish = mayWrite && preview.data?.caller_may_publish === true;
    /*
     * The level the page states is the one the preview answers: the most
     * restrictive a carrying bundle states. The roster attaches its members to one
     * bundle, and where two carriers disagree that bundle publishes at another
     * level, so the roster answers only until the preview does.
     */
    const statedLevel =
        preview.data !== undefined && preview.data.level !== ''
            ? preview.data.level
            : found?.bundle.level;
    const crumbs = [
        ...useAreaRoot('dq'),
        { label: t('dq.library.title'), to: PATHS.dataQualityCoverage },
        { label: code },
    ];

    const bare = <RecordHeader crumbs={crumbs} title={code} recordKey={code} version={null} />;
    if (profile.isError) {
        return (
            <div className="space-y-4">
                {bare}
                <Notice tone="error">{profile.error.message}</Notice>
            </div>
        );
    }
    if (profile.data === undefined) {
        return (
            <div className="space-y-4">
                {bare}
                <p className="text-sm text-ink-muted">{t('common.loading')}</p>
            </div>
        );
    }

    const one = profile.data;
    return (
        <div className="space-y-4">
            <RecordHeader
                crumbs={crumbs}
                title={one.record.name === '' ? code : one.record.name}
                recordKey={code}
                version={null}
                /*
                 * A dataset is published through the bundle that carries it, so
                 * this is where a person starts that publish. A dataset no bundle
                 * carries has no run to start from here: it is published by a
                 * caller that names it, which is not a screen.
                 */
                own={
                    found === undefined || !mayPublish ? undefined : (
                        <LinkButton size="sm" to={bundlePublishPath(found.bundle.code)}>
                            {t('dq.dataset.publishBundle', { bundle: found.bundle.code })}
                        </LinkButton>
                    )
                }
                detail={statedLevel ?? labelOfDataset(one, t('dq.dataset.noPlace'))}
            />
            {bar}
            {/*
             * The preview states whether the dataset's rows are shared, so a caller
             * the level does not admit reads why before they read what the publish
             * would write, and not after they have asked for it. The sentence names
             * the level rather than the caller's tenant, because the tenant comes
             * from the session and this notice does not read one. The Publish tab
             * states the same refusal itself, so the page states it once.
             */}
            {preview.data?.caller_may_publish === false && tab !== 'publish' ? (
                <Notice tone="warn">
                    {preview.data.level === ''
                        ? t('dq.dataset.notPublishableShared')
                        : t(`dq.dataset.notPublishable.${preview.data.level}`)}
                </Notice>
            ) : null}
            {tab === 'details' ? (
                <Details
                    profile={one}
                    carriage={carriageOf(roster, found)}
                    runs={runs.data ?? []}
                />
            ) : tab === 'provenance' ? (
                <Provenance profile={one} />
            ) : tab === 'publications' ? (
                <Publications
                    runs={runs.data}
                    failed={runs.isError}
                    message={runs.error?.message}
                />
            ) : tab === 'publish' ? (
                <PublishDatasetTab
                    code={code}
                    preview={preview.data}
                    previewFailure={preview.isError ? preview.error.message : ''}
                    bundle={bundleNamed(
                        roster.data,
                        preview.data?.level ?? '',
                        preview.data?.bundle_code ?? '',
                    )}
                    runs={runs.data}
                    runsFailure={runs.isError ? runs.error.message : ''}
                    mayWrite={mayWrite}
                />
            ) : (
                <Contents code={code} artefactType={found?.member.artefact_type ?? ''} />
            )}
        </div>
    );
}

/**
 * What the roster says about the bundle that carries a dataset.
 *
 * The four states are kept apart because a publish card that said "no bundle
 * carries this dataset" while the roster was still loading would state a fact
 * nobody has read yet.
 */
type Carriage =
    | { readonly kind: 'loading' }
    | { readonly kind: 'failed'; readonly message: string }
    | { readonly kind: 'none' }
    | { readonly kind: 'carried'; readonly member: BundleRosterMember };

/** The carriage of one dataset, from the roster's own state. */
function carriageOf(
    roster: { readonly isError: boolean; readonly error: Error | null; readonly data?: unknown },
    found: { readonly member: BundleRosterMember } | undefined,
): Carriage {
    if (roster.isError) {
        return { kind: 'failed', message: roster.error?.message ?? '' };
    }
    if (roster.data === undefined) {
        return { kind: 'loading' };
    }
    return found === undefined ? { kind: 'none' } : { kind: 'carried', member: found.member };
}

/** The bundle that carries a dataset, and the dataset's row within it. */
function memberOf(
    bundles: readonly BundleRosterBundle[] | undefined,
    code: string,
): { readonly bundle: BundleRosterBundle; readonly member: BundleRosterMember } | undefined {
    for (const bundle of bundles ?? []) {
        const member = bundle.members.find((one) => one.dataset_code === code);
        if (member !== undefined) {
            return { bundle, member };
        }
    }
    return undefined;
}

/**
 * The bundle the preview names as the one stating the level.
 *
 * A dataset may sit in more than one bundle and those bundles may disagree about
 * the level, so the roster cannot tell which one the preview's level came from. The
 * preview names it, and the roster is read for that bundle's name.
 */
function bundleNamed(
    bundles: readonly BundleRosterBundle[] | undefined,
    level: string,
    code: string,
): BundleRosterBundle | undefined {
    if (level === '' || code === '') {
        return undefined;
    }
    return (bundles ?? []).find((one) => one.code === code);
}

/** What the lead line names when no bundle carries the dataset: where it sits. */
function labelOfDataset(one: DatasetProfileResponse, none: string): string {
    return (
        [one.record.domain_name, one.record.subject_area_name]
            .filter((part) => part !== '')
            .join(' · ') || none
    );
}

/**
 * What the dataset is, in the cards the Qt dialog drew for it.
 *
 * The cards answer different questions — what it is, how it is classified, where
 * it came from, what a publish does with it — and a single grid of seventeen
 * values answered none of them. The facts a publish acts on come from the roster,
 * which is the only read that knows them; the rest comes from the dataset's own
 * row.
 */
function Details({
    profile,
    carriage,
    runs,
}: {
    readonly profile: DatasetProfileResponse;
    readonly carriage: Carriage;
    readonly runs: readonly DatasetPublication[];
}): ReactNode {
    const { t } = useTranslation();
    const catalogue = useLabelCatalogue();
    const member = carriage.kind === 'carried' ? carriage.member : undefined;
    const reason = member === undefined ? null : reasonOf(member);
    const last = runs[0];
    return (
        <div className="space-y-4">
            <div className="grid gap-4 lg:grid-cols-3">
                <div className="space-y-4 lg:col-span-2">
                    <Card title={t('dq.dataset.description')}>
                        <Prose text={profile.record.description} />
                    </Card>
                    <Card title={t('dq.dataset.businessContext')}>
                        <Prose text={profile.record.business_context} />
                    </Card>
                    <Card title={t('dq.dataset.commentary')}>
                        {profile.audit.change_reason_code === '' ? (
                            <Dash />
                        ) : (
                            <p>
                                <span className="font-mono text-xs">
                                    {profile.audit.change_reason_code}
                                </span>{' '}
                                {profile.audit.change_commentary}
                            </p>
                        )}
                    </Card>
                    <Card title={t('dq.dataset.lifecycle')}>
                        <Values
                            fields={[
                                [
                                    t('dq.dataset.asOfDate'),
                                    timeOrDash(profile.provenance.as_of_date),
                                    t('dq.dataset.asOfDateHint'),
                                ],
                                [
                                    t('dq.dataset.ingestion'),
                                    timeOrDash(profile.provenance.ingestion_timestamp),
                                    t('dq.dataset.ingestionHint'),
                                ],
                            ]}
                        />
                    </Card>
                    <Card title={t('dq.dataset.publishTitle')}>
                        {carriage.kind === 'loading' ? (
                            <p className="text-sm text-ink-muted">{t('common.loading')}</p>
                        ) : carriage.kind === 'failed' ? (
                            <Notice tone="error">{carriage.message}</Notice>
                        ) : member === undefined ? (
                            <p className="text-sm text-ink-muted">{t('dq.dataset.publishNone')}</p>
                        ) : (
                            <Values
                                fields={[
                                    [
                                        t('dq.dataset.artefactType'),
                                        <Mono>{member.artefact_type}</Mono>,
                                    ],
                                    [
                                        t('dq.dataset.artefactTable'),
                                        <Mono>{member.artefact_table}</Mono>,
                                        t('dq.dataset.artefactTableHint'),
                                    ],
                                    [
                                        t('dq.dataset.targetSubject'),
                                        <Mono>{member.target_subject}</Mono>,
                                        t('dq.dataset.targetSubjectHint'),
                                    ],
                                    [
                                        t('dq.dataset.staged'),
                                        member.staged_count.toLocaleString(),
                                        t('dq.dataset.stagedHint'),
                                    ],
                                    [
                                        t('dq.dataset.published'),
                                        member.last_run.has_run ? (
                                            (
                                                member.last_run.inserted + member.last_run.updated
                                            ).toLocaleString()
                                        ) : (
                                            <Dash />
                                        ),
                                        member.last_run.has_run
                                            ? t('dq.dataset.publishedHint')
                                            : t('dq.dataset.neverPublished'),
                                    ],
                                    [
                                        t('dq.dataset.optional'),
                                        member.optional ? t('common.yes') : t('common.no'),
                                        t('dq.dataset.optionalHint'),
                                    ],
                                    [
                                        t('dq.dataset.lastPublished'),
                                        last === undefined ? (
                                            '—'
                                        ) : (
                                            <span>
                                                <RelativeTime at={last.published_at} /> ·{' '}
                                                {last.published_by}
                                            </span>
                                        ),
                                        last === undefined
                                            ? t('dq.dataset.lastPublishedGap')
                                            : outcomeLabel(t, last.outcome),
                                    ],
                                    [
                                        t('dq.dataset.readiness'),
                                        reason === null ? (
                                            <Tag>{t('dq.dataset.ready')}</Tag>
                                        ) : (
                                            <Tag tone="down">{t(REASON_KEY[reason])}</Tag>
                                        ),
                                        reason === null
                                            ? t('dq.dataset.readyHint')
                                            : t(OWNER_KEY[reason]),
                                    ],
                                ]}
                            />
                        )}
                    </Card>
                </div>
                <aside className="space-y-4">
                    <Card title={t('dq.dataset.classification')}>
                        <Values
                            fields={[
                                [t('dq.dataset.domain'), textOrDash(profile.record.domain_name)],
                                [
                                    t('dq.dataset.subjectArea'),
                                    textOrDash(profile.record.subject_area_name),
                                ],
                                [t('dq.dataset.catalog'), textOrDash(profile.record.catalog_name)],
                                [
                                    t('dq.dataset.origin'),
                                    <CodedValue
                                        domain="dq_origin"
                                        code={profile.classification.origin_code}
                                        catalogue={catalogue}
                                    />,
                                    t('dq.dataset.originHint'),
                                ],
                                [
                                    t('dq.dataset.nature'),
                                    <CodedValue
                                        domain="dq_nature"
                                        code={profile.classification.nature_code}
                                        catalogue={catalogue}
                                    />,
                                    t('dq.dataset.natureHint'),
                                ],
                                [
                                    t('dq.dataset.treatment'),
                                    <CodedValue
                                        domain="dq_treatment"
                                        code={profile.classification.treatment_code}
                                        catalogue={catalogue}
                                    />,
                                    t('dq.dataset.treatmentHint'),
                                ],
                            ]}
                        />
                    </Card>
                    <SourceCard profile={profile} />
                    <MethodologyCard methodology={profile.methodology} />
                    <AuditCard profile={profile} />
                </aside>
            </div>
            <LastChanged row={{ ...profile.audit }} />
        </div>
    );
}

/**
 * Where the row came from and how its values are derived.
 *
 * The Details tab answers what the dataset is; this answers how it came to be,
 * which is the split the Qt client drew and the reason the methodology is read
 * here and not summarised there. A methodology is a record of its own, so its
 * steps are read as it states them and never counted here.
 */
function Provenance({ profile }: { readonly profile: DatasetProfileResponse }): ReactNode {
    const { t } = useTranslation();
    const methodology = profile.methodology;
    const assigned = methodology.id !== '';
    return (
        <div className="space-y-4">
            <div className="grid gap-4 lg:grid-cols-3">
                <div className="space-y-4 lg:col-span-2">
                    <Card
                        title={t('dq.dataset.methodologyTitle')}
                        subtitle={
                            assigned
                                ? `${methodology.name} · ${t('dq.dataset.methodologyVersion', {
                                      version: String(methodology.version),
                                  })}`
                                : undefined
                        }
                    >
                        {assigned ? (
                            <MethodologySteps methodology={methodology} />
                        ) : (
                            <p className="text-sm text-ink-muted">
                                {t('dq.dataset.methodologyNone')}
                            </p>
                        )}
                    </Card>
                </div>
                <aside className="space-y-4">
                    <SourceCard profile={profile} />
                    <Card title={t('dq.dataset.lineageMetrics')}>
                        <Values
                            fields={[
                                [
                                    t('dq.dataset.upstreamDerivation'),
                                    profile.provenance.upstream_dataset_code === '' ? (
                                        <Dash />
                                    ) : (
                                        <Link
                                            to={datasetPath(
                                                profile.provenance.upstream_dataset_code,
                                            )}
                                            className="font-mono text-xs underline"
                                        >
                                            {profile.provenance.upstream_dataset_code}
                                        </Link>
                                    ),
                                    t('dq.dataset.upstreamDerivationHint'),
                                ],
                                [
                                    t('dq.dataset.lineageDepth'),
                                    String(profile.provenance.lineage_depth),
                                    t('dq.dataset.lineageDepthHint'),
                                ],
                            ]}
                        />
                    </Card>
                    {assigned ? (
                        <Card title={t('dq.dataset.methodologyInfo')}>
                            <Values
                                fields={[
                                    [t('dq.dataset.name'), methodology.name],
                                    [t('dq.dataset.version'), String(methodology.version)],
                                    [t('dq.dataset.id'), <Mono>{methodology.id}</Mono>],
                                    [
                                        t('dq.dataset.logicReference'),
                                        methodology.logic_reference === '' ? (
                                            <Dash />
                                        ) : (
                                            <LogicReference href={methodology.logic_reference} />
                                        ),
                                    ],
                                ]}
                            />
                        </Card>
                    ) : null}
                    <AuditCard profile={profile} />
                </aside>
            </div>
            <p className="text-xs text-ink-muted">{t('dq.dataset.methodologyHint')}</p>
        </div>
    );
}

/** The source the rows were read from, and what the deployment may do with them. */
function SourceCard({ profile }: { readonly profile: DatasetProfileResponse }): ReactNode {
    const { t } = useTranslation();
    return (
        <Card title={t('dq.dataset.sourceAndGovernance')}>
            <Values
                fields={[
                    [t('dq.dataset.sourceSystem'), <Mono>{profile.provenance.source_system}</Mono>],
                    [t('dq.dataset.license'), textOrDash(profile.provenance.license)],
                    [t('dq.dataset.codingScheme'), <Mono>{profile.provenance.coding_scheme}</Mono>],
                ]}
            />
        </Card>
    );
}

/** The methodology's name, version and where its logic is written down. */
function MethodologyCard({
    methodology,
}: {
    readonly methodology: DatasetProfileResponse['methodology'];
}): ReactNode {
    const { t } = useTranslation();
    return (
        <Card title={t('dq.dataset.methodologyTitle')}>
            {methodology.id === '' ? (
                <p className="text-sm text-ink-muted">{t('dq.dataset.methodologyNone')}</p>
            ) : (
                <Values
                    fields={[
                        [t('dq.dataset.name'), methodology.name],
                        [t('dq.dataset.version'), String(methodology.version)],
                        [
                            t('dq.dataset.logicReference'),
                            methodology.logic_reference === '' ? (
                                <Dash />
                            ) : (
                                <LogicReference href={methodology.logic_reference} />
                            ),
                            t('dq.dataset.logicReferenceHint'),
                        ],
                    ]}
                />
            )}
        </Card>
    );
}

/** The version the row carries and who recorded it, when, and why. */
function AuditCard({ profile }: { readonly profile: DatasetProfileResponse }): ReactNode {
    const { t } = useTranslation();
    return (
        <Card title={t('dq.dataset.audit')}>
            <Values
                fields={[
                    [t('dq.dataset.version'), String(profile.audit.version)],
                    [t('dq.dataset.modifiedBy'), <Mono>{profile.audit.modified_by}</Mono>],
                    [t('dq.dataset.recordedAt'), timeOrDash(profile.audit.recorded_at)],
                ]}
            />
        </Card>
    );
}

/**
 * The methodology as the record it is: what it does, then the steps it states.
 *
 * The steps are one text and not a list, because a step is a heading followed by
 * the prose under it, so the text is read as written and a line that states a
 * number is drawn as the heading of the lines under it.
 */
function MethodologySteps({
    methodology,
}: {
    readonly methodology: DatasetProfileResponse['methodology'];
}): ReactNode {
    return (
        <div className="space-y-2">
            {methodology.description === '' ? null : (
                <p className="text-sm">{methodology.description}</p>
            )}
            {stepsOf(methodology.implementation_details).map((step, i) =>
                step.heading ? (
                    <h3
                        key={`step-${i}`}
                        className="pt-2 text-xs font-semibold tracking-wide text-ink-muted uppercase"
                    >
                        {step.text}
                    </h3>
                ) : (
                    <p key={`step-${i}`} className="text-sm">
                        {step.text}
                    </p>
                ),
            )}
        </div>
    );
}

/** One step of a methodology's implementation, or the heading over the steps. */
interface Step {
    readonly heading: boolean;
    readonly text: string;
}

/** The implementation details as the lines they are, blank lines dropped. */
function stepsOf(text: string): readonly Step[] {
    return text
        .split('\n')
        .map((line) => line.trim())
        .filter((line) => line !== '')
        .map((line) => ({ heading: /^\d+\./.test(line), text: line }));
}

/** Where a methodology's logic is written down, opened in a new tab. */
function LogicReference({ href }: { readonly href: string }): ReactNode {
    return (
        <a
            href={href}
            target="_blank"
            rel="noreferrer"
            className="font-mono text-xs break-all underline"
        >
            {href}
        </a>
    );
}

/** One card of a record page: a heading and the values under it. */
function Card({
    title,
    subtitle,
    children,
}: {
    readonly title: string;
    readonly subtitle?: string | undefined;
    readonly children: ReactNode;
}): ReactNode {
    return (
        <section className="rounded-md border border-line bg-surface-raised">
            <div className="p-4">
                <h2 className="text-sm font-medium">
                    {title}
                    {subtitle === undefined ? null : (
                        <span className="ml-2 text-xs font-normal text-ink-muted">{subtitle}</span>
                    )}
                </h2>
                <div className="mt-2">{children}</div>
            </div>
        </section>
    );
}

/** A label and its value, one row each, inside a card. */
function Values({
    fields,
}: {
    readonly fields: readonly (readonly [string, ReactNode, string?])[];
}): ReactNode {
    return (
        <dl className="space-y-2">
            {fields.map(([label, value, hint]) => (
                <div key={label}>
                    <dt className="text-xs text-ink-faint">{label}</dt>
                    <dd className="mt-0.5 text-sm">
                        {value}
                        {hint === undefined || hint === '' ? null : (
                            <span className="mt-0.5 block text-xs text-ink-faint">{hint}</span>
                        )}
                    </dd>
                </div>
            ))}
        </dl>
    );
}

/** A paragraph of a dataset's prose, or the dash that says it states none. */
function Prose({ text }: { readonly text: string }): ReactNode {
    if (text === '') {
        return <Dash />;
    }
    return <p className="text-sm">{text}</p>;
}

/** A value the store does not hold. */
function Dash(): ReactNode {
    return <span className="text-ink-faint">—</span>;
}

/** A code as it is stated, in the monospaced face codes are read in. */
function Mono({ children }: { readonly children: string }): ReactNode {
    if (children === '') {
        return <Dash />;
    }
    return <span className="font-mono text-xs">{children}</span>;
}

/** Some text, or the dash that says the store states none. */
function textOrDash(text: string): ReactNode {
    return text === '' ? <Dash /> : text;
}

/** A wire timestamp drawn as how long ago it was, or the dash that says none. */
function timeOrDash(at: string): ReactNode {
    return at === '' ? <Dash /> : <RelativeTime at={at} />;
}

/**
 * The publishes of one dataset, newest first.
 *
 * A run that failed is drawn beside the runs that worked, because a person
 * asking when a dataset was last published is asking whether the last attempt
 * worked, and a table of the successes answers a different question.
 */
function Publications({
    runs,
    failed,
    message,
}: {
    readonly runs: readonly DatasetPublication[] | undefined;
    readonly failed: boolean;
    readonly message: string | undefined;
}): ReactNode {
    const { t } = useTranslation();
    const navigate = useNavigate();
    if (failed) {
        return (
            <section className="rounded-md border border-line bg-surface-raised">
                <div className="p-4">
                    <h2 className="text-sm font-medium">{t('dq.dataset.publicationsTitle')}</h2>
                </div>
                <div className="px-4 pb-4">
                    <Notice tone="error">{message ?? ''}</Notice>
                </div>
            </section>
        );
    }
    if (runs === undefined) {
        return <p className="text-sm text-ink-muted">{t('common.loading')}</p>;
    }
    if (runs.length === 0) {
        return (
            <section className="rounded-md border border-line bg-surface-raised">
                <div className="p-4">
                    <h2 className="text-sm font-medium">{t('dq.dataset.publicationsTitle')}</h2>
                    <p className="mt-1 text-xs text-ink-muted">
                        {t('dq.dataset.publicationsNone')}
                    </p>
                </div>
            </section>
        );
    }
    return (
        <section className="overflow-x-auto rounded-md border border-line bg-surface-raised">
            <table className="w-full text-left text-sm">
                <thead>
                    <tr className="border-b border-line text-xs text-ink-muted">
                        <th className="px-4 py-2 font-medium">{t('dq.dataset.runWhen')}</th>
                        <th className="px-4 py-2 font-medium">{t('dq.dataset.runBy')}</th>
                        <th className="px-4 py-2 font-medium">{t('dq.dataset.runMode')}</th>
                        <th className="px-4 py-2 text-right font-medium">
                            {t('dq.dataset.runInserted')}
                        </th>
                        <th className="px-4 py-2 text-right font-medium">
                            {t('dq.dataset.runUpdated')}
                        </th>
                        <th className="px-4 py-2 text-right font-medium">
                            {t('dq.dataset.runSkipped')}
                        </th>
                        <th className="px-4 py-2 text-right font-medium">
                            {t('dq.dataset.runDeleted')}
                        </th>
                        <th className="px-4 py-2 font-medium">{t('dq.dataset.runOutcome')}</th>
                        <th className="px-4 py-2 font-medium">{t('dq.dataset.runReceipt')}</th>
                    </tr>
                </thead>
                <tbody>
                    {runs.map((run, i) => {
                        /*
                         * The receipt of a run is the fifth step of the publish
                         * rail, addressed by the bundle that carries the dataset
                         * and the instance the run recorded. A run recorded before
                         * the log named its instance has no receipt to open, and
                         * a row that offered one would lead nowhere.
                         */
                        const receipt =
                            run.instance_id === ''
                                ? undefined
                                : publicationRunPath(run.instance_id);
                        return (
                            <tr
                                key={`${run.published_at}-${i}`}
                                className={
                                    receipt === undefined
                                        ? 'border-b border-line-subtle last:border-b-0'
                                        : 'cursor-pointer border-b border-line-subtle last:border-b-0 hover:bg-surface-hover'
                                }
                                onClick={
                                    receipt === undefined ? undefined : () => navigate(receipt)
                                }
                                onKeyDown={
                                    receipt === undefined
                                        ? undefined
                                        : (event) => {
                                              if (event.key === 'Enter' || event.key === ' ') {
                                                  navigate(receipt);
                                              }
                                          }
                                }
                                tabIndex={receipt === undefined ? undefined : 0}
                            >
                                <td className="px-4 py-2">
                                    <RelativeTime at={run.published_at} />
                                </td>
                                <td className="px-4 py-2 font-mono text-xs">{run.published_by}</td>
                                <td className="px-4 py-2 font-mono text-xs">{run.mode}</td>
                                <td className="px-4 py-2 text-right font-mono text-xs">
                                    {run.records_inserted.toLocaleString()}
                                </td>
                                <td className="px-4 py-2 text-right font-mono text-xs">
                                    {run.records_updated.toLocaleString()}
                                </td>
                                <td className="px-4 py-2 text-right font-mono text-xs">
                                    {run.records_skipped.toLocaleString()}
                                </td>
                                <td className="px-4 py-2 text-right font-mono text-xs">
                                    {run.records_deleted.toLocaleString()}
                                </td>
                                <td className="px-4 py-2">
                                    <Tag tone={outcomeTone(run.outcome)}>
                                        {outcomeLabel(t, run.outcome)}
                                    </Tag>
                                    {messagesOf(run).map((one) => (
                                        <span
                                            key={one}
                                            className="mt-1 block text-xs text-ink-faint"
                                        >
                                            {one}
                                        </span>
                                    ))}
                                </td>
                                <td className="px-4 py-2 text-xs">
                                    {receipt === undefined ? (
                                        <span
                                            className="text-ink-faint"
                                            title={t('dq.dataset.runNoReceipt')}
                                        >
                                            —
                                        </span>
                                    ) : (
                                        <Link
                                            className="text-accent hover:text-accent-bright"
                                            to={receipt}
                                        >
                                            {t('dq.dataset.runOpen')}
                                        </Link>
                                    )}
                                </td>
                            </tr>
                        );
                    })}
                </tbody>
            </table>
        </section>
    );
}

/**
 * One staged row, drawn as the record it is and corrected.
 *
 * The screen exists to keep two acts apart, so it states both before either is
 * taken: a save changes the staged row, and the target tables keep the old value
 * until the dataset is published. A save never implies that the target changed.
 *
 * The row is named by the identity the store gave it, which the contents read
 * hands out with each row, and the editor reads the record by that identity
 * because a page read drops the version and the provenance.
 *
 * The hazard is stated before the save: the seeder rewrites a staging table from
 * its source, so a hand correction is reverted by the next seed unless the source
 * file changes too.
 */
function RowEditor({
    code,
    table,
    rowId,
    onBack,
}: {
    readonly code: string;
    readonly table: string;
    readonly rowId: string;
    readonly onBack: () => void;
}): ReactNode {
    const { t } = useTranslation();
    const [search, setSearch] = useSearchParams();
    const client = useQueryClient();
    const record = useQuery({
        queryKey: ['dq-row', code, table, rowId],
        queryFn: () => readDatasetRow(code, table, rowId),
    });
    /*
     * Only the fields a person actually changed, so a save states the change it
     * makes rather than every column the row carries. A value set back to the one
     * the row holds stops being a change.
     */
    const [edited, setEdited] = useState<Readonly<Record<string, string>>>({});
    const [commentary, setCommentary] = useState('');
    const changed = Object.keys(edited).length > 0;
    const reason = useReason('amend', changed);
    const save = useMutation({
        mutationFn: async () =>
            updateDatasetRow({
                datasetCode: code,
                tableName: table,
                rowId,
                changes: edited,
                changeReasonCode: reason.code,
                changeCommentary: commentary.trim(),
            }),
        onSuccess: () => {
            setEdited({});
            setCommentary('');
            void client.invalidateQueries({ queryKey: ['dq-row', code, table, rowId] });
            void client.invalidateQueries({ queryKey: ['dq-rows', code, table] });
        },
    });

    const back = (
        <button type="button" className="text-xs text-accent underline" onClick={onBack}>
            {t('dq.dataset.row.allRows')}
        </button>
    );
    if (record.isError) {
        return (
            <section className="rounded-md border border-line bg-surface-raised">
                <div className="space-y-3 p-4">
                    {back}
                    <Notice tone="error">{record.error.message}</Notice>
                </div>
            </section>
        );
    }
    if (record.data === undefined) {
        return <p className="text-sm text-ink-muted">{t('common.loading')}</p>;
    }

    const row = record.data.row;
    const stated = (name: string): string => {
        const value = row[name];
        return value === null || value === undefined ? '' : String(value);
    };
    const setValue = (name: string, value: string): void => {
        setEdited((previous) => {
            const next = { ...previous };
            if (value === stated(name)) {
                delete next[name];
            } else {
                next[name] = value;
            }
            return next;
        });
    };
    const missing = reason.needsCommentary && commentary.trim() === '';
    const maySave = changed && reason.code !== '' && !missing && !save.isPending;

    return (
        <section className="rounded-md border border-line bg-surface-raised">
            <div className="space-y-4 p-4">
                {back}
                <h2 className="font-mono text-sm font-medium">{rowId}</h2>
                <p className="text-sm text-ink-muted">{t('dq.dataset.row.lead')}</p>

                <Notice tone="warn">{t('dq.dataset.row.hazard')}</Notice>

                <div className="grid gap-x-8 gap-y-1 text-sm sm:grid-cols-2">
                    <Fact label={t('dq.dataset.row.version')}>{stated('version')}</Fact>
                    <Fact label={t('dq.dataset.row.modifiedBy')}>
                        {stated('modified_by') === ''
                            ? t('dq.dataset.row.never')
                            : stated('modified_by')}
                    </Fact>
                    <Fact label={t('dq.dataset.row.recordedAt')}>
                        {stated('recorded_at') === ''
                            ? t('dq.dataset.row.never')
                            : stated('recorded_at')}
                    </Fact>
                    <Fact label={t('dq.dataset.row.lastReason')}>
                        {stated('change_reason_code') === ''
                            ? t('dq.dataset.row.never')
                            : stated('change_reason_code')}
                    </Fact>
                </div>

                <div className="grid gap-3 sm:grid-cols-2">
                    {record.data.columns.map((column) => (
                        <Field key={column.name} label={column.name}>
                            <Input
                                value={edited[column.name] ?? stated(column.name)}
                                onChange={(event) => setValue(column.name, event.target.value)}
                            />
                        </Field>
                    ))}
                </div>

                <ReasonFields
                    reason={reason}
                    commentary={commentary}
                    onCommentary={setCommentary}
                    missing={missing}
                />

                {save.isError ? <Notice tone="error">{save.error.message}</Notice> : null}
                {save.isSuccess ? (
                    <Notice tone="success">
                        {t('dq.dataset.row.saved')}{' '}
                        <button
                            type="button"
                            className="text-accent underline"
                            onClick={() => {
                                const params = new URLSearchParams(search);
                                params.set('tab', 'publish');
                                params.delete('row');
                                setSearch(params);
                            }}
                        >
                            {t('dq.dataset.row.republish')}
                        </button>
                    </Notice>
                ) : null}

                <div className="flex flex-wrap items-center gap-2">
                    <Button
                        variant="primary"
                        icon="save"
                        disabled={!maySave}
                        onClick={() => save.mutate()}
                    >
                        {t('dq.dataset.row.save')}
                    </Button>
                    <span className="text-xs text-ink-muted">{t('dq.dataset.row.reach')}</span>
                </div>
            </div>
        </section>
    );
}

/**
 * What a dataset has staged: the tables its artefact type names, and the rows of
 * one of them.
 *
 * A dataset does not sit in one table. Its artefact type names a table or a
 * family of them, and every family carries its own columns, so the tab lists the
 * tables first — each with its own columns and its own staged count — and a
 * table is opened to read its rows. The open table is held in the address, so a
 * link reopens the same rows and Back returns to the list.
 */
function Contents({
    code,
    artefactType,
}: {
    readonly code: string;
    readonly artefactType: string;
}): ReactNode {
    const { t } = useTranslation();
    const [search, setSearch] = useSearchParams();
    const table = search.get('table') ?? '';
    const rowId = search.get('row') ?? '';
    // The page is held in the address the way every list holds it: `from` is the
    // first row, omitted on the first page, and `size` is omitted at the default.
    const offset = pageNumber(search.get('from'), 0);
    const pageSize = Math.min(
        Math.max(pageNumber(search.get('size'), DEFAULT_PAGE_SIZE), 1),
        LOAD_ALL_LIMIT,
    );
    const tables = useQuery({
        queryKey: ['dq-tables', code],
        queryFn: () => readDatasetTables(code),
    });
    const rows = useQuery({
        queryKey: ['dq-rows', code, table, offset, pageSize],
        queryFn: () => readDatasetRows(code, table, pageSize, offset),
        enabled: table !== '',
    });
    const move = (next: number): void => {
        const params = new URLSearchParams(search);
        if (next === 0) {
            params.delete('from');
        } else {
            params.set('from', String(next));
        }
        setSearch(params);
    };
    const resize = (size: number): void => {
        const params = new URLSearchParams(search);
        params.delete('from');
        if (size === DEFAULT_PAGE_SIZE) {
            params.delete('size');
        } else {
            params.set('size', String(size));
        }
        setSearch(params);
    };

    if (tables.isError) {
        return <Notice tone="error">{tables.error.message}</Notice>;
    }
    if (tables.data === undefined) {
        return <p className="text-sm text-ink-muted">{t('common.loading')}</p>;
    }
    if (table !== '' && rowId !== '') {
        return (
            <RowEditor
                code={code}
                table={table}
                rowId={rowId}
                onBack={() => setSearch({ tab: 'contents', table })}
            />
        );
    }
    if (table !== '') {
        return (
            <TableRows
                code={code}
                table={table}
                rows={rows.data}
                offset={offset}
                pageSize={pageSize}
                onMove={move}
                onPageSize={resize}
                failed={rows.isError}
                message={rows.error?.message}
                onBack={() => setSearch({ tab: 'contents' })}
                onOpenRow={(id) => setSearch({ tab: 'contents', table, row: id })}
            />
        );
    }
    return (
        <TableList
            code={code}
            artefactType={artefactType}
            tables={tables.data}
            onOpen={(name) => setSearch({ tab: 'contents', table: name })}
        />
    );
}

/** The tables a dataset stages into, as the one list a person picks from. */
function TableList({
    code,
    artefactType,
    tables,
    onOpen,
}: {
    readonly code: string;
    readonly artefactType: string;
    readonly tables: readonly DatasetTable[];
    readonly onOpen: (table: string) => void;
}): ReactNode {
    const { t } = useTranslation();
    return (
        <section className="overflow-x-auto rounded-md border border-line bg-surface-raised">
            <div className="p-4">
                <h2 className="text-sm font-medium">
                    {t('dq.dataset.contentsTitle')}
                    {artefactType === '' ? null : (
                        <span className="ml-2 font-mono text-xs text-ink-muted">
                            {artefactType}
                        </span>
                    )}
                </h2>
                <p className="mt-1 text-xs text-ink-muted">
                    {t('dq.dataset.contentsLead', { count: tables.length, code })}
                </p>
            </div>
            <table className="w-full text-left text-sm">
                <thead>
                    <tr className="border-b border-line text-xs text-ink-muted">
                        <th className="px-4 py-2 font-medium">{t('dq.dataset.table')}</th>
                        <th className="px-4 py-2 font-medium">{t('dq.dataset.columns')}</th>
                        <th className="px-4 py-2 text-right font-medium">
                            {t('dq.dataset.staged')}
                        </th>
                    </tr>
                </thead>
                <tbody>
                    {tables.map((one) => (
                        <tr
                            key={one.table_name}
                            className="cursor-pointer border-b border-line-subtle last:border-b-0 hover:bg-surface-hover"
                            tabIndex={0}
                            role="button"
                            onClick={() => onOpen(one.table_name)}
                            onKeyDown={(event) => {
                                if (event.key === 'Enter' || event.key === ' ') {
                                    event.preventDefault();
                                    onOpen(one.table_name);
                                }
                            }}
                        >
                            <td className="px-4 py-2 font-mono text-xs">{one.table_name}</td>
                            <td className="px-4 py-2 text-xs text-ink-muted">
                                {one.columns === '' ? '—' : one.columns}
                            </td>
                            <td className="px-4 py-2 text-right font-mono text-xs">
                                {one.staged_count.toLocaleString()}
                            </td>
                        </tr>
                    ))}
                </tbody>
            </table>
        </section>
    );
}

/** One table's rows, drawn as the columns the rows carry state them. */
function TableRows({
    code,
    table,
    rows,
    offset,
    pageSize,
    onMove,
    onPageSize,
    failed,
    message,
    onBack,
    onOpenRow,
}: {
    readonly code: string;
    readonly table: string;
    readonly rows: DatasetRowsPage | undefined;
    readonly offset: number;
    readonly pageSize: number;
    readonly onMove: (offset: number) => void;
    readonly onPageSize: (pageSize: number) => void;
    readonly failed: boolean;
    readonly message: string | undefined;
    readonly onBack: () => void;
    readonly onOpenRow: (rowId: string) => void;
}): ReactNode {
    const { t } = useTranslation();
    const back = (
        <button type="button" className="text-xs text-accent underline" onClick={onBack}>
            {t('dq.dataset.allTables')}
        </button>
    );
    if (failed) {
        return (
            <section className="rounded-md border border-line bg-surface-raised">
                <div className="space-y-3 p-4">
                    {back}
                    <Notice tone="error">{message ?? ''}</Notice>
                </div>
            </section>
        );
    }
    if (rows === undefined) {
        return <p className="text-sm text-ink-muted">{t('common.loading')}</p>;
    }
    return (
        <section className="overflow-x-auto rounded-md border border-line bg-surface-raised">
            <div className="p-4">
                {back}
                <h2 className="mt-2 font-mono text-sm font-medium">{table}</h2>
                <p className="mt-1 text-xs text-ink-muted">
                    {t('dq.dataset.rowsLead', { code, count: rows.total.toLocaleString() })}
                </p>
            </div>
            {rows.rows.length === 0 ? (
                <p className="px-4 pb-4 text-sm text-ink-muted">
                    {t('dq.dataset.rowsNone', { code })}
                </p>
            ) : (
                <table className="w-full text-left text-sm">
                    <thead>
                        <tr className="border-b border-line text-xs text-ink-muted">
                            {rows.columns.map((column) => (
                                <th
                                    key={column.name}
                                    className="px-4 py-2 font-medium"
                                    title={column.type}
                                >
                                    {column.name}
                                </th>
                            ))}
                            <th className="px-4 py-2 font-medium" />
                        </tr>
                    </thead>
                    <tbody>
                        {rows.rows.map((row, i) => (
                            <tr key={i} className="border-b border-line-subtle last:border-b-0">
                                {rows.columns.map((column) => (
                                    <td key={column.name} className="px-4 py-2 font-mono text-xs">
                                        <Cell column={column} value={row[column.name]} />
                                    </td>
                                ))}
                                {/* The row is named by the identity the page read
                                    hands out, so a correction opens the record the
                                    store gave a name to and not a row position. */}
                                <td className="px-4 py-2 text-right">
                                    {typeof row['row_id'] === 'string' && row['row_id'] !== '' ? (
                                        <button
                                            type="button"
                                            className="text-xs text-accent underline"
                                            onClick={() => onOpenRow(String(row['row_id']))}
                                        >
                                            {t('dq.dataset.row.open')}
                                        </button>
                                    ) : null}
                                </td>
                            </tr>
                        ))}
                    </tbody>
                </table>
            )}
            <div className="border-t border-line px-4 pb-3">
                <Pager
                    offset={offset}
                    shown={rows.rows.length}
                    total={rows.total}
                    pageSize={pageSize}
                    showing={t('dq.dataset.rowsShowing', {
                        first: String(pageBounds(offset, rows.rows.length).first),
                        last: String(pageBounds(offset, rows.rows.length).last),
                        total: rows.total.toLocaleString(),
                    })}
                    onMove={onMove}
                    onPageSize={onPageSize}
                />
            </div>
        </section>
    );
}

/** A page parameter, or its default when the address states none or nonsense. */
function pageNumber(raw: string | null, fallback: number): number {
    const value = Number.parseInt(raw ?? '', 10);
    return Number.isNaN(value) || value < 0 ? fallback : value;
}

/** One row's value in one column, drawn as the column's kind says it is. */
function Cell({
    column,
    value,
}: {
    readonly column: DatasetRowColumn;
    readonly value: unknown;
}): ReactNode {
    return column.kind === 'image' ? <StoredImage code={cellText(value)} /> : cellText(value);
}

/**
 * One image the store holds, drawn small.
 *
 * The cell answers the image's code and the server answers its bytes at the type
 * the store holds them at, so the browser draws and caches a picture and no page
 * carries a byte array. An image the store no longer holds, or one this caller
 * may not read, is a dash rather than a broken picture: a broken icon states
 * nothing, and a dash states that there is nothing to draw.
 */
function StoredImage({ code }: { readonly code: string }): ReactNode {
    const [failed, setFailed] = useState(false);
    if (code === '—' || code === '' || failed) {
        return <Dash />;
    }
    return (
        <img
            src={imageSrc(code)}
            alt={code}
            title={code}
            loading="lazy"
            className="h-7 w-10 shrink-0 rounded-[2px] object-cover ring-1 ring-line"
            onError={() => setFailed(true)}
        />
    );
}

/** One cell of a row, as the store's JSON holds it. */
function cellText(value: unknown): string {
    if (value === null || value === undefined) {
        return '—';
    }
    if (typeof value === 'string') {
        return value;
    }
    if (typeof value === 'number' || typeof value === 'boolean') {
        return String(value);
    }
    return JSON.stringify(value);
}
