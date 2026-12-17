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

/**
 * The service catalogue: every process the registry describes, with the
 * details it states and the two reads that follow from them.
 *
 * The list is the screen's way in, ordered by the name a person reads, and it
 * carries the entries the installation does not run as well as the ones it
 * does. Choosing an entry opens three tabs: the details the registry states,
 * the runtime the heartbeat shows, and the logs the service wrote, which are
 * the telemetry screen's own chart and table narrowed to one service.
 */

import { useState, type ReactNode } from 'react';
import { Link, useParams } from 'react-router';
import { useQuery } from '@tanstack/react-query';
import { api, type LogsRange } from '../api/client.js';
import type { ServiceDetails } from '@ores/wire-protocol/browser';
import { useTranslation } from '../i18n/Provider.js';
import { Notice, PageHeader, Tag } from '../ui/Primitives.js';
import { AreaTrail } from '../shell/AreaTrail.js';
import { PATHS, secretPath } from '../shell/paths.js';
import { SERVICES_QUERY_KEY } from './InstallationHealth.js';
import { InstanceStateTag } from './OperationsParts.js';
import { LogsHistogram, bucketWindow, clockRange } from './LogsHistogram.js';
import { logTime } from './LogsPage.js';

/** The range presets the logs tab offers, in the order it shows them. */
const RANGES: readonly LogsRange[] = ['15m', '1h', '6h', '24h'];

type Tab = 'details' | 'runtime' | 'logs';

const TABS: readonly Tab[] = ['details', 'runtime', 'logs'];

/**
 * The logs a service wrote, in the telemetry screen's chart and a page of its
 * table, narrowed to the service and nothing else.
 */
function ServiceLogs({ service }: { readonly service: string }): ReactNode {
    const { t } = useTranslation();
    const [range, setRange] = useState<LogsRange>('1h');
    const [drill, setDrill] = useState<number | null>(null);

    const filter = {
        range,
        services: [service],
        level: '',
        source: '',
        component: '',
        tag: '',
        message: '',
    };
    const histogram = useQuery({
        queryKey: ['operations', 'service-logs-histogram', service, range],
        queryFn: () => api.logsHistogram(filter),
    });
    const window =
        drill === null || histogram.data === undefined ? null : bucketWindow(histogram.data, drill);
    const logs = useQuery({
        queryKey: [
            'operations',
            'service-logs',
            service,
            range,
            window?.start ?? '',
            window?.end ?? '',
        ],
        queryFn: () =>
            api.logs({
                ...filter,
                offset: 0,
                limit: 25,
                ...(window === null ? {} : { start: window.start, end: window.end }),
            }),
    });

    return (
        <div className="space-y-4">
            <header className="flex flex-wrap items-end justify-between gap-3">
                <label className="flex items-center gap-2 text-xs text-ink-faint">
                    {t('operations.catalogue.logs.range')}
                    <select
                        className="rounded border border-line bg-surface-base px-2 py-1 text-ink"
                        value={range}
                        onChange={(event) => {
                            setRange(event.target.value as LogsRange);
                            setDrill(null);
                        }}
                    >
                        {RANGES.map((option) => (
                            <option key={option} value={option}>
                                {t(`operations.logs.range.${option}`)}
                            </option>
                        ))}
                    </select>
                </label>
                <Link to="/operations/logs" className="text-xs text-accent underline">
                    {t('operations.catalogue.logs.open')}
                </Link>
            </header>

            {histogram.isPending ? (
                <p className="text-sm text-ink-muted">{t('common.loading')}</p>
            ) : histogram.isError ? (
                <Notice tone="error">{histogram.error.message}</Notice>
            ) : (
                <LogsHistogram view={histogram.data} selected={drill} onSelect={setDrill} />
            )}

            {window !== null && (
                <p className="text-xs text-ink-faint">
                    {clockRange(new Date(window.start), new Date(window.end))}
                </p>
            )}

            {logs.isPending ? (
                <p className="text-sm text-ink-muted">{t('common.loading')}</p>
            ) : logs.isError ? (
                <Notice tone="error">{logs.error.message}</Notice>
            ) : logs.data.entries.length === 0 ? (
                <p className="text-sm text-ink-muted">{t('operations.catalogue.logs.empty')}</p>
            ) : (
                <table className="w-full text-left text-sm">
                    <thead className="text-xs text-ink-faint">
                        <tr>
                            <th className="whitespace-nowrap py-1 pr-4 font-normal">
                                {t('operations.services.columns.lastHeartbeat')}
                            </th>
                            <th className="whitespace-nowrap py-1 pr-4 font-normal">
                                {t('operations.logs.columns.level')}
                            </th>
                            <th className="whitespace-nowrap py-1 pr-4 font-normal">
                                {t('operations.logs.columns.component')}
                            </th>
                            <th className="py-1 font-normal">
                                {t('operations.logs.columns.message')}
                            </th>
                        </tr>
                    </thead>
                    <tbody className="divide-y divide-line-subtle">
                        {logs.data.entries.map((entry) => (
                            <tr key={entry.id}>
                                <td className="whitespace-nowrap py-2 pr-4 align-top font-mono">
                                    {logTime(entry.timestamp) ?? '—'}
                                </td>
                                <td className="whitespace-nowrap py-2 pr-4 align-top">
                                    <Tag
                                        tone={
                                            entry.level === 'error'
                                                ? 'down'
                                                : entry.level === 'warn'
                                                  ? 'warn'
                                                  : 'neutral'
                                        }
                                    >
                                        {entry.level}
                                    </Tag>
                                </td>
                                <td className="max-w-[16rem] truncate py-2 pr-4 align-top font-mono">
                                    {entry.component}
                                </td>
                                <td className="break-words py-2 align-top">{entry.message}</td>
                            </tr>
                        ))}
                    </tbody>
                </table>
            )}
        </div>
    );
}

/** One labelled fact of the details tab. */
function Fact({
    label,
    children,
}: {
    readonly label: string;
    readonly children: ReactNode;
}): ReactNode {
    return (
        <div className="grid gap-0.5">
            <span className="text-xs text-ink-faint">{label}</span>
            <span className="text-sm text-ink">{children}</span>
        </div>
    );
}

/**
 * The vault secret that holds a database service's password.
 *
 * The registry states the secret by name for a unit that holds no database, and
 * the vault provisioning names a database service's secret after its psql
 * variable, under the services folder. A service with neither has none.
 */
function passwordSecretOf(entry: ServiceDetails): string | null {
    if (entry.password_secret !== null && entry.password_secret !== '') {
        return entry.password_secret;
    }
    if (entry.db_access === null) {
        return null;
    }
    return `services/${entry.db_access.psql_var}_password`;
}

/**
 * The secrets a service reads: what the registry lists, and the password the
 * vault holds for it.
 *
 * The registry lists a unit's publisher keys and the secrets the deployment
 * places for it. A database service's own password is not in those lists: the
 * vault names it by convention, so it is added here rather than left to read as
 * no secret at all.
 */
function secretRowsOf(entry: ServiceDetails): readonly { ref_kind: string; name: string }[] {
    const rows: { ref_kind: string; name: string }[] = [...entry.secret_refs];
    const password = passwordSecretOf(entry);
    if (password !== null) {
        rows.push({ ref_kind: 'password', name: password });
    }
    return rows;
}

/** The details the registry states for one entry. */
function ServiceDetails({ service }: { readonly service: string }): ReactNode {
    const { t } = useTranslation();
    const details = useQuery({
        queryKey: ['operations', 'service-details', service],
        queryFn: () => api.serviceDetails(service),
    });

    if (details.isPending) return <p className="text-sm text-ink-muted">{t('common.loading')}</p>;
    if (details.isError) return <Notice tone="error">{details.error.message}</Notice>;
    const entry = details.data;
    if (entry === null) {
        return <Notice tone="warn">{t('operations.catalogue.unknown', { service })}</Notice>;
    }

    const secrets = secretRowsOf(entry);

    return (
        <div className="grid gap-5">
            <div className="grid gap-4 sm:grid-cols-2">
                <Fact label={t('operations.catalogue.field.displayName')}>
                    {entry.display_name}
                </Fact>
                <Fact label={t('operations.catalogue.field.description')}>{entry.description}</Fact>
                <Fact label={t('operations.catalogue.field.summary')}>{entry.summary}</Fact>
                <Fact label={t('operations.catalogue.field.email')}>{entry.email || '—'}</Fact>
                <Fact label={t('operations.catalogue.field.account')}>
                    {entry.service_account === null ? (
                        t('operations.catalogue.field.accountNone')
                    ) : (
                        <Link
                            to={`${PATHS.people}/${encodeURIComponent(entry.service_account)}`}
                            className="font-mono text-xs text-accent underline"
                        >
                            {entry.service_account}
                        </Link>
                    )}
                </Fact>
                <Fact label={t('operations.catalogue.field.runtime')}>
                    {entry.runtime === '' ? '—' : entry.runtime}
                </Fact>
                <Fact label={t('operations.catalogue.field.entryPoint')}>
                    <span className="font-mono text-xs">{entry.entry_point || '—'}</span>
                </Fact>
                <Fact label={t('operations.catalogue.field.dependencies')}>
                    {entry.dependencies.length === 0 ? (
                        t('operations.catalogue.field.noDependencies')
                    ) : (
                        <span className="flex flex-wrap gap-2">
                            {entry.dependencies.map((dependency) => (
                                <Link
                                    key={dependency}
                                    to={`${PATHS.serviceCatalogue}/${encodeURIComponent(dependency)}`}
                                    className="font-mono text-xs text-accent underline"
                                >
                                    {dependency}
                                </Link>
                            ))}
                        </span>
                    )}
                </Fact>
            </div>

            <section className="space-y-2">
                <h3 className="text-sm font-medium">{t('operations.catalogue.field.dbAccess')}</h3>
                {entry.db_access === null ? (
                    <p className="text-sm text-ink-muted">
                        {t('operations.catalogue.field.noDatabase')}
                    </p>
                ) : (
                    <div className="grid gap-3 sm:grid-cols-2">
                        <Fact label={t('operations.catalogue.field.psqlVar')}>
                            <span className="font-mono text-xs">{entry.db_access.psql_var}</span>
                        </Fact>
                        <Fact label={t('operations.catalogue.field.envKey')}>
                            {passwordSecretOf(entry) === null ? (
                                <span className="font-mono text-xs">{entry.db_access.env_key}</span>
                            ) : (
                                <Link
                                    to={secretPath(passwordSecretOf(entry) ?? '')}
                                    className="font-mono text-xs text-accent underline"
                                >
                                    {entry.db_access.env_key}
                                </Link>
                            )}
                        </Fact>
                        <Fact label={t('operations.catalogue.field.iamRole')}>
                            <span className="font-mono text-xs">{entry.db_access.iam_role}</span>
                        </Fact>
                        <Fact label={t('operations.catalogue.field.accountVar')}>
                            <span className="font-mono text-xs">
                                {entry.db_access.account_var ?? '—'}
                            </span>
                        </Fact>
                    </div>
                )}
            </section>

            <section className="space-y-2">
                <h3 className="text-sm font-medium">{t('operations.catalogue.field.grants')}</h3>
                {entry.grants.length === 0 ? (
                    <p className="text-sm text-ink-muted">
                        {t('operations.catalogue.field.noGrants')}
                    </p>
                ) : (
                    <table className="w-full text-left text-sm">
                        <thead className="text-xs text-ink-faint">
                            <tr>
                                <th className="py-1 pr-4 font-normal">
                                    {t('operations.catalogue.field.grantsKind')}
                                </th>
                                <th className="py-1 pr-4 font-normal">
                                    {t('operations.catalogue.field.grantsPrefix')}
                                </th>
                                <th className="py-1 font-normal">
                                    {t('operations.catalogue.field.grantsComment')}
                                </th>
                            </tr>
                        </thead>
                        <tbody className="divide-y divide-line-subtle">
                            {entry.grants.map((grant) => (
                                <tr key={`${grant.grant_kind}:${grant.prefix}`}>
                                    <td className="whitespace-nowrap py-2 pr-4 align-top text-xs">
                                        {grant.grant_kind}
                                    </td>
                                    <td className="whitespace-nowrap py-2 pr-4 align-top font-mono text-xs">
                                        {grant.prefix}
                                    </td>
                                    <td className="py-2 align-top text-xs text-ink-muted">
                                        {grant.comment}
                                    </td>
                                </tr>
                            ))}
                        </tbody>
                    </table>
                )}
            </section>

            <section className="space-y-2">
                <h3 className="text-sm font-medium">{t('operations.catalogue.field.secrets')}</h3>
                {secrets.length === 0 ? (
                    <p className="text-sm text-ink-muted">
                        {t('operations.catalogue.field.noSecrets')}
                    </p>
                ) : (
                    <table className="w-full text-left text-sm">
                        <thead className="text-xs text-ink-faint">
                            <tr>
                                <th className="py-1 pr-4 font-normal">
                                    {t('operations.catalogue.field.secretKind')}
                                </th>
                                <th className="py-1 font-normal">
                                    {t('operations.catalogue.field.secretName')}
                                </th>
                            </tr>
                        </thead>
                        <tbody className="divide-y divide-line-subtle">
                            {secrets.map((ref) => (
                                <tr key={`${ref.ref_kind}:${ref.name}`}>
                                    <td className="whitespace-nowrap py-2 pr-4 align-top text-xs">
                                        {ref.ref_kind}
                                    </td>
                                    <td className="whitespace-nowrap py-2 align-top font-mono text-xs">
                                        {ref.name}
                                    </td>
                                </tr>
                            ))}
                        </tbody>
                    </table>
                )}
            </section>
        </div>
    );
}

/** The instances the heartbeat shows for one service. */
function ServiceRuntime({ service }: { readonly service: string }): ReactNode {
    const { t } = useTranslation();
    const roster = useQuery({ queryKey: SERVICES_QUERY_KEY, queryFn: api.services });
    if (roster.isPending) return <p className="text-sm text-ink-muted">{t('common.loading')}</p>;
    if (roster.isError) return <Notice tone="error">{roster.error.message}</Notice>;
    const slots = roster.data.filter((row) => row.service_name === service);
    if (slots.length === 0) {
        return <p className="text-sm text-ink-muted">{t('operations.catalogue.runtime.none')}</p>;
    }
    const ageLabel = (seconds: number): string =>
        seconds < 60
            ? t('operations.services.age.seconds', { seconds })
            : seconds < 3600
              ? t('operations.services.age.minutesSeconds', {
                    minutes: Math.floor(seconds / 60),
                    seconds: seconds % 60,
                })
              : t('operations.services.age.hoursMinutes', {
                    hours: Math.floor(seconds / 3600),
                    minutes: Math.floor((seconds % 3600) / 60),
                });
    return (
        <table className="w-full text-left text-sm">
            <thead className="text-xs text-ink-faint">
                <tr>
                    <th className="py-1 pr-4 font-normal">
                        {t('operations.services.columns.instance')}
                    </th>
                    <th className="py-1 pr-4 font-normal">
                        {t('operations.services.columns.status')}
                    </th>
                    <th className="py-1 pr-4 font-normal">
                        {t('operations.services.columns.version')}
                    </th>
                    <th className="py-1 font-normal">
                        {t('operations.services.columns.lastHeartbeat')}
                    </th>
                </tr>
            </thead>
            <tbody className="divide-y divide-line-subtle">
                {slots.map((slot) => (
                    <tr key={slot.slot}>
                        <td className="py-2 pr-4 align-top font-mono text-xs">
                            {slot.instance_id ?? '—'}
                            {slot.host_id === null ? '' : ` on ${slot.host_id}`}
                        </td>
                        <td className="py-2 pr-4 align-top">
                            <InstanceStateTag state={slot.state} />
                        </td>
                        <td className="py-2 pr-4 align-top font-mono text-xs">
                            {slot.version ?? '—'}
                        </td>
                        <td className="py-2 align-top text-xs text-ink-muted">
                            {slot.age_seconds === null
                                ? '—'
                                : t('operations.services.ago', { age: ageLabel(slot.age_seconds) })}
                        </td>
                    </tr>
                ))}
            </tbody>
        </table>
    );
}

export function ServiceCataloguePage(): ReactNode {
    const { t } = useTranslation();
    const params = useParams<{ serviceName?: string }>();
    const [tab, setTab] = useState<Tab>('details');
    const selected = params.serviceName ?? '';

    const catalogue = useQuery({
        queryKey: ['operations', 'service-catalogue'],
        queryFn: api.serviceCatalogue,
    });

    return (
        <div className="space-y-6">
            <div>
                <AreaTrail area="operations" screen={t('operations.catalogue.title')} />
                <PageHeader
                    title={t('operations.catalogue.title')}
                    description={t('operations.catalogue.description')}
                />
            </div>

            {catalogue.isPending ? (
                <p className="text-sm text-ink-muted">{t('common.loading')}</p>
            ) : catalogue.isError ? (
                <Notice tone="error">{catalogue.error.message}</Notice>
            ) : (
                <div className="grid gap-6 lg:grid-cols-[18rem_1fr]">
                    <nav
                        className="card max-h-[70vh] overflow-y-auto p-2"
                        aria-label={t('operations.catalogue.list')}
                    >
                        <ul className="space-y-0.5">
                            {catalogue.data.map((service) => {
                                const current = service.service_name === selected;
                                return (
                                    <li key={service.service_name}>
                                        <Link
                                            to={`${PATHS.serviceCatalogue}/${encodeURIComponent(service.service_name)}`}
                                            className={`block rounded px-2 py-1.5 text-sm ${
                                                current
                                                    ? 'bg-accent/15 text-ink'
                                                    : 'text-ink-muted hover:bg-surface-hover'
                                            }`}
                                        >
                                            <span className="block truncate">
                                                {service.display_name}
                                            </span>
                                            <span className="block truncate font-mono text-[0.7rem] text-ink-faint">
                                                {service.service_name}
                                            </span>
                                            {service.enabled ? null : (
                                                <span className="mt-0.5 inline-block text-[0.7rem] text-warn">
                                                    {t('operations.catalogue.disabled')}
                                                </span>
                                            )}
                                        </Link>
                                    </li>
                                );
                            })}
                        </ul>
                    </nav>

                    <section className="card space-y-4 p-6">
                        {selected === '' ? (
                            <p className="text-sm text-ink-muted">
                                {t('operations.catalogue.none')}
                            </p>
                        ) : (
                            <>
                                <header className="flex flex-wrap items-baseline justify-between gap-2">
                                    <div>
                                        <h2 className="text-lg font-medium">
                                            {catalogue.data.find(
                                                (service) => service.service_name === selected,
                                            )?.display_name ?? selected}
                                        </h2>
                                        <p className="font-mono text-xs text-ink-faint">
                                            {selected}
                                        </p>
                                    </div>
                                    <div className="flex items-center gap-2 text-xs text-ink-faint">
                                        {t('operations.catalogue.replicas', {
                                            count:
                                                catalogue.data.find(
                                                    (service) => service.service_name === selected,
                                                )?.replicas ?? 0,
                                        })}
                                    </div>
                                </header>

                                <div className="flex gap-1 border-b border-line-subtle">
                                    {TABS.map((candidate) => (
                                        <button
                                            key={candidate}
                                            type="button"
                                            className={`-mb-px border-b-2 px-3 py-2 text-sm ${
                                                candidate === tab
                                                    ? 'border-accent text-ink'
                                                    : 'border-transparent text-ink-muted hover:text-ink'
                                            }`}
                                            onClick={() => setTab(candidate)}
                                        >
                                            {t(`operations.catalogue.tab.${candidate}`)}
                                        </button>
                                    ))}
                                </div>

                                {tab === 'details' && <ServiceDetails service={selected} />}
                                {tab === 'runtime' && <ServiceRuntime service={selected} />}
                                {tab === 'logs' && <ServiceLogs service={selected} />}
                            </>
                        )}
                    </section>
                </div>
            )}
        </div>
    );
}
