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

import { useQuery } from '@tanstack/react-query';
import { useState, type ReactNode } from 'react';
import { Link, useNavigate, useSearchParams } from 'react-router';
import { browseSecrets, type VaultFolder, type VaultSecret } from '../api/vault.js';
import { PERMISSION } from '../access/permissions.js';
import { useHeld } from '../access/holds.js';
import { useTranslation } from '../i18n/Provider.js';
import { AreaTrail, type TrailStep } from '../shell/AreaTrail.js';
import { DEFAULT_PAGE_SIZE, Pager } from '../ui/Pager.js';
import { Button, LinkButton, Notice, PageHeader, Tag } from '../ui/Primitives.js';
import { RefreshQueries } from '../ui/RefreshButton.js';
import { formatDateTime } from '../ui/Time.js';
import { PATHS, secretPath, secretsPath } from '../shell/paths.js';
import { LabelChips } from './Labels.js';
import { WriteSecretDialog } from './WriteSecretDialog.js';

/**
 * The folder the address states, as the vault names it: the root is no path, and
 * every other folder ends in a slash.
 */
function folderOf(query: URLSearchParams): string {
    const path = query.get('path') ?? '';
    if (path === '' || path.endsWith('/')) {
        return path;
    }
    return `${path}/`;
}

/** The segments of a folder, in order: 'vendor/bloomberg/' is vendor, bloomberg. */
function segmentsOf(folder: string): readonly string[] {
    const trimmed = folder.replace(/\/$/, '');
    return trimmed === '' ? [] : trimmed.split('/');
}

/** The folder one segment up, or the root when there is no segment left. */
function parentOf(folder: string): string {
    const parts = segmentsOf(folder);
    return parts.length <= 1 ? '' : `${parts.slice(0, -1).join('/')}/`;
}

/** The trail down to a folder, with every level a link back to itself. */
function trailTo(folder: string, secrets: string): readonly TrailStep[] {
    const parts = segmentsOf(folder);
    const steps: TrailStep[] = [{ label: secrets, to: PATHS.secrets }];
    for (let at = 0; at < parts.length - 1; ++at) {
        steps.push({
            label: parts[at] as string,
            to: secretsPath(`${parts.slice(0, at + 1).join('/')}/`),
        });
    }
    return steps;
}

/**
 * The values this installation keeps, one level of the namespace at a time.
 *
 * A secret's name is a path, so this screen walks a namespace rather than
 * reading a page from anywhere: the address says the folder, the folders below
 * it are rows above the secrets at it, and the trail states every level so a
 * person steps back by one. The vault answers one level, so a folder is the only
 * way down and the trail is the only way up.
 *
 * The list is what the vault holds and not a value: a secret's value leaves the
 * vault only by an ask it records, and that ask has a screen of its own. Every
 * row opens the secret's record, which is where the owner, the protecting key
 * and the ask live. Add is drawn for a person who holds the write, and lands at
 * the folder they are in, rather than not drawn disabled for one who does not:
 * an action somebody cannot take is not an action of theirs.
 */
export function SecretsPage(): ReactNode {
    const { t, language, plural } = useTranslation();
    const navigate = useNavigate();
    const [query] = useSearchParams();
    const holds = useHeld();
    const [offset, setOffset] = useState(0);
    const [writing, setWriting] = useState(false);

    const folder = folderOf(query);

    // A folder is walked from its first page: an offset carried across a move
    // asks for the hundredth secret of a folder the person has just entered.
    const [shown, setShown] = useState(folder);
    if (shown !== folder) {
        setShown(folder);
        setOffset(0);
    }

    const level = useQuery({
        queryKey: ['vault-secrets', folder, offset],
        queryFn: () => browseSecrets(folder, offset, DEFAULT_PAGE_SIZE),
    });

    const parts = segmentsOf(folder);
    const trail =
        parts.length === 0 ? (
            <AreaTrail area="operations" screen={t('vault.secrets.title')} />
        ) : (
            <AreaTrail
                area="operations"
                steps={trailTo(folder, t('vault.secrets.title'))}
                screen={parts[parts.length - 1] as string}
            />
        );
    const actions = (
        <div className="flex items-center gap-2">
            <LinkButton to={PATHS.secretsConsumers} size="sm">
                {t('vault.consumers.title')}
            </LinkButton>
            {holds(PERMISSION.vaultSecretsWrite) && (
                <Button icon="add" variant="primary" onClick={() => setWriting(true)}>
                    {t('vault.secrets.add')}
                </Button>
            )}
            <RefreshQueries keys={[['vault-secrets']]} />
        </div>
    );

    if (level.isError) {
        return (
            <div className="space-y-4">
                {trail}
                <PageHeader
                    title={t('vault.secrets.title')}
                    description={t('vault.secrets.lead')}
                />
                <Notice tone="error">{level.error.message}</Notice>
            </div>
        );
    }

    const folders: readonly VaultFolder[] = level.data?.folders ?? [];
    const rows: readonly VaultSecret[] = level.data?.secrets ?? [];
    const total = level.data?.total ?? 0;
    const empty = folders.length === 0 && rows.length === 0;
    const parent = parentOf(folder);

    return (
        <div className="space-y-4">
            <div>
                {trail}
                <PageHeader
                    title={t('vault.secrets.title')}
                    description={
                        folder === ''
                            ? t('vault.secrets.lead')
                            : t('vault.secrets.leadFolder', { path: folder })
                    }
                    actions={actions}
                />
            </div>

            <Notice tone="info">{t('vault.secrets.sealed')}</Notice>

            {level.isPending ? (
                <p className="text-sm text-ink-muted">{t('common.loading')}</p>
            ) : empty ? (
                <Notice tone="info">
                    {folder === '' ? t('vault.secrets.none') : t('vault.secrets.folderNone')}
                </Notice>
            ) : (
                <section className="overflow-hidden rounded-md border border-line">
                    <table className="w-full text-left text-sm">
                        <thead>
                            <tr className="border-b border-line text-xs text-ink-muted">
                                <th className="px-4 py-2 font-medium">{t('vault.secrets.name')}</th>
                                <th className="px-4 py-2 font-medium">
                                    {t('vault.secrets.owner')}
                                </th>
                                <th className="px-4 py-2 font-medium">
                                    {t('vault.secrets.description')}
                                </th>
                                <th className="px-4 py-2 font-medium">
                                    {t('vault.secrets.labels')}
                                </th>
                                <th className="px-4 py-2 text-right font-medium">
                                    {t('vault.secrets.keyVersion')}
                                </th>
                                <th className="px-4 py-2 font-medium">
                                    {t('vault.secrets.written')}
                                </th>
                            </tr>
                        </thead>
                        <tbody>
                            {folder !== '' && (
                                <tr
                                    tabIndex={0}
                                    onClick={() => navigate(secretsPath(parent))}
                                    onKeyDown={(event) => {
                                        if (event.key === 'Enter' || event.key === ' ') {
                                            navigate(secretsPath(parent));
                                        }
                                    }}
                                    className="cursor-pointer border-b border-line-subtle bg-surface-hover/40 hover:bg-surface-hover"
                                >
                                    <td className="px-4 py-2" colSpan={6}>
                                        <Link
                                            to={secretsPath(parent)}
                                            className="font-mono text-xs underline decoration-line-strong underline-offset-2 hover:decoration-accent"
                                            onClick={(event) => event.stopPropagation()}
                                        >
                                            ..
                                        </Link>
                                        <span className="ml-3 text-xs text-ink-dim">
                                            {parent === ''
                                                ? t('vault.secrets.root')
                                                : t('vault.secrets.upOne', { path: parent })}
                                        </span>
                                    </td>
                                </tr>
                            )}
                            {folders.map((child: VaultFolder) => (
                                <tr
                                    key={child.path}
                                    tabIndex={0}
                                    onClick={() => navigate(secretsPath(child.path))}
                                    onKeyDown={(event) => {
                                        if (event.key === 'Enter' || event.key === ' ') {
                                            navigate(secretsPath(child.path));
                                        }
                                    }}
                                    className="cursor-pointer border-b border-line-subtle hover:bg-surface-hover"
                                >
                                    <td className="px-4 py-2">
                                        <Link
                                            to={secretsPath(child.path)}
                                            className="font-mono text-xs underline decoration-line-strong underline-offset-2 hover:decoration-accent"
                                            onClick={(event) => event.stopPropagation()}
                                        >
                                            {child.path.slice(folder.length)}
                                        </Link>
                                    </td>
                                    <td className="px-4 py-2" />
                                    <td className="px-4 py-2" />
                                    <td className="px-4 py-2">
                                        <Tag tone="muted">
                                            {plural('vault.secrets.folderCount', child.secrets)}
                                        </Tag>
                                    </td>
                                    <td className="px-4 py-2 text-right">
                                        <Tag tone="neutral">{t('vault.secrets.folder')}</Tag>
                                    </td>
                                    <td className="px-4 py-2" />
                                </tr>
                            ))}
                            {rows.map((row: VaultSecret) => (
                                <tr
                                    key={row.id}
                                    tabIndex={0}
                                    onClick={() => navigate(secretPath(row.name))}
                                    onKeyDown={(event) => {
                                        if (event.key === 'Enter' || event.key === ' ') {
                                            navigate(secretPath(row.name));
                                        }
                                    }}
                                    className="cursor-pointer border-b border-line-subtle last:border-b-0 hover:bg-surface-hover"
                                >
                                    <td className="px-4 py-2">
                                        <Link
                                            to={secretPath(row.name)}
                                            className="font-mono text-xs underline decoration-line-strong underline-offset-2 hover:decoration-accent"
                                            onClick={(event) => event.stopPropagation()}
                                        >
                                            {row.name.slice(folder.length)}
                                        </Link>
                                    </td>
                                    <td className="px-4 py-2">
                                        <span className="font-mono text-xs">{row.owner}</span>
                                    </td>
                                    <td className="px-4 py-2 text-xs text-ink-dim">
                                        {row.description}
                                    </td>
                                    <td className="px-4 py-2">
                                        <LabelChips labels={row.labels} />
                                    </td>
                                    <td className="px-4 py-2 text-right">
                                        <Tag tone="muted">{`key ${row.key_version}`}</Tag>
                                    </td>
                                    <td className="px-4 py-2 text-xs text-ink-dim">
                                        {formatDateTime(row.written_at, language)}
                                    </td>
                                </tr>
                            ))}
                        </tbody>
                    </table>
                    {rows.length > 0 && (
                        <Pager
                            offset={offset}
                            shown={rows.length}
                            total={total}
                            pageSize={DEFAULT_PAGE_SIZE}
                            showing={plural('vault.secrets.showing', total, {
                                first: String(offset + 1),
                                last: String(offset + rows.length),
                                total: String(total),
                            })}
                            onMove={setOffset}
                        />
                    )}
                </section>
            )}

            {writing && (
                <WriteSecretDialog
                    folder={folder}
                    onClose={() => setWriting(false)}
                    onWritten={(name) => {
                        setWriting(false);
                        navigate(secretPath(name));
                    }}
                />
            )}
        </div>
    );
}
