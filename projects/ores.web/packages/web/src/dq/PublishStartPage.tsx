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
import type { ReactNode } from 'react';
import { Link } from 'react-router';
import { readBundleRoster } from '../api/dq.js';
import { useHeld } from '../access/holds.js';
import { PERMISSION } from '../access/permissions.js';
import { useTranslation } from '../i18n/Provider.js';
import { bundlePublishPath, coveragePath } from '../shell/paths.js';
import { AreaTrail } from '../shell/AreaTrail.js';
import { matchesFilter } from './filter.js';
import { LinkButton, Notice, PageHeader } from '../ui/Primitives.js';
import { useState } from 'react';

/** The levels a bundle publishes at, in the order this screen groups them. */
const LEVELS: readonly string[] = ['tenant', 'world', 'platform'];

/**
 * Where a publish starts: the bundle a person means to run.
 *
 * A publish is of a bundle, so this is the one choice the rail cannot make for a
 * person and the one it cannot guess. The bundles are grouped by the level that
 * decides where their rows land, because that is what tells two bundles of the
 * same name apart in a person's mind: a tenant bundle writes where the caller
 * works, and a world or platform bundle is the system tenant's to publish.
 *
 * It reads no members and no counts: choosing a bundle is all this page does, and
 * the rail that follows states what the run would dispatch.
 */
export function PublishStartPage(): ReactNode {
    const { t } = useTranslation();
    const roster = useQuery({ queryKey: ['dq-roster', ''], queryFn: () => readBundleRoster() });
    // Starting a run is a write of the published data, so the run is offered to
    // a caller the service would admit and to nobody else.
    const mayPublish = useHeld()(PERMISSION.dqDatasetsWrite);
    const [text, setText] = useState('');
    const trail = <AreaTrail area="dq" screen={t('dq.publish.card.title')} />;

    /*
     * A filter over what the page lists, and not over what the server holds: the
     * roster is one read of every bundle, so narrowing it costs nothing and answers
     * as fast as a person types.
     */
    const matches = (code: string, name: string): boolean => matchesFilter([code, name], text);

    return (
        <div className="space-y-4">
            <div>
                {trail}
                <PageHeader
                    title={t('dq.publish.card.title')}
                    description={t('dq.publish.card.lead')}
                />
            </div>

            <input
                type="search"
                value={text}
                aria-label={t('dq.publish.filterBundles')}
                placeholder={t('dq.publish.filterBundles')}
                onChange={(event) => setText(event.target.value)}
                className="w-full rounded-md border border-line bg-surface-raised px-3 py-1.5 text-sm"
            />

            {roster.isError ? (
                <Notice tone="error">{roster.error.message}</Notice>
            ) : roster.data === undefined ? (
                <p className="text-sm text-ink-muted">{t('common.loading')}</p>
            ) : roster.data.length === 0 ? (
                <Notice tone="info">{t('dq.coverage.noBundles')}</Notice>
            ) : roster.data.filter((one) => matches(one.code, one.name)).length === 0 ? (
                <Notice tone="info">{t('dq.publish.noBundleMatch')}</Notice>
            ) : (
                LEVELS.map((level) => {
                    const bundles = (roster.data ?? []).filter(
                        (one) => one.level === level && matches(one.code, one.name),
                    );
                    if (bundles.length === 0) {
                        return null;
                    }
                    return (
                        <section
                            key={level}
                            className="overflow-hidden rounded-md border border-line"
                        >
                            <header className="border-b border-line-soft px-4 py-3">
                                <h2 className="text-sm font-medium">
                                    {t(`dq.publish.start.level.${level}`)}
                                </h2>
                                <p className="mt-1 text-xs text-ink-faint">
                                    {t(`dq.coverage.levelNote.${level}`)}
                                </p>
                            </header>
                            <ul>
                                {bundles.map((bundle) => (
                                    <li
                                        key={bundle.code}
                                        className="flex items-center gap-3 border-b border-line-subtle px-4 py-2 last:border-b-0"
                                    >
                                        <span className="min-w-0 flex-1">
                                            {/*
                                             * The code is a link, so the bundle opens
                                             * in a tab of its own and a person can read
                                             * what it carries beside the run they are
                                             * about to start.
                                             */}
                                            <Link
                                                className="block font-mono text-xs text-accent hover:text-accent-bright"
                                                to={`${coveragePath()}?bundle=${encodeURIComponent(bundle.code)}`}
                                                title={t('dq.publish.start.details')}
                                            >
                                                {bundle.code}
                                            </Link>
                                            <span className="block text-xs text-ink-faint">
                                                {bundle.name} ·{' '}
                                                {t('dq.publish.start.members', {
                                                    count: String(bundle.dataset_count),
                                                })}
                                            </span>
                                        </span>
                                        {bundle.caller_may_publish && mayPublish ? (
                                            <LinkButton
                                                size="sm"
                                                to={bundlePublishPath(bundle.code)}
                                            >
                                                {t('dq.publish.start.choose')}
                                            </LinkButton>
                                        ) : bundle.caller_may_publish ? null : (
                                            /*
                                             * The level admits the system tenant alone, so
                                             * there is no run to offer here. Saying so now is
                                             * the point: the publish would refuse it after the
                                             * person had read the whole run.
                                             */
                                            <span className="max-w-[22rem] text-right text-xs text-ink-faint">
                                                {t('dq.publish.start.notPublishable')}
                                            </span>
                                        )}
                                    </li>
                                ))}
                            </ul>
                        </section>
                    );
                })
            )}

            <Notice tone="info">{t('dq.publish.start.gap')}</Notice>
        </div>
    );
}
