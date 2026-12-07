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

import { useQuery } from '@tanstack/react-query';
import type { ReactNode } from 'react';
import { Link } from 'react-router';
import type { InboxRequestView } from '@ores/wire-protocol/browser';
import { useTranslation } from '../i18n/Provider.js';
import { signUps } from '../api/signUps.js';
import { personPath } from '../shell/paths.js';
import { Detail } from '../ui/Primitives.js';

/**
 * What only a sign-up request shows: who it is about, and the way to decide them.
 *
 * The inbox raises this request and cannot say which account it is for, because
 * that pair is IAM's own detail row. So the request asks IAM, and then reads the
 * waiting account that row names: the link is only drawn when both answer, which
 * keeps a decided request from offering a page that no longer waits.
 *
 * The decision is not taken here. It is taken on the person's page, which is the
 * only writer, because the parties the decision supplies are not the requester's
 * to propose.
 */
export function AccountSignUpExtras({
    request,
}: {
    readonly request: InboxRequestView;
}): ReactNode {
    const { t } = useTranslation();
    const subject = useQuery({
        queryKey: ['sign-up-request', request.id],
        queryFn: () => signUps.requestAccount(request.id),
        meta: { quiet: true },
    });
    /*
     * The provider and the address are the person's evidence, and the read that
     * joins an account to its link is the one that does not answer yet. The link
     * is drawn from the pair IAM states, so a decider can always reach the page
     * that decides, and the evidence is drawn only when the roster read does.
     */
    const evidence = useQuery({
        queryKey: ['waiting-account', subject.data?.accountId ?? 'none'],
        queryFn: () => signUps.waitingFor(subject.data?.accountId ?? ''),
        enabled: subject.data !== undefined,
        meta: { quiet: true },
    });
    const person = subject.data;
    if (person === undefined) return null;
    const waiting = evidence.data;

    return (
        <section className="space-y-3 rounded-md border border-line bg-surface-raised p-4">
            <div>
                <h2 className="text-sm font-semibold">{t('inbox.signUp.title')}</h2>
                <p className="mt-1 text-sm text-ink-muted">{t('inbox.signUp.lead')}</p>
            </div>
            {waiting !== undefined && (
                <dl className="grid grid-cols-1 gap-3 sm:grid-cols-2">
                    <Detail
                        label={t('access.person.waiting.provider')}
                        value={waiting.provider_display_name}
                    />
                    <Detail label={t('access.person.waiting.address')} value={waiting.email} />
                </dl>
            )}
            <Link
                to={personPath(person.username)}
                className="inline-block font-medium text-accent-bright hover:underline"
            >
                {t('inbox.signUp.open', { username: person.username })}
            </Link>
        </section>
    );
}
