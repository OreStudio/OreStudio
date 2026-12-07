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
import { useTranslation } from '../i18n/Provider.js';
import { signUps } from '../api/signUps.js';
import { Button, Notice } from '../ui/Primitives.js';
import { formatDateTime, relativeTime } from '../ui/Time.js';

/**
 * The screen of a person whose account waits for a decision.
 *
 * The person is authenticated and unauthorised. Their identity was accepted, so
 * they are not a stranger the screen has to be vague with: it can say exactly
 * what stands and what happens next, and it says four things, because a screen
 * that states fewer leaves them guessing. What is happening, since when, until
 * when, and what they can do about it.
 *
 * The read behind it asks no permission. That is the point of the design rather
 * than a shortcut: an account with no role holds no permission, so the one read
 * it may make is the one about itself.
 */
export interface AwaitingAuthorisationProps {
    /** The tenant whose decision the person waits for, as the session names it. */
    readonly tenantName: string;
    /** Ends the session, which is how a person who has been decided starts again. */
    readonly onSignOut: () => void;
}

export function AwaitingAuthorisation({
    tenantName,
    onSignOut,
}: AwaitingAuthorisationProps): ReactNode {
    const { t, language } = useTranslation();

    /*
     * The facts are the person's own, and a read that fails states that on the
     * screen rather than leaving two dates blank: a person waiting for an
     * answer they cannot see is worse off than one told the answer could not be
     * read.
     */
    const signUp = useQuery({
        queryKey: ['my-sign-up'],
        queryFn: signUps.mine,
        meta: { quiet: true },
    });

    const now = new Date();
    const facts = signUp.data;
    const decided = facts !== undefined && facts.accountStatus !== 'pending';

    /*
     * The decision can land while the person sits on this screen. The wait is
     * over, and the session they hold is still the narrow one, so they are told
     * to sign in again rather than left to discover it when the token runs out.
     */
    if (decided) {
        return (
            <>
                <h1 className="text-lg font-semibold text-ink">
                    {t('access.awaiting.decidedTitle')}
                </h1>
                <p className="mt-2 text-sm text-ink-muted">{t('access.awaiting.decidedLead')}</p>
                <div className="mt-6">
                    <Button variant="primary" onClick={onSignOut}>
                        {t('access.awaiting.signInAgain')}
                    </Button>
                </div>
            </>
        );
    }

    return (
        <>
            <h1 className="text-lg font-semibold text-ink">{t('access.awaiting.title')}</h1>
            <p className="mt-2 text-sm text-ink-muted">
                {t('access.awaiting.lead', { tenant: tenantName })}
            </p>

            {signUp.isError && (
                <div className="mt-5">
                    <Notice tone="error">{t('access.awaiting.unreadable')}</Notice>
                </div>
            )}

            {facts !== undefined && (
                <dl className="mt-6 grid gap-x-6 gap-y-3 text-sm sm:grid-cols-[12rem_1fr]">
                    <dt className="text-ink-faint">{t('access.awaiting.since')}</dt>
                    <dd>
                        <time dateTime={facts.requestedAt}>
                            {formatDateTime(facts.requestedAt, language)}
                        </time>
                        <span className="text-ink-faint">
                            {' '}
                            ({relativeTime(new Date(facts.requestedAt), now, language)})
                        </span>
                    </dd>
                    <dt className="text-ink-faint">{t('access.awaiting.until')}</dt>
                    <dd>
                        {facts.expiresAt === '' ? (
                            t('access.awaiting.untilNever')
                        ) : (
                            <>
                                <time dateTime={facts.expiresAt}>
                                    {formatDateTime(facts.expiresAt, language)}
                                </time>
                                <span className="text-ink-faint">
                                    {' '}
                                    ({relativeTime(new Date(facts.expiresAt), now, language)})
                                </span>
                            </>
                        )}
                    </dd>
                </dl>
            )}

            <p className="mt-6 text-sm text-ink-muted">{t('access.awaiting.next')}</p>
            <p className="mt-2 text-sm text-ink-muted">{t('access.awaiting.lapse')}</p>

            <div className="mt-6">
                <Button variant="secondary" onClick={onSignOut}>
                    {t('nav.signOut')}
                </Button>
            </div>
        </>
    );
}
