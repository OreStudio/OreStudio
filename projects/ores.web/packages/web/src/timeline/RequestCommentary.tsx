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
import { api } from '../api/client.js';
import { useTranslation } from '../i18n/Provider.js';

const APPLIED = /^Approval request ([0-9a-f]{8}(?:-[0-9a-f]{4}){3}-[0-9a-f]{12})(?:: (.*))?$/s;

/**
 * The request a change was applied for, when its commentary names one. The
 * service that applies an approved request writes the row under its own
 * account and names the request in the commentary, so the commentary is where
 * the history learns who proposed the change and who approved it.
 */
export function appliedRequestOf(
    commentary: string,
): { readonly requestId: string; readonly rest: string } | null {
    const match = APPLIED.exec(commentary);
    if (match === null) return null;
    return { requestId: match[1] ?? '', rest: match[2] ?? '' };
}

/** The people who approved a request: each person who answered a part, or the one who decided it. */
export function decidersOf(request: {
    readonly parts: readonly { readonly decidedBy: string }[];
    readonly decision: { readonly decidedBy: string } | null;
}): readonly string[] {
    const fromParts = request.parts.map((part) => part.decidedBy).filter((name) => name !== '');
    const names = fromParts.length > 0 ? fromParts : [request.decision?.decidedBy ?? ''];
    return [...new Set(names)].filter((name) => name !== '');
}

function AppliedRequest({
    requestId,
    rest,
}: {
    readonly requestId: string;
    readonly rest: string;
}): ReactNode {
    const { t } = useTranslation();
    const request = useQuery({
        queryKey: ['request', requestId],
        queryFn: () => api.request(requestId),
        // A person who may not open the request is refused once, and the row keeps its link.
        retry: false,
        // The row exists because the request was decided, so a copy read while it waited is out of date.
        refetchOnMount: 'always',
    });
    const view = request.data ?? null;
    const deciders = view === null ? [] : decidersOf(view);
    const who =
        view === null
            ? ''
            : deciders.length > 0
              ? t('refdata.proposals.historyBy', {
                    proposer: view.requestedBy,
                    decider: deciders.join(', '),
                })
              : view.autoApprovalCode !== ''
                ? t('refdata.proposals.historyByRule', { proposer: view.requestedBy })
                : t('refdata.proposals.historyProposed', { proposer: view.requestedBy });
    return (
        <p className="text-[0.8rem] text-ink-muted">
            {who !== '' && <span className="mr-2 not-italic text-ink">{who}.</span>}
            <Link to={`/requests/${requestId}`} className="mr-2 text-accent hover:underline">
                {t('refdata.proposals.openRequest')}
            </Link>
            {rest !== '' && <span className="italic">{rest}</span>}
        </p>
    );
}

/**
 * The commentary of one change. A change applied for a request names who
 * proposed it and who approved it, and leads to the request (ES-PROPOSE-05).
 * A person who may not open the request reads the link and no names.
 */
export function Commentary({ text }: { readonly text: string }): ReactNode {
    if (text === '') return null;
    const applied = appliedRequestOf(text);
    if (applied === null) {
        return <p className="text-[0.8rem] text-ink-muted italic">{text}</p>;
    }
    return <AppliedRequest requestId={applied.requestId} rest={applied.rest} />;
}
