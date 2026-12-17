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

import type { ReactNode } from 'react';
import type { InboxRequestView } from '@ores/wire-protocol/browser';
import { useTranslation } from '../i18n/Provider.js';
import { Detail, Notice, Tag } from '../ui/Primitives.js';

/**
 * What only a party fixing request shows: the fixing a decider authorises, or
 * the fixing a withdrawal asks to take out of force.
 *
 * A request is a header, and the fixing is the market data component's detail
 * row. The block states the party, the fixing, the day and the party's value,
 * and beside them the two facts a decider weighs the value against: the
 * platform's value of the day, and what the day reads for the party now. One
 * sentence then says what an approval does, because a statement puts a value
 * into force and a withdrawal takes one out, and the two must not read alike.
 *
 * A request whose subject this reader may not read says so, rather than
 * drawing an empty block that reads like a request about nothing.
 */
export function PartyFixingExtras({ request }: { readonly request: InboxRequestView }): ReactNode {
    const { t } = useTranslation();
    const subject = request.fixingSubject ?? null;
    if (subject === null) {
        return (
            <Notice tone="info">
                {request.fixingSubjectState === 'refused'
                    ? t('inbox.partyFixing.noSubjectRefused')
                    : t('inbox.partyFixing.noSubjectMissing')}
            </Notice>
        );
    }
    const withdrawal = request.kindCode === 'marketdata.party_fixing_withdrawal';
    const reads =
        subject.reads_value === null || subject.reads_source === null
            ? t('inbox.partyFixing.readsNothing')
            : t(`inbox.partyFixing.reads.${subject.reads_source}`, { value: subject.reads_value });
    return (
        <section className="space-y-3 rounded-md border border-line bg-surface-raised p-4">
            <div className="flex flex-wrap items-center gap-2">
                <h2 className="text-sm font-semibold">
                    {withdrawal
                        ? t('inbox.partyFixing.withdrawalSubject')
                        : t('inbox.partyFixing.subject')}
                </h2>
                <Tag tone="accent" small>
                    <span className="font-mono">{request.kindCode}</span>
                </Tag>
                <Tag tone="muted" small>
                    {subject.asset_class.toUpperCase()}
                </Tag>
            </div>
            <dl className="grid gap-3 sm:grid-cols-2 lg:grid-cols-4">
                <Detail label={t('inbox.partyFixing.party')} value={subject.party} />
                <Detail label={t('inbox.partyFixing.day')} value={subject.fixing_date} mono />
                <Detail label={t('inbox.partyFixing.value')} value={subject.value} mono />
                <Detail
                    label={t('inbox.partyFixing.platformValue')}
                    value={subject.platform_value ?? t('inbox.partyFixing.noPlatformDay')}
                    mono={subject.platform_value !== null}
                />
                <Detail label={t('inbox.partyFixing.reads.label')} value={reads} />
                <Detail label={t('inbox.partyFixing.statedBy')} value={subject.stated_by} />
                <Detail label={t('inbox.partyFixing.reason')} value={subject.reason_code} mono />
                {withdrawal && (
                    <Detail
                        label={t('inbox.partyFixing.withdrawalReason')}
                        value={subject.withdrawal_reason_code ?? ''}
                        mono
                    />
                )}
            </dl>
            <dl className="grid gap-3">
                <Detail label={t('inbox.partyFixing.fixing')} value={subject.oresmd_uri} mono />
                <Detail label={t('inbox.partyFixing.explanation')} value={subject.explanation} />
                {withdrawal && (
                    <Detail
                        label={t('inbox.partyFixing.withdrawalExplanation')}
                        value={subject.withdrawal_explanation ?? ''}
                    />
                )}
            </dl>
            <p className="text-sm text-ink-muted">
                {withdrawal
                    ? t('inbox.partyFixing.withdrawalEffect')
                    : t('inbox.partyFixing.effect', { party: subject.party })}
            </p>
        </section>
    );
}
