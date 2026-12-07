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
import { useEffect, useState, type ReactNode } from 'react';
import { useSearchParams } from 'react-router';
import { oauthConsent, type ConsentRequest } from '../api/oauthConsent.js';
import { useTranslation } from '../i18n/Provider.js';
import { Button, Field, Input, Notice } from '../ui/Primitives.js';

export const CONSENT_PATH = '/consent';

export function consentRequestKey(id: string): readonly unknown[] {
    return ['oauth-consent-request', id];
}

/** The refusals the authorization endpoint states on this page. */
const REFUSALS = ['unknown-client', 'redirect-not-stated', 'invalid-request'] as const;

/**
 * Why the authorization endpoint sent the browser here with no request to
 * decide. Nobody needs a session to read it.
 */
export function ConsentRefused({ code }: { readonly code: string }): ReactNode {
    const { t } = useTranslation();
    const known = REFUSALS.find((refusal) => refusal === code) ?? 'invalid-request';
    return (
        <section className="card space-y-4 p-6">
            <h1 className="text-lg font-medium">{t('consent.refusedTitle')}</h1>
            <Notice tone="error">{t(`consent.refused.${known}`)}</Notice>
        </section>
    );
}

/**
 * A client asks to act for the person who is signed in. The page states who
 * asks and where the code goes, and the person approves under a role or
 * refuses. Either answer leaves the application for the client.
 */
export function ConsentPage({
    leave = (address: string) => window.location.assign(address),
}: {
    /** Sends the browser to the client. A test replaces it. */
    readonly leave?: (address: string) => void;
}): ReactNode {
    const { t } = useTranslation();
    const [params] = useSearchParams();
    const id = params.get('request') ?? '';
    const [role, setRole] = useState('AgentReader');
    const [validDays, setValidDays] = useState(30);
    const [busy, setBusy] = useState(false);
    const [failure, setFailure] = useState('');

    useEffect(() => {
        oauthConsent.forget();
    }, []);

    const asked = useQuery<ConsentRequest>({
        queryKey: consentRequestKey(id),
        queryFn: () => oauthConsent.read(id),
        enabled: id !== '',
        retry: false,
    });

    const decide = async (approve: boolean): Promise<void> => {
        setBusy(true);
        setFailure('');
        try {
            leave(
                await oauthConsent.decide(
                    id,
                    approve ? { approve: true, role: role.trim(), validDays } : { approve: false },
                ),
            );
        } catch (error) {
            setFailure(error instanceof Error ? error.message : t('consent.decideFailed'));
            setBusy(false);
        }
    };

    if (id === '' || asked.isError) {
        return (
            <section className="card space-y-4 p-6">
                <h1 className="text-lg font-medium">{t('consent.title')}</h1>
                <Notice tone="error">{t('consent.gone')}</Notice>
            </section>
        );
    }
    if (asked.data === undefined) {
        return (
            <section className="card space-y-4 p-6">
                <h1 className="text-lg font-medium">{t('consent.title')}</h1>
                <p className="text-sm text-ink-muted">{t('consent.reading')}</p>
            </section>
        );
    }

    const client = asked.data;
    return (
        <section className="card max-w-2xl space-y-4 p-6">
            <h1 className="text-lg font-medium">{t('consent.title')}</h1>
            <p>{t('consent.asks', { client: client.clientName })}</p>
            <dl className="grid gap-x-4 gap-y-1 text-sm sm:grid-cols-[auto_1fr]">
                <dt className="text-ink-muted">{t('consent.clientPage')}</dt>
                <dd className="break-all">{client.clientUri || t('consent.notStated')}</dd>
                <dt className="text-ink-muted">{t('consent.clientDocument')}</dt>
                <dd className="break-all">{client.clientId}</dd>
                <dt className="text-ink-muted">{t('consent.codeGoesTo')}</dt>
                <dd className="break-all font-medium">{client.redirectHost}</dd>
                <dt className="text-ink-muted">{t('consent.agentName')}</dt>
                <dd>{client.agentName}</dd>
            </dl>
            <Notice tone="warn">{t('consent.warning')}</Notice>
            {failure !== '' && <Notice tone="error">{failure}</Notice>}
            <form
                className="grid gap-3 sm:grid-cols-2 sm:items-end"
                onSubmit={(event) => {
                    event.preventDefault();
                    void decide(true);
                }}
            >
                <Field label={t('agents.role')}>
                    <Input
                        value={role}
                        required
                        onChange={(event) => setRole(event.target.value)}
                    />
                </Field>
                <Field label={t('agents.days')}>
                    <Input
                        type="number"
                        min={1}
                        max={90}
                        value={validDays}
                        onChange={(event) => setValidDays(Number(event.target.value))}
                    />
                </Field>
                <Button type="submit" disabled={busy || role.trim() === ''}>
                    {t('consent.approve')}
                </Button>
                <Button type="button" disabled={busy} onClick={() => void decide(false)}>
                    {t('consent.refuse')}
                </Button>
            </form>
        </section>
    );
}
