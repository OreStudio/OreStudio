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

import { useEffect, useState, type FormEvent, type ReactNode } from 'react';
import { Link, useSearchParams } from 'react-router';
import { useQuery } from '@tanstack/react-query';
import { useTranslation } from '../i18n/Provider.js';
import { Button, Field, Input, Notice } from '../ui/Primitives.js';
import { api } from '../api/client.js';
import { ApiFailure } from '../api/transport.js';
import { ServerSwitch } from '../shell/ServerSwitch.js';
import { PartyChoice, type PartyOption } from '../ui/PartyChoice.js';
import { PasswordInput } from '../ui/PasswordField.js';
import { JourneySplash } from '../journeys/parts.js';
import type { SignInOutcome } from '../session/SessionProvider.js';
import type { PartySummary } from '@ores/wire-protocol/browser';

/** The providers the deployment offers, under the one key the screen reads them by. */
export const SIGN_IN_PROVIDERS_QUERY_KEY = ['sign-in-providers'] as const;

/**
 * The refusal the server states for an account that registered and waits.
 *
 * A provider's door answers on another origin, so the outcome arrives in the
 * address rather than in a state a reload keeps. The code is the server's; the
 * words for it are this screen's, in all three catalogues.
 */
export const ACCOUNT_PENDING = 'account_pending';

/**
 * Signing in.
 *
 * The screen the Entry story finishes. What it does here is the path that
 * exists: an identity, a password, and the choice of party when the account
 * works in more than one, and the providers the deployment enables beside the
 * password. Self registration, the recovery paths and the words for each
 * refusal belong to that story.
 *
 * The server refuses a sign-in in bootstrap mode, and this page is not reached
 * then: the gate renders the setup page instead. Both are deliberate, and the
 * server's refusal is what makes the rule hold for a caller that ignores this
 * one.
 *
 * The banner stands above the work and the work stays below it, because the
 * party picker replaces the form rather than following it: a screen that drew
 * the banner inside one branch would lose it the moment the branch changed.
 */
export interface SignInPageProps {
    readonly onSignIn: (credentials: {
        readonly username: string;
        readonly password: string;
    }) => Promise<SignInOutcome>;
    readonly onChooseParty: (partyId: string, parties: readonly PartySummary[]) => Promise<void>;
    /** Whether the person is here because their session ended while they used it. */
    readonly sessionEnded?: boolean;
}

/**
 * What a refused choice of party means for the screen.
 *
 * A session that has ended cannot be chosen into, so the sign-in begins again
 * and says why. Any other refusal is said as it came, and the choice stays open.
 */
export function partyChoiceRefused(
    error: unknown,
    timedOut: string,
): { readonly beginAgain: boolean; readonly message: string } {
    if (error instanceof ApiFailure && error.code === 'session-expired') {
        return { beginAgain: true, message: timedOut };
    }
    return {
        beginAgain: false,
        message: error instanceof Error ? error.message : String(error),
    };
}

/**
 * The mark a provider's door carries, or nothing when this build has none.
 *
 * A mark is recognised before the word is read, which is why a door carries its
 * provider's. Only Google's is drawn here: the others a deployment can enable
 * have no mark of their own, and a door without one still reads.
 */
function ProviderMark({ code }: { readonly code: string }) {
    if (code !== 'google') return null;
    return (
        <svg aria-hidden="true" viewBox="0 0 18 18" className="h-4 w-4">
            <path
                fill="#4285F4"
                d="M17.64 9.2c0-.64-.06-1.25-.16-1.84H9v3.48h4.84a4.14 4.14 0 0 1-1.8 2.72v2.26h2.92c1.7-1.57 2.68-3.88 2.68-6.62Z"
            />
            <path
                fill="#34A853"
                d="M9 18c2.43 0 4.47-.8 5.96-2.18l-2.92-2.26c-.8.54-1.83.86-3.04.86-2.34 0-4.32-1.58-5.03-3.7H.96v2.33A9 9 0 0 0 9 18Z"
            />
            <path
                fill="#FBBC05"
                d="M3.97 10.72a5.4 5.4 0 0 1 0-3.44V4.95H.96a9 9 0 0 0 0 8.1l3.01-2.33Z"
            />
            <path
                fill="#EA4335"
                d="M9 3.58c1.32 0 2.5.45 3.44 1.35l2.58-2.58A9 9 0 0 0 .96 4.95l3.01 2.33C4.68 5.16 6.66 3.58 9 3.58Z"
            />
        </svg>
    );
}

export function SignInPage({
    onSignIn,
    onChooseParty,
    sessionEnded = false,
}: SignInPageProps): ReactNode {
    const { t } = useTranslation();
    const [username, setUsername] = useState('');
    const [password, setPassword] = useState('');
    const [parties, setParties] = useState<readonly PartySummary[] | undefined>(undefined);
    const [lifetimeSeconds, setLifetimeSeconds] = useState(0);
    const [failure, setFailure] = useState<string | undefined>(undefined);
    const [busy, setBusy] = useState(false);

    /*
     * What the provider's door said when it sent the person back. Nothing is
     * signed in by a registration, so the account that waits is a state this
     * screen has to state, not an error it can leave to the form.
     */
    const [query] = useSearchParams();
    const arrival = query.get('auth') ?? '';
    const waiting = arrival === ACCOUNT_PENDING;

    /*
     * The deployment states which providers it enables, and the screen offers
     * them beside the password. A read that fails leaves nothing to offer, so
     * the section stays away rather than the form leaving with it.
     */
    const providers = useQuery({
        queryKey: SIGN_IN_PROVIDERS_QUERY_KEY,
        queryFn: api.signInProviders,
        // A deployment that cannot say who it offers still signs people in with
        // a password, so its refusal is the section's to keep quiet about.
        meta: { quiet: true },
    });
    const offered = providers.data ?? [];

    const submit = async (event: FormEvent): Promise<void> => {
        event.preventDefault();
        setFailure(undefined);
        setBusy(true);
        try {
            const outcome = await onSignIn({ username, password });
            if (outcome.outcome === 'party-required') {
                setParties(outcome.parties);
                setLifetimeSeconds(outcome.lifetimeSeconds);
            }
        } catch (error) {
            setFailure(error instanceof Error ? error.message : String(error));
        } finally {
            setBusy(false);
        }
    };

    /*
     * The server states how long the choice lasts. When that has passed, the
     * choice can only be refused, so the form comes back and says why without
     * waiting for a click to find out.
     */
    useEffect(() => {
        if (parties === undefined || lifetimeSeconds <= 0) {
            return undefined;
        }
        const timer = setTimeout(() => {
            setParties(undefined);
            setPassword('');
            setFailure(t('signIn.partyTimedOut'));
        }, lifetimeSeconds * 1000);
        return () => {
            clearTimeout(timer);
        };
    }, [parties, lifetimeSeconds, t]);

    /*
     * The token that lets a person choose a party lasts a few minutes. A person
     * who leaves the picker open past that finds the choice refused, and nothing
     * on the screen can make it work: the sign-in has to begin again. So the
     * screen says so and returns to the form, and keeps the password out of it.
     */
    const choose = async (party: PartyOption): Promise<void> => {
        setFailure(undefined);
        try {
            await onChooseParty(party.id, parties ?? []);
        } catch (error) {
            const refused = partyChoiceRefused(error, t('signIn.partyTimedOut'));
            if (refused.beginAgain) {
                setParties(undefined);
                setPassword('');
            }
            setFailure(refused.message);
        }
    };

    const picker = (
        <>
            <h1 className="text-lg font-semibold text-ink">{t('signIn.chooseParty')}</h1>
            <p className="mt-2 text-sm text-ink-muted">{t('signIn.choosePartyHint')}</p>
            {failure !== undefined && (
                <div className="mt-4">
                    <Notice tone="error">{failure}</Notice>
                </div>
            )}
            <PartyChoice
                parties={parties ?? []}
                onChoose={(party) => {
                    void choose(party);
                }}
            />
        </>
    );

    const form = (
        <form onSubmit={(event) => void submit(event)}>
            <h1 className="text-lg font-semibold text-ink">{t('signIn.title')}</h1>
            {sessionEnded && failure === undefined && (
                <div className="mt-4">
                    <Notice tone="warn">{t('signIn.sessionEnded')}</Notice>
                </div>
            )}
            {failure !== undefined && (
                <div className="mt-4">
                    <Notice tone="error">{failure}</Notice>
                </div>
            )}
            <div className="mt-4 space-y-4">
                <Field label={t('signIn.username')}>
                    <Input
                        value={username}
                        autoComplete="username"
                        onChange={(event) => setUsername(event.target.value)}
                    />
                </Field>
                <Field label={t('signIn.password')}>
                    <PasswordInput
                        autoComplete="current-password"
                        value={password}
                        onChange={(event) => setPassword(event.target.value)}
                    />
                </Field>
            </div>
            <div className="mt-6 flex items-center justify-between gap-3">
                <p className="text-sm text-ink-muted">
                    {t('signIn.noAccount')}{' '}
                    <Link to="/signup" className="font-medium text-accent-bright hover:underline">
                        {t('signIn.createOne')}
                    </Link>
                </p>
                <Button
                    type="submit"
                    variant="primary"
                    pending={busy}
                    pendingLabel={t('signIn.submitting')}
                >
                    {t('signIn.submit')}
                </Button>
            </div>
        </form>
    );

    /*
     * A read that fails is said out loud. A deployment with no door and a
     * deployment whose door could not be read look the same on a page that
     * draws nothing for both, and the person is left with a password form and
     * no explanation.
     */
    const doorsUnreadable = providers.isError && offered.length === 0;
    const otherDoors = doorsUnreadable ? (
        <p className="mb-5 rounded-md border border-line bg-surface-overlay px-4 py-3 text-center text-xs text-ink-muted">
            {t('signIn.providersUnreadable')}
        </p>
    ) : offered.length === 0 ? undefined : (
        <div className="mb-5 space-y-2">
            {/* Starting a door is the browser's own move, not a read: the
                provider answers with its consent page on another origin, so a
                plain link is what carries the person there. */}
            {offered.map((provider) => (
                <a
                    key={provider.code}
                    href={`/api/auth/${encodeURIComponent(provider.code)}/start`}
                    className="flex h-10 items-center justify-center gap-2 rounded-md border border-line bg-surface-overlay px-4 text-sm font-semibold text-ink transition-colors duration-100 hover:border-line-strong hover:bg-surface-hover"
                >
                    <ProviderMark code={provider.code} />
                    {t('signIn.providerButton', { provider: provider.display_name })}
                </a>
            ))}
            <div className="flex items-center gap-3 pt-3">
                <span className="h-px flex-1 bg-line" />
                <span className="text-xs text-ink-muted">{t('signIn.passwordInstead')}</span>
                <span className="h-px flex-1 bg-line" />
            </div>
        </div>
    );

    /*
     * An account that waits for an administrator is not one the form can help:
     * it would take a password, refuse it, and say what this screen says first.
     * So the wait replaces the form, and the way back clears the code.
     */
    const awaiting = (
        <>
            <h1 className="text-lg font-semibold text-ink">{t('signIn.awaitingTitle')}</h1>
            <p className="mt-2 text-sm text-ink-muted">{t('signIn.awaitingLead')}</p>
            <p className="mt-5 text-sm">
                <Link to="/login" className="font-medium text-accent-bright hover:underline">
                    {t('signIn.awaitingBack')}
                </Link>
            </p>
        </>
    );

    /*
     * Every other refusal keeps the form: most of them are a door that did not
     * answer, which a second try can fix. The sentence says what the screen
     * knows for sure, and the log holds which door it was.
     */
    const arrivalRefused =
        arrival !== '' && !waiting ? (
            <div className="mb-5">
                <Notice tone="error">{t('signIn.providerRefused')}</Notice>
            </div>
        ) : undefined;

    return (
        <div className="card p-6">
            <div className="mb-5 border-b border-line pb-5">
                <JourneySplash />
            </div>
            {waiting ? (
                awaiting
            ) : parties !== undefined ? (
                picker
            ) : (
                <>
                    {arrivalRefused}
                    {otherDoors}
                    {form}
                </>
            )}
            <ServerSwitch />
        </div>
    );
}
