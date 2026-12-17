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

import {
    MutationCache,
    QueryCache,
    QueryClient,
    QueryClientProvider,
    useQuery,
    useQueryClient,
} from '@tanstack/react-query';
import {
    createContext,
    use,
    useCallback,
    useEffect,
    useMemo,
    useRef,
    useState,
    type ReactNode,
} from 'react';
import { api } from '../api/client.js';
import { onSessionEnded, reportError, reportQueryError } from '../api/errors.js';
import { ApiFailure } from '../api/transport.js';
import type { PartySummary, SessionView } from '@ores/wire-protocol/browser';

/**
 * Session state for the whole application.
 *
 * The browser holds an opaque cookie rather than a token, so it cannot decide
 * locally whether it is signed in. One query answers that on load, and every
 * component reads the result from here instead of fetching again.
 *
 * A 401 is an expected state rather than a failure, so it resolves to "no
 * session" and routes the user to the sign-in screen.
 */

export type SessionState =
    | { readonly status: 'loading' }
    | { readonly status: 'anonymous' }
    | { readonly status: 'authenticated'; readonly session: SessionView };

/**
 * A login that still needs a party, or one that completed.
 *
 * The forced-change flag travels with both, because the login answer carries
 * it: a screen that has just signed somebody in is the screen that has to ask
 * them to set a password of their own.
 */
export type SignInOutcome =
    | { readonly outcome: 'active'; readonly passwordResetRequired: boolean }
    | {
          /**
           * The identity was accepted and the account waits for a decision.
           *
           * The session is open and reaches only the person's own state, so the
           * app says what is happening rather than returning to the form.
           */
          readonly outcome: 'awaiting';
          readonly passwordResetRequired: boolean;
      }
    | {
          readonly outcome: 'party-required';
          readonly parties: readonly PartySummary[];
          readonly passwordResetRequired: boolean;
          /** How many seconds the person has to choose before the choice is refused. */
          readonly lifetimeSeconds: number;
      };

interface SessionContextValue {
    readonly state: SessionState;
    /**
     * Why the person is at the sign-in form when they did not choose to be: the
     * session ended while they were using it. Nothing otherwise, and nothing
     * once they sign in again.
     */
    readonly ended: boolean;
    readonly signIn: (credentials: {
        username: string;
        password: string;
    }) => Promise<SignInOutcome>;
    readonly chooseParty: (partyId: string, parties: readonly PartySummary[]) => Promise<void>;
    /**
     * Re-scopes the open session to another of the account's own parties.
     *
     * The party list is the server's answer here rather than a list the caller
     * passes, because the party may have been added after the login and no
     * caller holds a complete list.
     */
    readonly switchParty: (partyId: string) => Promise<void>;
    /**
     * Reads the session again from the server.
     *
     * The session view carries facts the server holds, the tenant's setup
     * status among them, and a screen that has just changed one asks for it
     * again rather than trusting the copy it was handed.
     */
    readonly refresh: () => Promise<void>;
    readonly signOut: () => Promise<void>;
}

const SessionContext = createContext<SessionContextValue | undefined>(undefined);

/**
 * How long an access token lasts, in seconds, or nothing outside a signed-in
 * session. A screen that states how soon a change reaches people already
 * signed in reads it here rather than assuming a number.
 */
export function useAccessLifetimeSeconds(): number | undefined {
    const value = use(SessionContext);
    return value?.state.status === 'authenticated'
        ? value.state.session.accessLifetimeSeconds
        : undefined;
}

/**
 * The party the signed-in person acts in, or nothing outside a signed-in
 * session. A read that is kept per party, such as the series list, keys itself by
 * it, so the answer of one party is never shown for another.
 */
export function useActingPartyId(): string | undefined {
    const value = use(SessionContext);
    return value?.state.status === 'authenticated'
        ? (value.state.session.party?.id ?? undefined)
        : undefined;
}

/**
 * Re-scopes the open session to another of the account's own parties, or nothing
 * outside a signed-in session. A screen that offers the switch asks for it here
 * and not through useSession, which refuses to run outside the provider.
 */
export function useSwitchParty(): ((partyId: string) => Promise<void>) | undefined {
    const value = use(SessionContext);
    return value?.state.status === 'authenticated' ? value.switchParty : undefined;
}

/**
 * The session when there is one, and nothing outside a provider.
 *
 * A component that states something about the session only when it has one, such
 * as the party a read is made for, asks here rather than refusing to render: the
 * screen is still true outside the shell, and a test renders it that way.
 */
export function useOptionalSession(): SessionContextValue | undefined {
    return use(SessionContext);
}

/** The signed-in session's tenant, or nothing outside a session. */
export function useSessionTenantId(): string | undefined {
    const value = use(SessionContext);
    return value?.state.status === 'authenticated' ? value.state.session.tenantId : undefined;
}

export function useSession(): SessionContextValue {
    const value = use(SessionContext);
    if (value === undefined) {
        throw new Error('useSession must be used inside SessionProvider');
    }
    return value;
}

export const SESSION_QUERY_KEY = ['session'] as const;

export function createQueryClient(): QueryClient {
    const client: QueryClient = new QueryClient({
        /*
         * Every request the application makes goes through these two caches, so
         * naming the one reporter here is what lets a screen stay silent about
         * a failure it did not expect and still be heard: the banner above the
         * route table says what happened whatever screen is on.
         */
        queryCache: new QueryCache({ onError: reportQueryError }),
        mutationCache: new MutationCache({ onError: reportError }),
        defaultOptions: {
            queries: {
                // A 4xx is an expected answer, not a transient fault, so retrying it
                // only delays the redirect to the sign-in screen.
                retry: (failureCount, error) =>
                    !(error instanceof ApiFailure && error.status < 500) && failureCount < 2,
                staleTime: 30_000,
                // A screen never reloads by itself. It hears that its data changed,
                // turns Refresh gold and waits for the reader, so a return to the
                // window or to the network must not read again either.
                refetchOnWindowFocus: false,
                refetchOnReconnect: false,
            },
        },
    });
    return client;
}

export function AppProviders({
    children,
    queryClient,
}: {
    readonly children: ReactNode;
    readonly queryClient: QueryClient;
}): ReactNode {
    return <QueryClientProvider client={queryClient}>{children}</QueryClientProvider>;
}

export function SessionProvider({ children }: { readonly children: ReactNode }): ReactNode {
    const queryClient = useQueryClient();
    const [state, setState] = useState<SessionState>({ status: 'loading' });
    const [ended, setEnded] = useState(false);
    const signedIn = useRef(false);
    signedIn.current = state.status === 'authenticated';

    const sessionQuery = useQuery({
        queryKey: SESSION_QUERY_KEY,
        queryFn: api.session,
    });
    const { data, isPending, isError, error, refetch } = sessionQuery;

    useEffect(() => {
        if (isPending) {
            return;
        }
        if (isError) {
            // A failure that is not "no session" is still a failure to load. Treat
            // it as anonymous so the user gets a sign-in screen and a clear retry
            // rather than a blank page.
            setState({ status: 'anonymous' });
            return;
        }
        setState(
            data === null || data === undefined
                ? { status: 'anonymous' }
                : { status: 'authenticated', session: data },
        );
    }, [data, isError, isPending, error]);

    /*
     * Any request can learn that the session is over: the token ran out, or the
     * server forgot the session. The person was in the middle of something and
     * nothing on the screen can recover, so the app returns to the sign-in form
     * and says what happened. A person who was not signed in learns nothing from
     * it: the form is already where they are.
     */
    useEffect(
        () =>
            onSessionEnded(() => {
                if (!signedIn.current) {
                    return;
                }
                signedIn.current = false;
                setEnded(true);
                queryClient.removeQueries({
                    predicate: (query) => query.queryKey[0] !== SESSION_QUERY_KEY[0],
                });
                queryClient.setQueryData(SESSION_QUERY_KEY, null);
                setState({ status: 'anonymous' });
            }),
        [queryClient],
    );

    /**
     * Opens the session on one of the account's parties.
     *
     * The login reply offers fewer fields than the session view, so the party
     * list is carried forward from the sign-in response.
     */
    const openOn = useCallback(
        async (partyId: string, parties: readonly PartySummary[]): Promise<SessionView> => {
            const session = await api.selectParty(partyId);
            const merged: SessionView = {
                ...session,
                availableParties: [...parties],
            };
            queryClient.setQueryData(SESSION_QUERY_KEY, merged);
            setEnded(false);
            setState({ status: 'authenticated', session: merged });
            return merged;
        },
        [queryClient],
    );

    const signIn = useCallback<SessionContextValue['signIn']>(
        async (credentials) => {
            const result = await api.login(credentials);
            if (result.outcome === 'awaiting') {
                /*
                 * The session is open: the cookie is set and the view states the
                 * wait. Nothing else is chosen here, because an account that
                 * waits holds no party to choose.
                 */
                queryClient.setQueryData(SESSION_QUERY_KEY, result.session);
                setEnded(false);
                setState({ status: 'authenticated', session: result.session });
                return {
                    outcome: 'awaiting',
                    passwordResetRequired: result.session.passwordResetRequired,
                };
            }
            if (result.outcome === 'active') {
                queryClient.setQueryData(SESSION_QUERY_KEY, result.session);
                setEnded(false);
                setState({ status: 'authenticated', session: result.session });
                return {
                    outcome: 'active',
                    passwordResetRequired: result.session.passwordResetRequired,
                };
            }
            /*
             * One party is not a choice, so it is not put to the person as one.
             * A tenant administrator is made with exactly one — their own
             * tenant's — and asking them to pick it put a question with a single
             * answer in front of the setup they had just been handed.
             */
            const only =
                result.availableParties.length === 1 ? result.availableParties[0] : undefined;
            if (only !== undefined) {
                const opened = await openOn(only.id, result.availableParties);
                return {
                    outcome: 'active',
                    passwordResetRequired: opened.passwordResetRequired,
                };
            }
            // A pending selection is not a session yet, so nothing is cached. The
            // sign-in screen renders the picker from this return value.
            return {
                outcome: 'party-required',
                parties: result.availableParties,
                passwordResetRequired: result.passwordResetRequired,
                lifetimeSeconds: result.accessLifetimeSeconds,
            };
        },
        [queryClient, openOn],
    );

    const chooseParty = useCallback<SessionContextValue['chooseParty']>(
        async (partyId, parties) => {
            await openOn(partyId, parties);
        },
        [openOn],
    );

    const switchParty = useCallback<SessionContextValue['switchParty']>(
        async (partyId) => {
            const session = await api.switchParty(partyId);
            queryClient.setQueryData(SESSION_QUERY_KEY, session);
            setState({ status: 'authenticated', session });
            // What the screens read is the acting party's, so it is read again.
            await queryClient.invalidateQueries({
                predicate: (query) => query.queryKey[0] !== SESSION_QUERY_KEY[0],
            });
        },
        [queryClient],
    );

    const refresh = useCallback<SessionContextValue['refresh']>(async () => {
        await refetch();
    }, [refetch]);

    const signOut = useCallback<SessionContextValue['signOut']>(async () => {
        await api.logout();
        queryClient.removeQueries({
            predicate: (query) => query.queryKey[0] !== SESSION_QUERY_KEY[0],
        });
        queryClient.setQueryData(SESSION_QUERY_KEY, null);
        setEnded(false);
        setState({ status: 'anonymous' });
    }, [queryClient]);

    const value = useMemo<SessionContextValue>(
        () => ({
            state,
            ended,
            signIn,
            chooseParty,
            switchParty,
            refresh,
            signOut,
        }),
        [state, ended, signIn, chooseParty, switchParty, refresh, signOut],
    );

    return <SessionContext value={value}>{children}</SessionContext>;
}
