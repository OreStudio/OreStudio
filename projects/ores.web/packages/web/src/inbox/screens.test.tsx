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

import { describe, expect, it } from 'vitest';
import { QueryClient, QueryClientProvider } from '@tanstack/react-query';
import type { ReactNode } from 'react';
import { renderToStaticMarkup } from 'react-dom/server';
import { MemoryRouter, Route, Routes } from 'react-router';
import type { InboxNotificationView, InboxRequestView } from '@ores/wire-protocol/browser';
import { TranslationProvider } from '../i18n/Provider.js';
import { MyAccessPage } from '../access/MyAccessPage.js';
import { AppShell } from '../components/AppShell.js';
import { AskForRoleDialog } from './AskForRoleDialog.js';
import { NotificationBell, idsToRead, notificationRoute } from './NotificationBell.js';
import { RequestPage } from './RequestPage.js';
import { RequestStoryPage } from './RequestStoryPage.js';
import { RequestsPage } from './RequestsPage.js';

/**
 * The inbox screens, rendered from a seeded query cache.
 *
 * What is checked is what each screen promises: a person reads the reason they
 * wrote and can take a waiting request back, an administrator reads who asked
 * and for what, a refusal needs a reason before it is offered, and the bell
 * says how much is unread.
 */

const REQUEST = 'aaaaaaaa-aaaa-4aaa-8aaa-aaaaaaaaaaaa';
const ROLE = 'bbbbbbbb-bbbb-4bbb-8bbb-bbbbbbbbbbbb';

const CATALOGUE = [
    { code: '*', description: 'Full access' },
    { code: 'refdata::currencies:read', description: 'View currencies' },
];

/** A request, as the person who raised it reads it: the roles they asked for. */
function mine(overrides: Partial<InboxRequestView> = {}): InboxRequestView {
    return {
        id: REQUEST,
        version: 3,
        kindCode: 'iam.role_grant',
        stateCode: 'waiting',
        requestedBy: 'daniel',
        requestedAt: '2026-10-04 09:00:00Z',
        reason: 'I price the FX book and cannot read currencies.',
        expiresAt: null,
        roles: [],
        decision: null,
        parts: [],
        subjects: [],
        ...overrides,
    } as unknown as InboxRequestView;
}

/** The administrator's queue row: the same request, with the role resolved. */
function queued(overrides: Partial<InboxRequestView> = {}): InboxRequestView {
    return mine({
        requestedBy: 'daniel',
        roles: [{ roleId: ROLE, name: 'Trading', description: 'Trading desk access' }],
        ...overrides,
    });
}

function notification(overrides: Partial<InboxNotificationView> = {}): InboxNotificationView {
    return {
        id: 'cccccccc-cccc-4ccc-8ccc-cccccccccccc',
        kindCode: 'inbox.approval_waiting',
        messageKey: 'notification.inbox.approval_waiting',
        raisedBy: 'priya',
        raisedAt: '2026-10-04 09:00:00Z',
        linkRoute: 'requests',
        linkId: REQUEST,
        arguments: [
            { name: 'kind', value: 'Role request' },
            { name: 'requester', value: 'daniel' },
            { name: 'reason', value: 'I price the FX book.' },
        ],
        readAt: null,
        count: 1,
        ids: ['cccccccc-cccc-4ccc-8ccc-cccccccccccc'],
        ...overrides,
    } as unknown as InboxNotificationView;
}

function render(
    seed: (client: QueryClient) => void,
    element: ReactNode,
    path: string,
    pattern = path,
): string {
    const client = new QueryClient({ defaultOptions: { queries: { retry: false } } });
    client.setQueryData(['permissions'], CATALOGUE);
    seed(client);
    return renderToStaticMarkup(
        <QueryClientProvider client={client}>
            <TranslationProvider>
                <MemoryRouter initialEntries={[path]}>
                    <Routes>
                        <Route path={pattern} element={element} />
                    </Routes>
                </MemoryRouter>
            </TranslationProvider>
        </QueryClientProvider>,
    );
}

describe('a person’s own requests', () => {
    it('names what they asked for, shows the reason they wrote and offers a way back', () => {
        const html = render(
            (client) => {
                client.setQueryData(['my-requests'], { items: [mine()], total: 1 });
                client.setQueryData(['my-access'], { roles: [] });
            },
            <RequestsPage />,
            '/requests',
        );

        expect(html).toContain('Your requests');
        // A row that names no role falls back to the kind, which is what a
        // request whose roles the reader may not read is drawn as.
        expect(html).toContain('Role request');
        expect(html).toContain('Waiting');
        // The moment is drawn with its time, not only its date: a clock
        // reading beside the day, and never the truncated day alone. The
        // reading itself depends on the zone the suite runs in and the
        // language it runs in, so the shape is what is asserted.
        expect(html).toMatch(/asked [^<]*\d{1,2}:\d{2}/);
        expect(html).not.toContain('asked 2026-10-04');
        expect(html).toContain('You wrote: I price the FX book and cannot read currencies.');
        expect(html).toMatch(/<button[^>]*>Withdraw<\/button>/);
    });

    it('says so when the person has asked for nothing', () => {
        const html = render(
            (client) => {
                client.setQueryData(['my-requests'], { items: [], total: 0 });
                client.setQueryData(['my-access'], { roles: [] });
            },
            <RequestsPage />,
            '/requests',
        );

        expect(html).toContain('You have made no requests.');
    });

    it('does not repeat the requests on the My access screen', () => {
        const html = render(
            (client) => {
                client.setQueryData(['my-requests'], { items: [mine()], total: 1 });
                client.setQueryData(['my-access'], { roles: [] });
            },
            <MyAccessPage tenantName="Acme" />,
            '/access',
        );

        expect(html).not.toContain('Your requests');
    });

    it('shows the decider and their comment once the request is answered', () => {
        const html = render(
            (client) => {
                client.setQueryData(['my-requests'], {
                    items: [
                        mine({
                            stateCode: 'refused',
                            decision: {
                                decisionCode: 'refuse',
                                decidedBy: 'priya',
                                decidedAt: '2026-10-05 09:00:00Z',
                                comment: 'Read access comes with the desk induction.',
                            },
                        }),
                    ],
                    total: 1,
                });
                client.setQueryData(['my-access'], { roles: [] });
            },
            <RequestsPage />,
            '/requests',
        );

        expect(html).toContain('Refused');
        expect(html).toContain('priya');
        expect(html).toContain('Read access comes with the desk induction.');
        expect(html).not.toMatch(/<button[^>]*>Withdraw<\/button>/);
    });

    it('offers the ask dialog from the roles panel', () => {
        const html = render(
            (client) => {
                client.setQueryData(['my-requests'], { items: [], total: 0 });
                client.setQueryData(['my-access'], { roles: [] });
            },
            <MyAccessPage tenantName="Acme" />,
            '/access',
        );

        expect(html).toContain('Ask for a role');
    });

    it('offers only the roles the tenant lets a member ask for', () => {
        const html = render(
            (client) => {
                client.setQueryData(
                    ['roles'],
                    [
                        {
                            id: 'role-trading',
                            version: 1,
                            name: 'Trading',
                            description: 'Trading desk access',
                            service: false,
                            registrationDefault: false,
                            requestable: true,
                            permissionCodes: ['refdata::currencies:read'],
                        },
                        {
                            id: 'role-admin',
                            version: 1,
                            name: 'TenantAdmin',
                            description: 'Runs the tenant',
                            service: false,
                            registrationDefault: false,
                            requestable: false,
                            permissionCodes: ['iam::accounts:create'],
                        },
                        {
                            id: 'role-service',
                            version: 1,
                            name: 'IamService',
                            description: 'IAM domain service',
                            service: true,
                            registrationDefault: false,
                            requestable: false,
                            permissionCodes: [],
                        },
                        {
                            id: 'role-held',
                            version: 1,
                            name: 'Member',
                            description: 'What everyone starts with',
                            service: false,
                            registrationDefault: false,
                            requestable: true,
                            permissionCodes: [],
                        },
                    ],
                );
                client.setQueryData(['my-access'], { roles: [{ roleId: 'role-held' }] });
            },
            <AskForRoleDialog onClose={() => {}} />,
            '/access',
        );

        expect(html).toContain('Trading desk access');
        expect(html).not.toContain('Runs the tenant');
        expect(html).not.toContain('IAM domain service');
        expect(html).not.toContain('What everyone starts with');
    });
});

describe('the request queue', () => {
    it('names who asked, what for and why, and opens the request from the row', () => {
        const html = render(
            (client) => {
                client.setQueryData(['my-access'], {
                    roles: [{ roleId: 'r', permissionCodes: ['iam::roles:assign'] }],
                });
                client.setQueryData(['request-queue'], {
                    items: [queued()],
                    total: 1,
                    answered: [],
                });
            },
            <RequestsPage />,
            '/requests',
        );

        expect(html).toContain('Who');
        expect(html).toContain('Asked for');
        expect(html).toContain('daniel');
        expect(html).toContain('Trading');
        expect(html).toContain('I price the FX book and cannot read currencies.');
        expect(html).toContain('src="/api/accounts/daniel/picture"');
    });

    it('says nothing is waiting rather than drawing an empty table', () => {
        const html = render(
            (client) => {
                client.setQueryData(['my-access'], {
                    roles: [{ roleId: 'r', permissionCodes: ['iam::roles:assign'] }],
                });
                client.setQueryData(['request-queue'], { items: [], total: 0, answered: [] });
            },
            <RequestsPage />,
            '/requests',
        );

        expect(html).toContain('Nothing is waiting.');
    });

    it('lists what has been answered below the queue', () => {
        const html = render(
            (client) => {
                client.setQueryData(['my-access'], {
                    roles: [{ roleId: 'r', permissionCodes: ['iam::roles:assign'] }],
                });
                client.setQueryData(['request-queue'], {
                    items: [],
                    total: 0,
                    answered: [
                        queued({
                            stateCode: 'approved',
                            decision: {
                                decisionCode: 'approve',
                                decidedBy: 'priya',
                                decidedAt: '2026-10-05 09:00:00Z',
                                comment: 'Induction done.',
                            },
                        }),
                    ],
                });
            },
            <RequestsPage />,
            '/requests',
        );

        expect(html).toContain('Nothing is waiting.');
        expect(html).toContain('Answered');
        expect(html).toContain('Approved');
        expect(html).toContain('>priya<');
        expect(html).toContain('by ');
        expect(html).toContain('Induction done.');
    });

    it('keeps a held request in the table, because nobody has answered it', () => {
        const html = render(
            (client) => {
                client.setQueryData(['my-access'], {
                    roles: [{ roleId: 'r', permissionCodes: ['iam::roles:assign'] }],
                });
                client.setQueryData(['request-queue'], {
                    items: [queued({ stateCode: 'held' })],
                    total: 1,
                    answered: [],
                });
            },
            <RequestsPage />,
            '/requests',
        );

        expect(html).toContain('daniel');
        expect(html).toContain('Held');
        expect(html).not.toContain('Nothing is waiting.');
    });
});

describe('answering one request', () => {
    function detail(me: string): string {
        return render(
            (client) => {
                client.setQueryData(['request', REQUEST], queued());
                client.setQueryData(
                    ['roles'],
                    [
                        {
                            id: ROLE,
                            version: 1,
                            name: 'Trading',
                            description: 'Trading desk access',
                            service: false,
                            registrationDefault: false,
                            requestable: true,
                            permissionCodes: ['refdata::currencies:read'],
                        },
                    ],
                );
            },
            <RequestPage me={me} />,
            `/requests/${REQUEST}`,
            '/requests/:id',
        );
    }

    it('shows the requester, the role and what the role would let them do', () => {
        const html = detail('priya');

        expect(html).toContain('Asks for Trading');
        expect(html).toContain('daniel');
        expect(html).toContain('Trading desk access');
        expect(html).toContain('What Trading would let them do');
        expect(html).toContain('I price the FX book and cannot read currencies.');
        expect(html).toContain('href="/requests"');
    });

    it('will not refuse without a reason, and offers the reason control', () => {
        const html = detail('priya');

        expect(html).toContain('Reason');
        expect(html).toMatch(/<button[^>]*disabled=""[^>]*>Refuse<\/button>/);
        expect(html).toMatch(/<button[^>]*>Give Trading<\/button>/);
    });

    it('tells an administrator who asked themselves that somebody else answers it', () => {
        const html = detail('daniel');

        expect(html).toContain('You asked for this yourself, so another administrator answers it.');
        expect(html).toMatch(/<button[^>]*disabled=""[^>]*>Give Trading<\/button>/);
    });
});

describe('the notification bell', () => {
    it('says how many are unread and lists what happened', () => {
        const html = render(
            (client) => {
                client.setQueryData(['unread-notifications'], 3);
                client.setQueryData(['notifications'], { items: [notification()], total: 1 });
            },
            <NotificationBell />,
            '/',
        );

        expect(html).toContain('aria-label="Notifications, 3 unread"');
        expect(html).toContain('>3</span>');
        expect(html).toContain('Notifications');
        expect(html).toContain('Mark all read');
        // The message is the key the server sent, rendered with its own values.
        expect(html).toContain('daniel asks for Role request. They wrote: I price the FX book.');
    });

    it('draws the newest five and counts the rest', () => {
        const many = Array.from({ length: 7 }, (_, index) =>
            notification({
                id: `cccccccc-cccc-4ccc-8ccc-cccccccccc0${index}`,
                arguments: [
                    { name: 'kind', value: 'Role request' },
                    { name: 'requester', value: `daniel${index}` },
                    { name: 'reason', value: `I price the FX book ${index}.` },
                ],
            }),
        );
        const html = render(
            (client) => {
                client.setQueryData(['unread-notifications'], 7);
                client.setQueryData(['notifications'], { items: many, total: 7 });
            },
            <NotificationBell />,
            '/',
        );

        expect(html).toContain('I price the FX book 0.');
        expect(html).toContain('I price the FX book 4.');
        expect(html).not.toContain('I price the FX book 5.');
        expect(html).toContain('And 2 more lines.');
    });

    it('states a curve notice in one sentence and places the moment it names', () => {
        const html = render(
            (client) => {
                client.setQueryData(['unread-notifications'], 1);
                client.setQueryData(['notifications'], {
                    items: [
                        notification({
                            kindCode: 'marketdata.curve_published',
                            messageKey: 'notification.marketdata.curve_published',
                            linkRoute: 'market-data/published-curves/oresmd%3A%2F%2Fir%2FJPY',
                            linkId: '',
                            arguments: [
                                { name: 'curve', value: 'JPY-LIBOR-3M' },
                                { name: 'party', value: 'ACME' },
                                { name: 'published_at', value: '2026-11-28 17:00:23.000000Z' },
                                { name: 'as_of', value: '2026-11-28 17:00:00.060669Z' },
                                { name: 'publisher', value: 'daniel' },
                                { name: 'previous_as_of', value: '2026-11-28 16:45:00.067012Z' },
                            ],
                        }),
                    ],
                    total: 1,
                });
            },
            <NotificationBell />,
            '/',
        );

        // One sentence, naming the curve as a person types it. The as-of, the
        // publisher and the replaced set are the record's, and the click opens it.
        expect(html).toContain('The JPY-LIBOR-3M curve of ACME was republished at');
        expect(html).not.toContain('daniel');
        expect(html).not.toContain('It replaces');
        // The moment is drawn as the reader places it, not as the wire wrote it.
        expect(html).not.toContain('17:00:23.000000Z');
        expect(html).toContain('2026');
    });

    it('states a run once, with how many notices it stands for', () => {
        const run = notification({
            id: 'dddddddd-dddd-4ddd-8ddd-dddddddddddd',
            kindCode: 'marketdata.curve_published',
            messageKey: 'notification.marketdata.curve_published',
            linkRoute: 'market-data/publications/459add7c-0000-4000-8000-000000000000',
            linkId: '',
            count: 38,
            ids: ['dddddddd-dddd-4ddd-8ddd-dddddddddddd'],
            arguments: [
                { name: 'curve', value: 'JPY-LIBOR-3M' },
                { name: 'party', value: 'ACME' },
                { name: 'published_at', value: '2026-11-28 17:00:23.000000Z' },
            ],
        });
        const html = render(
            (client) => {
                client.setQueryData(['unread-notifications'], 1);
                client.setQueryData(['notifications'], { items: [run], total: 1 });
            },
            <NotificationBell />,
            '/',
        );

        expect(html).toContain('A publication of ACME moved 38 curve sets at');
        expect(html).not.toContain('The JPY-LIBOR-3M curve of ACME');
    });

    it('reads every notice of a line in one click, and a notice of one as itself', () => {
        expect(
            idsToRead(
                notification({
                    count: 2,
                    ids: [
                        'aaaaaaaa-aaaa-4aaa-8aaa-aaaaaaaaaaaa',
                        'bbbbbbbb-bbbb-4bbb-8bbb-bbbbbbbbbbbb',
                    ],
                }),
            ),
        ).toEqual(['aaaaaaaa-aaaa-4aaa-8aaa-aaaaaaaaaaaa', 'bbbbbbbb-bbbb-4bbb-8bbb-bbbbbbbbbbbb']);
        expect(idsToRead(notification({ ids: [] }))).toEqual([
            'cccccccc-cccc-4ccc-8ccc-cccccccccccc',
        ]);
    });

    it('says there is nothing to read rather than drawing an empty list', () => {
        const html = render(
            (client) => {
                client.setQueryData(['unread-notifications'], 0);
                client.setQueryData(['notifications'], { items: [], total: 0 });
            },
            <NotificationBell />,
            '/',
        );

        expect(html).toContain(
            '<p class="px-2 py-3 text-sm text-ink-muted">Nothing to tell you.</p>',
        );
    });

    it('points a notification at the request it names', () => {
        expect(notificationRoute(notification())).toBe(`/requests/${REQUEST}`);
        expect(notificationRoute(notification({ linkId: '' }))).toBe('/requests');
    });

    it('points a housekeeping notice at the store it names', () => {
        expect(
            notificationRoute(
                notification({
                    kindCode: 'scheduler.store_unbounded',
                    messageKey: 'notification.scheduler.store_unbounded',
                    linkRoute: 'operations/housekeeping',
                    linkId: 'refdata.calendar_dates',
                }),
            ),
        ).toBe('/operations/housekeeping/refdata.calendar_dates');
    });

    /*
     * A scenario notice names the scenario and where it is run. It is the one
     * kind whose link is a screen as a whole, so it carries an empty id: the
     * bell uses the route as it stands and does not add one.
     */
    const scenarioNotification = notification({
        kindCode: 'scenario.to_run',
        messageKey: 'notification.scenario.to_run',
        raisedBy: 'tenant_admin',
        linkRoute: '/development/tests/BE0384AF-AFAA-49B9-B313-19EE86C02733',
        linkId: '',
        arguments: [
            { name: 'raiser', value: 'tenant_admin' },
            { name: 'scenario', value: 'verify the route from a feed to a published curve' },
            { name: 'reason', value: 'A feed publishes and its ticks store.' },
        ],
    });

    it('renders a scenario notice in words, not as its message key', () => {
        const html = render(
            (client) => {
                client.setQueryData(['unread-notifications'], 1);
                client.setQueryData(['notifications'], {
                    items: [scenarioNotification],
                    total: 1,
                });
            },
            <NotificationBell />,
            '/',
        );

        expect(html).toContain(
            'A test scenario is ready for you: &quot;verify the route from a feed to a published ' +
                'curve&quot;. A feed publishes and its ticks store.',
        );
        expect(html).not.toContain('notification.scenario.to_run');
    });

    it('points a scenario notice at the page that runs it', () => {
        expect(notificationRoute(scenarioNotification)).toBe(
            '/development/tests/BE0384AF-AFAA-49B9-B313-19EE86C02733',
        );
    });
});

/*
 * The queue is the administrator's, so the menu offers its door only to
 * somebody who holds the permission the request kind names to decide it. The
 * server checks the same permission again on every call, because the menu is
 * the client's structure and not a decision.
 */
describe('the requests menu item', () => {
    function shell(permissionCodes: readonly string[]): string {
        return render(
            (client) => {
                client.setQueryData(['my-access'], {
                    roles: [
                        {
                            roleId: ROLE,
                            name: 'Viewer',
                            description: '',
                            permissionCodes: [...permissionCodes],
                            givenBy: 'system',
                            givenAt: '2026-10-05 09:30:00Z',
                            reasonCode: 'access.initial',
                            commentary: '',
                        },
                    ],
                });
                client.setQueryData(['unread-notifications'], 0);
                client.setQueryData(['notifications'], { items: [], total: 0 });
            },
            <AppShell
                username="priya"
                tenantName="Acme"
                partyName="Acme Operations"
                mode="application"
                onSignOut={() => undefined}
            >
                <p>the screen</p>
            </AppShell>,
            '/',
        );
    }

    it('appears for somebody who may assign roles, who also decides there', () => {
        const html = shell(['iam::roles:assign']);

        expect(html).toContain('href="/requests"');
        expect(html).toContain('>Requests</a>');
    });

    it('appears for every member, because Requests holds their own', () => {
        expect(shell(['refdata::currencies:read'])).toContain('href="/requests"');
    });
});

/*
 * The story of one request is the same request read across every table that
 * wrote a row for it. What the screen promises is the order, the change each
 * event made, and that a reader who may not read the answer is told so rather
 * than shown a request that appears to have answered itself.
 */
describe('the story of one request', () => {
    /** The request's own versions, newest first, as the server orders them. */
    function versions(): readonly Record<string, unknown>[] {
        return [
            {
                entityType: 'ores.inbox.approval_request',
                entityId: REQUEST,
                kind: 'changed',
                at: '2026-10-05 10:00:00Z',
                actor: 'priya',
                version: 2,
                reasonCode: 'system.update',
                commentary: 'Decision: approve',
                fields: [
                    { name: 'State Code', value: 'approved' },
                    { name: 'Reason', value: 'I price the FX book.' },
                ],
            },
            {
                entityType: 'ores.inbox.approval_request',
                entityId: REQUEST,
                kind: 'raised',
                at: '2026-10-04 09:00:00Z',
                actor: 'daniel',
                version: 1,
                reasonCode: 'system.new_record',
                commentary: '',
                fields: [
                    { name: 'State Code', value: 'waiting' },
                    { name: 'Reason', value: 'I price the FX book.' },
                ],
            },
        ];
    }

    function story(
        events: readonly Record<string, unknown>[],
        stateCode = 'approved',
        me = 'priya',
        requestedBy = 'daniel',
    ): string {
        return render(
            (client) => {
                client.setQueryData(['request', REQUEST], queued({ stateCode, requestedBy }));
                client.setQueryData(['request-story', REQUEST], { requestId: REQUEST, events });
            },
            <RequestStoryPage />,
            `/requests/${REQUEST}/story`,
            '/requests/:id/story',
        );
    }

    it('draws every version of the request, newest first, with what each changed', () => {
        const html = story(versions());

        expect(html).toContain('priya');
        expect(html).toContain('daniel');
        expect(html).toContain('Decision: approve');
        // A field that moved is drawn as it was and as it is, so both values
        // are on the page; a field that did not move is drawn once.
        expect(html).toContain('waiting');
        expect(html).toContain('approved');
        expect(html.match(/I price the FX book\./g)).toHaveLength(1);
        expect(html).toContain('Raised');
        expect(html).toContain('Moved');
    });

    it('names the answer when the reader may read it', () => {
        const html = story([
            ...versions(),
            {
                entityType: 'ores.inbox.approval_decision',
                entityId: REQUEST,
                kind: 'decided',
                at: '2026-10-05 10:00:00Z',
                actor: 'priya',
                version: 1,
                reasonCode: '',
                commentary: '',
                fields: [
                    { name: 'Decision', value: 'approve' },
                    { name: 'Comment', value: 'Induction done.' },
                ],
            },
        ]);

        expect(html).toContain('Answered');
        expect(html).toContain('Induction done.');
        expect(html).not.toContain('the answer is not yours to read');
    });

    it('says that the answer is not the reader to read, rather than hiding the hole', () => {
        const html = story(versions());

        expect(html).not.toContain('Answered');
        expect(html).toContain('the answer is not yours to read');
    });

    it('gives a member and an administrator the same trail, through Requests', () => {
        for (const html of [story(versions(), 'approved', 'daniel', 'daniel'), story(versions())]) {
            expect(html).toContain('href="/requests"');
            expect(html).toContain('href="/"');
        }
    });
});
