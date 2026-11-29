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

import { useMutation, useQuery, useQueryClient } from '@tanstack/react-query';
import { useEffect, useRef, useState, type ReactNode } from 'react';
import { useNavigate } from 'react-router';
import type { InboxNotificationView } from '@ores/wire-protocol/browser';
import { useTranslation } from '../i18n/Provider.js';
import { api } from '../api/client.js';
import { Icon } from '../ui/Icon.js';
import { Tag } from '../ui/Primitives.js';
import { RelativeTime, formatDateTime } from '../ui/Time.js';

/** How many notifications the bell lists at once. */
const LISTED = 20;

/** How many the popover draws; the rest are counted, not listed. */
const SHOWN = 5;

/** How often the unread count is read again while a screen is open. */
const POLL_MS = 30_000;

/**
 * The routes that name one thing, and so take the notification's id.
 *
 * A notification about a screen as a whole carries an empty id, and one about
 * a row carries the row's: the difference is the route, not the notification,
 * because only the screen knows whether it is showing a list or a record.
 */
const ID_ROUTES = new Set(['/requests', '/tenants', '/people', '/operations/housekeeping']);

/** Where a notification points, with the id when the route takes one. */
export function notificationRoute(notification: InboxNotificationView): string {
    const route = notification.linkRoute.startsWith('/')
        ? notification.linkRoute
        : `/${notification.linkRoute}`;
    if (notification.linkId === '' || !ID_ROUTES.has(route)) {
        return route;
    }
    return `${route}/${encodeURIComponent(notification.linkId)}`;
}

/**
 * The notices a click on a line marks read.
 *
 * A line stands for every notice that opens its place, and a notice whose server
 * stated no line — an older server, a notice of one — stands for itself.
 */
export function idsToRead(notification: InboxNotificationView): readonly string[] {
    return notification.ids !== undefined && notification.ids.length > 0
        ? notification.ids
        : [notification.id];
}

/**
 * The bell: the unread notices, and how many lines there are. A line stands for
 * one place a notice opens, so a firing that publishes thirty-eight sets is one
 * line that states thirty-eight. A read line leaves the list; the record of what
 * was told is the notification's own row, not the bell.
 *
 * The count sits on every screen, so it is read on a timer rather than pushed:
 * the client's own default already reads it again when the window takes focus,
 * and a person who leaves a screen open is told within half a minute.
 *
 * Clicking a line marks every notice it stands for read and goes where it points.
 * The notification never asks the person to act inside it; the screen it links to
 * is where the work is.
 */
export function NotificationBell(): ReactNode {
    const { t, language, has } = useTranslation();
    const navigate = useNavigate();
    const queries = useQueryClient();
    const [open, setOpen] = useState(false);
    const root = useRef<HTMLDivElement>(null);

    const unread = useQuery({
        queryKey: ['unread-notifications'],
        queryFn: api.unreadNotificationCount,
        refetchInterval: POLL_MS,
    });
    const list = useQuery({
        queryKey: ['notifications'],
        queryFn: () => api.myNotifications({ unreadOnly: true, offset: 0, limit: LISTED }),
        refetchInterval: POLL_MS,
    });
    const count = unread.data ?? 0;

    /*
     * A new notification usually means a request was raised or answered, so the
     * screens that list requests are read again when the count rises. Without
     * this a person reads the bell, opens Requests and sees the old list until
     * they reload.
     */
    const lastCount = useRef(count);
    useEffect(() => {
        if (count > lastCount.current) {
            void queries.invalidateQueries({ queryKey: ['request-queue'] });
            void queries.invalidateQueries({ queryKey: ['my-requests'] });
            void queries.invalidateQueries({ queryKey: ['notifications'] });
        }
        lastCount.current = count;
    }, [count, queries]);

    useEffect(() => {
        if (!open) return undefined;
        const outside = (event: MouseEvent) => {
            if (root.current !== null && !root.current.contains(event.target as Node)) {
                setOpen(false);
            }
        };
        const escape = (event: KeyboardEvent) => {
            if (event.key === 'Escape') setOpen(false);
        };
        document.addEventListener('mousedown', outside);
        document.addEventListener('keydown', escape);
        return () => {
            document.removeEventListener('mousedown', outside);
            document.removeEventListener('keydown', escape);
        };
    }, [open]);

    const settled = async () => {
        await queries.invalidateQueries({ queryKey: ['notifications'] });
        await queries.invalidateQueries({ queryKey: ['unread-notifications'] });
    };
    const read = useMutation({
        mutationFn: (ids: readonly string[]) => api.markNotificationsRead(ids),
        onSuccess: settled,
    });

    const items = list.data?.items ?? [];
    const shown = items.slice(0, SHOWN);
    const held = items.length - shown.length;

    const openOne = (notification: InboxNotificationView) => {
        if (notification.readAt === null) {
            read.mutate(idsToRead(notification));
        }
        setOpen(false);
        void navigate(notificationRoute(notification));
    };

    /**
     * The words of a line.
     *
     * A line of one notice states what happened, in the words the raiser chose. A
     * line of several states its count, because the words of one notice name one
     * curve and a run published thirty-eight: the bulk wording exists for exactly
     * that, and a kind that has none is drawn in the words of its newest notice
     * with the count beside it.
     */
    const wordsOf = (notification: InboxNotificationView): string => {
        const values = valuesOf(notification, language);
        const bulk = `${notification.messageKey}.bulk`;
        if (notification.count > 1 && has(bulk)) {
            return t(bulk, { ...values, count: notification.count });
        }
        return t(notification.messageKey, values);
    };

    return (
        <div ref={root} className="relative">
            <button
                type="button"
                aria-haspopup="menu"
                aria-expanded={open}
                aria-label={t('inbox.bell.label', { count: String(count) })}
                onClick={() => setOpen(!open)}
                className="relative flex size-9 items-center justify-center rounded-full text-ink-muted hover:bg-surface-hover hover:text-ink focus-visible:outline focus-visible:outline-2 focus-visible:outline-accent"
            >
                <Icon name="alert" />
                {count > 0 && (
                    <span className="absolute -right-0.5 -top-0.5 min-w-4 rounded-full bg-accent px-1 text-center text-[10px] font-semibold leading-4 text-ink-inverse">
                        {count}
                    </span>
                )}
            </button>
            <div
                role="menu"
                hidden={!open}
                className="absolute right-0 z-30 mt-2 w-96 rounded-md border border-line bg-surface-overlay p-2 shadow-xl"
            >
                <div className="flex items-center justify-between border-b border-line px-2 pb-2 pt-1">
                    <span className="text-sm font-medium">{t('inbox.bell.title')}</span>
                    <button
                        type="button"
                        role="menuitem"
                        disabled={count === 0 || read.isPending}
                        onClick={() => read.mutate([])}
                        className="rounded px-2 py-1 text-xs text-ink-muted hover:bg-surface-hover hover:text-ink disabled:opacity-45 disabled:hover:bg-transparent"
                    >
                        {t('inbox.bell.markAll')}
                    </button>
                </div>
                {items.length === 0 ? (
                    <p className="px-2 py-3 text-sm text-ink-muted">{t('inbox.bell.empty')}</p>
                ) : (
                    <ul>
                        {shown.map((notification) => (
                            <li key={notification.id}>
                                <button
                                    type="button"
                                    role="menuitem"
                                    onClick={() => openOne(notification)}
                                    className="block w-full rounded px-2 py-2 text-left text-sm hover:bg-surface-hover"
                                >
                                    <span className="flex items-start gap-2">
                                        <span
                                            aria-hidden
                                            className={`mt-1.5 size-2 shrink-0 rounded-full ${notification.readAt === null ? 'bg-accent' : 'bg-transparent'}`}
                                        />
                                        <span className="min-w-0 flex-1">
                                            <span className="line-clamp-3 block text-ink">
                                                {wordsOf(notification)}
                                            </span>
                                            <span className="flex items-baseline gap-2 text-xs text-ink-faint">
                                                <RelativeTime at={notification.raisedAt} />
                                                {notification.count > 1 &&
                                                    !has(`${notification.messageKey}.bulk`) && (
                                                        <Tag small>{notification.count}</Tag>
                                                    )}
                                            </span>
                                        </span>
                                    </span>
                                </button>
                            </li>
                        ))}
                    </ul>
                )}
                {held > 0 && (
                    <p className="px-2 py-2 text-xs text-ink-muted">
                        {t('inbox.bell.more', { count: String(held) })}
                    </p>
                )}
            </div>
        </div>
    );
}

/**
 * The arguments that name a moment, and so are drawn as a reader places them.
 *
 * The notice carries the wire's own text, which is a UTC instant to six decimal
 * places: a person reads a day and a clock in their own zone instead.
 */
const INSTANTS = new Set(['as_of', 'published_at', 'previous_as_of', 'withdrawn_at', 'deadline']);

/** The moment @p value names, as the reader places it, or the text when it names none. */
function instantOf(value: string, language: string): string {
    if (value === '') {
        return value;
    }
    try {
        return formatDateTime(value, language);
    } catch {
        return value;
    }
}

/** The values a notification's message names, as the screen renders them. */
function valuesOf(notification: InboxNotificationView, language: string): Record<string, string> {
    return Object.fromEntries(
        notification.arguments.map((argument) => [
            argument.name,
            INSTANTS.has(argument.name) ? instantOf(argument.value, language) : argument.value,
        ]),
    );
}
