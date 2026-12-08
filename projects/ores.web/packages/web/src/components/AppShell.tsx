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
    useCallback,
    useLayoutEffect,
    useRef,
    useState,
    type ReactNode,
    type RefObject,
} from 'react';
import { useQuery } from '@tanstack/react-query';
import { Link, NavLink } from 'react-router';
import type { Account, MyParty, SessionMode } from '@ores/wire-protocol/browser';
import type { EnvironmentView } from '@ores/contracts';
import { api } from '../api/client.js';
import { useTranslation } from '../i18n/Provider.js';
import { headerMark } from '../assets/brand.js';
import { AccountPicture, Avatar, imageUrl } from '../ui/Images.js';
import { Button, Dialog, Notice } from '../ui/Primitives.js';
import { PartyChoice } from '../ui/PartyChoice.js';
import { useDismiss } from '../ui/useDismiss.js';
import { useHeld } from '../access/holds.js';
import { displayName } from '../access/names.js';
import { NotificationBell } from '../inbox/NotificationBell.js';
import { AssistantPanel, pageConversation, useAssistant } from '../assistant/AssistantPanel.js';
import { AccessNotice } from '../shell/AccessNotice.js';
import { SetupReportNotice } from '../shell/SetupReport.js';
import { MENU, modeKey, offered } from '../shell/areas.js';
import { LanguageMenu } from '../shell/LanguageMenu.js';
import { ThemeToggle } from '../shell/ThemeToggle.js';
import { ServerSwitch } from '../shell/ServerSwitch.js';
import { apiReaderUrl } from '../shell/apiReader.js';
import { useTheme } from '../theme/useTheme.js';
import { SHELL_WIDTHS, type ShellWidth } from '../shell/layout.js';
import { VersionFooter } from './VersionFooter.js';

/**
 * The shell a signed-in person gets.
 *
 * The session is passed in rather than read here, so the shell renders from its
 * props and a test can render it without a server or a session.
 *
 * The header states the mode the session runs in and offers the screens that
 * mode's menu holds. The mode comes from the server's answer, so the menu cannot
 * disagree with what the session may do: the menu is the client's structure,
 * and whether a person is in this mode at all is not the client's to decide.
 *
 * The mode is stated rather than chosen. A person does not switch between
 * contexts, because the context is a fact about the account they signed in
 * with; a control that offered a switch would be a control that could lie.
 *
 * Signing out is the one action that belongs on every screen.
 */
export interface AppShellProps {
    readonly username: string;
    readonly tenantName: string;
    readonly partyName: string | undefined;
    /** The party the session acts for, so the menu can mark it among the person's parties. */
    readonly partyId?: string;
    /**
     * Re-scopes the open session to another of the person's own parties, so the
     * menu can offer a change without a sign-out. A shell given no action offers
     * no change.
     */
    readonly onSwitchParty?: (partyId: string) => Promise<void>;
    /** The context the session runs in, as the server stated it. */
    readonly mode: SessionMode;
    /**
     * How wide the screen may be.
     *
     * A journey is a column and a list is a workspace. The default is the
     * column, because a screen that has not said is more often a form than a
     * table, and a form that runs the width of a wide display is the harder
     * mistake to read.
     */
    readonly width?: ShellWidth;
    readonly onSignOut: () => void;
    /**
     * The signed-in person's own account, when the shell could read it.
     *
     * The menu's trigger shows their name and their picture from it. A member
     * may not hold the read that names the image, so the prop is optional and
     * the trigger falls back to the username and the initials.
     */
    readonly self?: Account | null;
    /** The build the deployment answers with, or nothing before it answers. */
    readonly serverVersion?: string;
    /** The environment the deployment serves, or nothing before it answers. */
    readonly environment?: EnvironmentView | undefined;
    readonly children: ReactNode;
}

/** Says, on every screen, that requests in this tenant close without a person. */
export function ApprovalsModeNotice(): ReactNode {
    const { t } = useTranslation();
    const mode = useQuery({
        queryKey: ['approvals-mode'],
        queryFn: () => api.approvalsMode(),
        refetchInterval: 60_000,
        retry: false,
    });
    if (mode.data?.autoApproved !== true) return null;
    return (
        <Notice tone="warn">
            {t(
                mode.data.scope === 'tenant'
                    ? 'inbox.autoApproval.noticeTenant'
                    : 'inbox.autoApproval.noticeInstallation',
                { by: mode.data.setBy, at: mode.data.setAt, reason: mode.data.reason },
            )}
        </Notice>
    );
}

export function AppShell({
    username,
    tenantName,
    partyName,
    partyId,
    onSwitchParty,
    mode,
    width = 'column',
    onSignOut,
    self,
    serverVersion,
    environment,
    children,
}: AppShellProps): ReactNode {
    const { t } = useTranslation();
    const holds = useHeld();
    const { theme } = useTheme();
    const page = typeof window === 'undefined' ? undefined : window.location;
    const menu = MENU.filter((item) => offered(item, holds));
    const assistant = useAssistant(`${username}\u0000${partyId ?? ''}`);
    const header = useRef<HTMLElement>(null);
    const belowHeader = useVisibleBottom(header, assistant.open);

    return (
        <div className="flex min-h-full flex-col bg-bg-primary">
            <header ref={header} className="border-b border-line">
                <div className="flex items-center gap-3 px-5 py-4">
                    <Link to="/" className="flex items-center gap-3">
                        <img src={headerMark} alt="" className="h-7 w-auto" />
                        <span className="text-sm font-semibold tracking-tight text-ink">
                            {t('app.name')}
                        </span>
                    </Link>
                    {/*
                     * Where the person is working stays in view beside the
                     * brand, as an organisation or a workspace does: the
                     * tenant decides what every screen shows.
                     */}
                    {tenantName !== '' && (
                        <span className="text-sm text-ink-muted">{tenantName}</span>
                    )}
                    {/*
                     * Only an administrator's mode is worth a pill: it changes
                     * what every screen does. An ordinary member's session has
                     * no mode to announce, and the tenant and party are in the
                     * footer.
                     */}
                    {mode !== 'application' && (
                        <span
                            className="rounded-full border border-line px-2 py-0.5 text-[11px] text-ink-muted"
                            title={t('nav.mode')}
                        >
                            {t(modeKey(mode))}
                        </span>
                    )}
                    <nav aria-label={t('nav.areas')} className="flex items-center gap-1">
                        {menu.map((item) =>
                            item.external === true ? (
                                <a
                                    key={item.to}
                                    href={apiReaderUrl(item.to, page, theme)}
                                    target="_blank"
                                    rel="noreferrer"
                                    className="rounded-md px-2 py-1 text-xs text-ink-muted hover:text-ink"
                                >
                                    {t(item.nameKey)}
                                </a>
                            ) : (
                                <NavLink
                                    key={item.to}
                                    to={item.to}
                                    end={item.to === '/'}
                                    className={({ isActive }) =>
                                        `rounded-md px-2 py-1 text-xs hover:text-ink ${
                                            isActive
                                                ? 'bg-surface-overlay text-ink'
                                                : 'text-ink-muted'
                                        }`
                                    }
                                >
                                    {t(item.nameKey)}
                                </NavLink>
                            ),
                        )}
                    </nav>
                    {/*
                     * Two settings about reading rather than about the records:
                     * the palette the screen is in and the language it is read
                     * in. Both are the header's, beside the bell, because a
                     * person who cannot read the page will not find the
                     * language behind their own picture.
                     */}
                    <div className="ml-auto flex items-center gap-2">
                        <ServerSwitch compact />
                        <ThemeToggle />
                        <LanguageMenu />
                        <button
                            type="button"
                            aria-expanded={assistant.open}
                            className={`rounded-md px-2 py-1 text-xs hover:text-ink ${
                                assistant.open ? 'bg-surface-overlay text-ink' : 'text-ink-muted'
                            }`}
                            data-testid="assistant-toggle"
                            onClick={() => {
                                pageConversation.setOpen(!assistant.open);
                            }}
                        >
                            {t('assistant.open')}
                        </button>
                        <NotificationBell />
                        <AccountMenu
                            username={username}
                            tenantName={tenantName}
                            partyName={partyName}
                            partyId={partyId}
                            onSwitchParty={onSwitchParty}
                            onSignOut={onSignOut}
                            self={self}
                        />
                    </div>
                </div>
            </header>
            {/*
             * The screen is bounded and centred, and the scroll area is not.
             * A journey that stands something up draws the same banner the
             * public shell draws, and that banner fills the width it is given:
             * an unbounded column turns it into a wall on a wide display. The
             * bound belongs to the screen, because a form and a table want
             * different ones, and both bounds are the public shell's so a
             * screen looks the same either side of the door.
             */}
            <div
                className={`flex min-w-0 flex-1 flex-col ${assistant.open ? 'lg:pr-[26rem]' : ''}`}
            >
                <main className="min-w-0 flex-1 overflow-y-auto px-5 py-8">
                    <div className={`mx-auto w-full ${SHELL_WIDTHS[width]}`}>
                        <AccessNotice />
                        <ApprovalsModeNotice />
                        <SetupReportNotice />
                        {children}
                    </div>
                </main>
                <VersionFooter
                    serverVersion={serverVersion}
                    environment={environment}
                    tenantName={tenantName}
                    partyName={partyName}
                />
            </div>
            {/*
             * The assistant holds the right edge of the window under the
             * header, and the screen gives it that room on a wide display, so
             * a person reads the screen and the answer together. On a narrow
             * display there is no room for both, and it lies over the screen.
             * The header keeps its whole width either way: its menu does not
             * fit in less.
             */}
            {assistant.open && (
                <aside
                    className="fixed right-0 bottom-0 z-40 w-full max-w-md border-l border-line bg-bg-primary p-4 shadow-xl lg:w-[26rem] lg:shadow-none"
                    style={{ top: belowHeader }}
                >
                    <AssistantPanel
                        view={assistant}
                        onClose={() => {
                            pageConversation.setOpen(false);
                        }}
                    />
                </aside>
            )}
        </div>
    );
}

/**
 * How far below the top of the window the bottom of @p element is, and zero
 * once it scrolled out of sight. The page scrolls under a fixed panel, so the
 * panel asks this to start where the header ends and to take the whole height
 * once the header is gone. It is measured only while @p active.
 */
function useVisibleBottom(element: RefObject<HTMLElement | null>, active: boolean): number {
    const [bottom, setBottom] = useState(0);
    useLayoutEffect(() => {
        if (!active) {
            return undefined;
        }
        const measure = (): void => {
            setBottom(Math.max(0, element.current?.getBoundingClientRect().bottom ?? 0));
        };
        measure();
        // The header also grows without the window changing, when its menu wraps.
        const resized = new ResizeObserver(measure);
        if (element.current !== null) {
            resized.observe(element.current);
        }
        window.addEventListener('scroll', measure, { passive: true });
        window.addEventListener('resize', measure);
        return () => {
            resized.disconnect();
            window.removeEventListener('scroll', measure);
            window.removeEventListener('resize', measure);
        };
    }, [element, active]);
    return bottom;
}

/**
 * The parties a person can change to: every party they work in but the one the
 * session acts for now. A person who works in one party has none to change to.
 */
export function partiesToChangeTo(
    parties: readonly MyParty[],
    actingPartyId: string | undefined,
): readonly MyParty[] {
    return parties.filter((party) => party.partyId !== actingPartyId);
}

/**
 * The signed-in person's picture, and the menu behind it.
 *
 * The header holds the picture alone, as most applications do; who the person
 * is, where they work and their own pages sit in the menu it opens, with
 * signing out last. The menu is always in the page and hidden while closed,
 * so it is one element whether open or not, and Escape or a click elsewhere
 * closes it.
 *
 * The header's trigger shows the person's name and picture once the shell has
 * read their own account, and the username and the initials until then.
 */
function AccountMenu({
    username,
    tenantName,
    partyName,
    partyId,
    onSwitchParty,
    onSignOut,
    self,
}: {
    readonly username: string;
    readonly tenantName: string;
    readonly partyName: string | undefined;
    readonly partyId: string | undefined;
    readonly onSwitchParty: ((partyId: string) => Promise<void>) | undefined;
    readonly onSignOut: () => void;
    readonly self: Account | null | undefined;
}): ReactNode {
    const { t } = useTranslation();
    const [open, setOpen] = useState(false);
    const [changing, setChanging] = useState(false);
    const [failure, setFailure] = useState('');
    /*
     * A person who works in one party has nothing to change to, so the menu
     * offers the change only when the session can switch and there is another
     * party. The choice itself is the sign-in's own widget.
     */
    const parties = useQuery({
        queryKey: ['my-parties'],
        queryFn: api.myParties,
        enabled: onSwitchParty !== undefined,
    });
    const mine = (parties.data?.parties ?? []).map((party) => ({
        id: party.partyId,
        name: party.name !== '' ? party.name : party.shortCode,
    }));
    const mayChange =
        onSwitchParty !== undefined &&
        partiesToChangeTo(parties.data?.parties ?? [], partyId).length > 0;
    const change = async (target: string): Promise<void> => {
        if (onSwitchParty === undefined) return;
        setFailure('');
        try {
            await onSwitchParty(target);
            setChanging(false);
        } catch (error) {
            setFailure(error instanceof Error ? error.message : t('shell.menu.changePartyFailed'));
        }
    };
    const root = useRef<HTMLDivElement>(null);
    const name = displayName(self, username);
    const photo = self == null ? undefined : self.imageId === null ? null : imageUrl(self.imageId);

    const close = useCallback(() => setOpen(false), []);
    useDismiss(root, open, close);
    const item = 'block rounded px-2 py-1.5 text-sm text-ink hover:bg-surface-hover';

    return (
        <div ref={root} className="relative">
            <button
                type="button"
                aria-haspopup="menu"
                aria-expanded={open}
                aria-label={t('nav.accountMenu')}
                title={name}
                onClick={() => setOpen(!open)}
                className="flex rounded-full focus-visible:outline focus-visible:outline-2 focus-visible:outline-accent"
            >
                <PersonPicture username={username} name={name} photo={photo} />
            </button>
            <div
                role="menu"
                hidden={!open}
                className="absolute right-0 z-30 mt-2 w-64 rounded-md border border-line bg-surface-overlay p-2 shadow-xl"
            >
                <div className="flex items-center gap-3 border-b border-line px-2 pb-3 pt-1">
                    <PersonPicture username={username} name={name} photo={photo} />
                    <div className="min-w-0">
                        <div className="truncate text-sm font-medium text-ink">{name}</div>
                        {name !== username && (
                            <div className="truncate text-xs text-ink-faint">@{username}</div>
                        )}
                        <div className="truncate text-xs text-ink-muted">{tenantName}</div>
                        {partyName !== undefined && partyName !== '' && (
                            <div className="truncate text-xs text-ink-faint">{partyName}</div>
                        )}
                    </div>
                </div>
                <div className="space-y-0.5 border-b border-line py-1.5">
                    <Link to="/profile" role="menuitem" className={item} onClick={close}>
                        {t('shell.menu.profile')}
                    </Link>
                    <Link to="/access" role="menuitem" className={item} onClick={close}>
                        {t('shell.menu.access')}
                    </Link>
                    <Link to="/where-i-work" role="menuitem" className={item} onClick={close}>
                        {t('shell.menu.whereIWork')}
                    </Link>
                    <Link to="/security" role="menuitem" className={item} onClick={close}>
                        {t('nav.security')}
                    </Link>
                </div>
                {mayChange && (
                    <div className="border-b border-line py-1.5">
                        <Button
                            variant="ghost"
                            size="sm"
                            role="menuitem"
                            className="w-full justify-start"
                            onClick={() => {
                                close();
                                setFailure('');
                                setChanging(true);
                            }}
                        >
                            {t('shell.menu.changeParty')}
                        </Button>
                    </div>
                )}
                <div className="pt-1.5">
                    <Button
                        variant="ghost"
                        size="sm"
                        role="menuitem"
                        className="w-full justify-start"
                        onClick={() => {
                            close();
                            onSignOut();
                        }}
                    >
                        {t('nav.signOut')}
                    </Button>
                </div>
            </div>
            {changing && (
                <Dialog title={t('shell.menu.changeParty')} onClose={() => setChanging(false)}>
                    <p className="text-sm text-ink-muted">{t('shell.menu.changePartyHint')}</p>
                    {failure !== '' && (
                        <div className="mt-4">
                            <Notice tone="error">{failure}</Notice>
                        </div>
                    )}
                    <PartyChoice
                        parties={mine}
                        current={partyId}
                        onChoose={(party) => void change(party.id)}
                    />
                </Dialog>
            )}
        </div>
    );
}

/**
 * The person's picture: their own account's image when the shell read it, and
 * the picture route by username otherwise.
 *
 * The two are not the same read. The picture route asks for the account read
 * too, so a person who may not hold it reads their own initials either way.
 */
function PersonPicture({
    username,
    name,
    photo,
}: {
    readonly username: string;
    readonly name: string;
    /** The image of the account the shell read, null for no image, undefined for no read. */
    readonly photo: string | null | undefined;
}): ReactNode {
    return photo === undefined ? (
        <AccountPicture username={username} name={name} />
    ) : (
        <Avatar name={name} src={photo} />
    );
}
