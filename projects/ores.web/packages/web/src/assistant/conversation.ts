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
    AssistantRefusal,
    QUESTION_BYTES,
    type AssistantBackend,
    type AssistantEvent,
    type ConversationSummary,
    type DoneEvent,
    type FailureEvent,
    type GivenOperation,
    type PassagesEvent,
    type RefusalKind,
    type StoredConversation,
    type StoredTurn,
} from '../api/assistant.js';
import { wireMillis } from '@ores/wire-protocol/browser';
import type { Translator } from '../i18n/translate.js';

/**
 * One conversation with the assistant, as the browser holds it.
 *
 * The gateway keeps each conversation, so the turns here are either built from
 * the events of a stream or restored from what the gateway stored of one. A
 * turn that ended takes no more.
 */

export type TurnEnd =
    | { readonly kind: 'done'; readonly done: DoneEvent }
    | { readonly kind: 'failure'; readonly failure: FailureEvent }
    | {
          readonly kind: 'error';
          readonly message: string;
          readonly refusal?: RefusalKind;
          readonly status?: number;
      }
    | { readonly kind: 'cut' }
    | { readonly kind: 'stopped' };

export interface Turn {
    readonly id: number;
    readonly question: string;
    readonly asked: number;
    readonly retrieval: PassagesEvent | null;
    readonly text: string;
    readonly thought: string;
    /** True while the server still holds the place of the answer before this one. */
    readonly held: boolean;
    readonly end: TurnEnd | null;
}

export type ConversationAction =
    | { readonly type: 'ask'; readonly turn: Turn }
    | { readonly type: 'event'; readonly id: number; readonly event: AssistantEvent }
    | { readonly type: 'end'; readonly id: number; readonly end: TurnEnd }
    | { readonly type: 'held'; readonly id: number; readonly held: boolean }
    | { readonly type: 'restore'; readonly turns: readonly Turn[] }
    | { readonly type: 'clear' };

function applyEvent(turn: Turn, event: AssistantEvent): Turn {
    switch (event.event) {
        case 'passages':
            return { ...turn, retrieval: event.data };
        case 'thought':
            return { ...turn, thought: turn.thought + event.data.text };
        case 'token':
            return { ...turn, text: turn.text + event.data.text };
        case 'done':
            return { ...turn, end: { kind: 'done', done: event.data } };
        case 'failure':
            return { ...turn, end: { kind: 'failure', failure: event.data } };
    }
}

export function conversationReducer(
    turns: readonly Turn[],
    action: ConversationAction,
): readonly Turn[] {
    if (action.type === 'clear') {
        return [];
    }
    if (action.type === 'restore') {
        return action.turns;
    }
    if (action.type === 'ask') {
        return [...turns, action.turn];
    }
    return turns.map((turn) => {
        if (turn.id !== action.id || turn.end !== null) {
            return turn;
        }
        switch (action.type) {
            case 'event':
                return applyEvent(turn, action.event);
            case 'held':
                return { ...turn, held: action.held };
            case 'end':
                return { ...turn, end: action.end };
        }
    });
}

/**
 * What the last answered turn used of the model's context, from the model
 * server's own counts: the prompt it read and everything it generated, the
 * reasoning included.
 */
export interface ContextUsage {
    readonly contextTokens: number;
    readonly promptTokens: number;
    readonly generatedTokens: number;
    readonly usedTokens: number;
    readonly leftTokens: number;
    /** The answered exchanges of the conversation that the model did not read. */
    readonly droppedTurns: number;
}

/** The context the last answered turn used, or null before one. */
export function contextUsageOf(turns: readonly Turn[]): ContextUsage | null {
    for (let i = turns.length - 1; i >= 0; --i) {
        const end = turns[i]?.end;
        if (end?.kind !== 'done' || end.done.contextTokens === 0) {
            continue;
        }
        const done = end.done;
        const used = done.promptTokens + done.generatedTokens;
        return {
            contextTokens: done.contextTokens,
            promptTokens: done.promptTokens,
            generatedTokens: done.generatedTokens,
            usedTokens: used,
            leftTokens: Math.max(0, done.contextTokens - used),
            droppedTurns: done.droppedTurns,
        };
    }
    return null;
}

/**
 * @p text cut to the bytes the gateway takes in a question. The gateway counts
 * UTF-8 bytes, so the cut is made on a whole character.
 */
export function clipQuestion(text: string): string {
    const encoder = new TextEncoder();
    let bytes = 0;
    let kept = '';
    for (const character of text) {
        bytes += encoder.encode(character).length;
        if (bytes > QUESTION_BYTES) {
            return kept;
        }
        kept += character;
    }
    return text;
}

/** The operation a citation names, or nothing for a number the model was never given. */
export function citedOperation(turn: Turn, number: number): GivenOperation | undefined {
    return turn.retrieval?.passages.find((p) => p.number === number);
}

/** The operations a finished answer cites, in the order it cites them. */
export function sources(turn: Turn): GivenOperation[] {
    if (turn.end?.kind !== 'done') {
        return [];
    }
    return turn.end.done.cited.map((n) => citedOperation(turn, n)).filter((p) => p !== undefined);
}

export type Inline =
    | { readonly kind: 'text'; readonly text: string }
    | { readonly kind: 'strong'; readonly text: string }
    | { readonly kind: 'code'; readonly text: string }
    | { readonly kind: 'cite'; readonly number: number };

export type AnswerBlock =
    | { readonly kind: 'paragraph'; readonly lines: readonly (readonly Inline[])[] }
    | {
          readonly kind: 'list';
          readonly ordered: boolean;
          /** The number the first item carries, so a list a blank line split keeps its count. */
          readonly start: number;
          readonly items: readonly (readonly Inline[])[];
      };

/*
 * A citation is a bracketed number that follows no word character, so the
 * index in `rows[0]` stays text.
 */
const INLINE = /`([^`]+)`|\*\*([^*]+)\*\*|(?<!\w)\[(\d+(?:\s*,\s*\d+)*)\]/g;

function inlines(line: string): Inline[] {
    const out: Inline[] = [];
    let at = 0;
    for (const match of line.matchAll(INLINE)) {
        if (match.index > at) {
            out.push({ kind: 'text', text: line.slice(at, match.index) });
        }
        const [, code, strong, cites] = match;
        if (code !== undefined) {
            out.push({ kind: 'code', text: code });
        } else if (strong !== undefined) {
            out.push({ kind: 'strong', text: strong });
        } else if (cites !== undefined) {
            for (const n of cites.split(',')) {
                out.push({ kind: 'cite', number: Number(n.trim()) });
            }
        }
        at = match.index + match[0].length;
    }
    if (at < line.length) {
        out.push({ kind: 'text', text: line.slice(at) });
    }
    return out;
}

/** The paragraphs and lists of an answer, with its code, emphasis and citations marked. */
export function answerBlocks(text: string): AnswerBlock[] {
    const blocks: AnswerBlock[] = [];
    let open:
        { lines: Inline[][] } | { ordered: boolean; start: number; items: Inline[][] } | null =
        null;
    for (const line of text.split('\n')) {
        const item = /^\s*(?:([-*])|(\d+)\.)\s+(.*)$/.exec(line);
        if (item !== null) {
            const ordered = item[1] === undefined;
            if (open === null || !('items' in open) || open.ordered !== ordered) {
                open = { ordered, start: Number(item[2] ?? '1'), items: [] };
                blocks.push({ kind: 'list', ...open });
            }
            open.items.push(inlines(item[3] ?? ''));
        } else if (line.trim() !== '') {
            if (open === null || !('lines' in open)) {
                open = { lines: [] };
                blocks.push({ kind: 'paragraph', ...open });
            }
            open.lines.push(inlines(line));
        } else {
            open = null;
        }
    }
    return blocks;
}

export function formatSeconds(ms: number, language: string): string {
    const digits = ms < 10_000 ? 1 : 0;
    return new Intl.NumberFormat(language, {
        minimumFractionDigits: digits,
        maximumFractionDigits: digits,
    }).format(ms / 1000);
}

/** The one line that says what a turn is doing, or nothing for a turn that failed. */
export function statusText(
    turn: Turn,
    elapsedMs: number,
    { t, plural, language }: Pick<Translator, 't' | 'plural' | 'language'>,
): string | null {
    const seconds = formatSeconds(elapsedMs, language);
    switch (turn.end?.kind) {
        case 'done':
            return t('assistant.answered', {
                seconds: formatSeconds(turn.end.done.totalMs, language),
            });
        case 'stopped':
            return t('assistant.stopped');
        case 'failure':
        case 'error':
        case 'cut':
            return null;
        case undefined:
            break;
    }
    if (turn.text !== '') {
        return t('assistant.writing');
    }
    if (turn.held) {
        return t('assistant.held', { seconds });
    }
    if (turn.thought !== '') {
        return t('assistant.thinkingStatus', { seconds });
    }
    if (turn.retrieval === null) {
        return t('assistant.searching', { seconds });
    }
    const operations = turn.retrieval.passages.length;
    return operations === 0
        ? t('assistant.noMatch', { seconds })
        : plural('assistant.reading', operations, { count: operations, seconds });
}

/** What a screen draws of the conversation. The object changes only when its content does. */
function endOf(stored: StoredTurn): TurnEnd | null {
    switch (stored.status) {
        case 'streaming':
            return null;
        case 'done':
            return stored.done === null ? { kind: 'cut' } : { kind: 'done', done: stored.done };
        case 'failed':
            return stored.failure === null
                ? { kind: 'cut' }
                : { kind: 'failure', failure: stored.failure };
        case 'stopped':
            return { kind: 'stopped' };
        case 'cut':
            return { kind: 'cut' };
    }
}

/**
 * The turns of a stored conversation, numbered from @p firstId. An exchange
 * the gateway still holds as streaming is a turn without an end.
 */
export function turnsOf(stored: StoredConversation, firstId: number): Turn[] {
    return stored.turns.map((turn, index) => ({
        id: firstId + index,
        question: turn.question,
        asked: wireMillis(turn.askedAt),
        retrieval: turn.retrieval,
        text: turn.answer,
        thought: turn.thought,
        held: false,
        end: endOf(turn),
    }));
}

/**
 * The conversations the person may open. `unread` is the state before the
 * first read; a failed read keeps what was listed before it.
 */
export type ListState = 'unread' | 'reading' | 'read' | 'failed';

export interface ConversationView {
    readonly owner: string;
    readonly open: boolean;
    readonly busy: boolean;
    /** The question being typed, kept here so closing the panel does not lose it. */
    readonly draft: string;
    /** The gateway's id of the conversation shown, or null before its first question. */
    readonly conversation: string | null;
    readonly turns: readonly Turn[];
    /** True while the list of conversations is shown in place of the turns. */
    readonly listing: boolean;
    readonly listState: ListState;
    readonly conversations: readonly ConversationSummary[];
    /** Why a conversation was not opened or deleted, in the server's words. */
    readonly listError: string | null;
}

/**
 * How the conversation waits out a place the server still holds.
 *
 * One person holds one place, and the server frees it when it next writes to a
 * stream the browser closed: at the next token, or at the next heartbeat when
 * the model is silent. A question that follows a stop is therefore refused for
 * a moment, and it is asked again until the place is free or @p forMs passed,
 * which is longer than the heartbeat. The wait between two asks starts at
 * @p firstMs and doubles up to @p mostMs, so a place that stays held costs the
 * server a dozen requests and not sixty.
 */
export interface PlaceWait {
    readonly firstMs: number;
    readonly mostMs: number;
    readonly forMs: number;
}

const PLACE_WAIT: PlaceWait = { firstMs: 300, mostMs: 2000, forMs: 20_000 };

const HELD = 429;

export const NOBODY: ConversationView = {
    owner: '',
    open: false,
    busy: false,
    draft: '',
    conversation: null,
    turns: [],
    listing: false,
    listState: 'unread',
    conversations: [],
    listError: null,
};

/** How often a conversation that another page is still asking in is read again. */
const STREAMING_POLL_MS = 2000;

function messageOf(error: unknown): string {
    return error instanceof Error ? error.message : String(error);
}

/**
 * The conversation the signed-in person holds, outside any screen, so it stays
 * while they move between screens.
 *
 * It belongs to one person acting for one party. When another owner claims it,
 * the turns, the list and the stream of the owner before are dropped: an
 * answer names the operations its asker may call, and that is not the next
 * person's to read.
 *
 * Every call to the gateway is tagged with the claim it was made under, and an
 * answer that comes back under a later claim is dropped.
 */
export class AssistantConversation {
    readonly #backend: AssistantBackend;
    readonly #pollMs: number;
    #claim = 0;
    #poll: ReturnType<typeof setTimeout> | null = null;
    readonly #listeners = new Set<() => void>();
    #view: ConversationView = NOBODY;
    #running: { readonly id: number; readonly abort: AbortController } | null = null;
    readonly #wait: PlaceWait;
    #next = 1;

    constructor(
        backend: AssistantBackend,
        wait: PlaceWait = PLACE_WAIT,
        pollMs: number = STREAMING_POLL_MS,
    ) {
        this.#backend = backend;
        this.#wait = wait;
        this.#pollMs = pollMs;
    }

    readonly subscribe = (listener: () => void): (() => void) => {
        this.#listeners.add(listener);
        return () => {
            this.#listeners.delete(listener);
        };
    };

    readonly view = (): ConversationView => this.#view;

    /** Gives the conversation to @p owner, empty and closed when it was another's. */
    claim(owner: string): void {
        if (this.#view.owner === owner) {
            return;
        }
        this.#abort();
        ++this.#claim;
        this.#set({ ...NOBODY, owner });
    }

    /** Shows the list of conversations, read again from the gateway, or the turns. */
    setListing(listing: boolean): void {
        if (this.#view.listing === listing) {
            return;
        }
        this.#set({ ...this.#view, listing, listError: null });
        if (listing) {
            void this.#list();
        }
    }

    /** Shows a stored conversation in place of the one shown, and stops an answer being written. */
    async open(id: string): Promise<void> {
        const claim = this.#claim;
        this.#abort();
        this.#set({ ...this.#view, busy: false, listError: null });
        try {
            const stored = await this.#backend.read(id);
            if (claim !== this.#claim) {
                return;
            }
            this.#show(stored);
            this.#set({ ...this.#view, listing: false });
        } catch (error) {
            if (claim === this.#claim) {
                this.#set({ ...this.#view, listError: messageOf(error) });
            }
        }
    }

    /** Deletes a stored conversation. The one shown is emptied when it is the one deleted. */
    async remove(id: string): Promise<void> {
        const claim = this.#claim;
        try {
            await this.#backend.remove(id);
        } catch (error) {
            if (claim === this.#claim) {
                this.#set({ ...this.#view, listError: messageOf(error) });
            }
            return;
        }
        if (claim !== this.#claim) {
            return;
        }
        if (this.#view.conversation === id) {
            this.clear();
        }
        this.#set({
            ...this.#view,
            listError: null,
            conversations: this.#view.conversations.filter((c) => c.id !== id),
        });
    }

    setDraft(draft: string): void {
        if (this.#view.draft !== draft) {
            this.#set({ ...this.#view, draft });
        }
    }

    setOpen(open: boolean): void {
        if (this.#view.open !== open) {
            this.#set({ ...this.#view, open });
        }
    }

    /** Asks a question, unless an answer is still being written. */
    ask(question: string): void {
        if (this.#running !== null) {
            return;
        }
        const id = this.#next++;
        const abort = new AbortController();
        this.#running = { id, abort };
        this.#dispatch({
            type: 'ask',
            turn: {
                id,
                question,
                asked: Date.now(),
                retrieval: null,
                text: '',
                thought: '',
                held: false,
                end: null,
            },
        });
        void this.#read(id, question, abort, this.#claim);
    }

    /** Stops the answer being written, and keeps what arrived of it. */
    stop(): void {
        const running = this.#running;
        if (running === null) {
            return;
        }
        this.#abort();
        this.#dispatch({ type: 'end', id: running.id, end: { kind: 'stopped' } });
    }

    /**
     * Starts a new conversation: the turns go, and an answer being written is
     * stopped. The gateway keeps the conversation that was shown.
     */
    clear(): void {
        this.#abort();
        this.#set({ ...this.#view, conversation: null });
        this.#dispatch({ type: 'clear' });
    }

    async #list(): Promise<void> {
        const claim = this.#claim;
        this.#set({ ...this.#view, listState: 'reading' });
        try {
            const conversations = await this.#backend.list();
            if (claim === this.#claim) {
                this.#set({ ...this.#view, listState: 'read', conversations });
            }
        } catch (error) {
            if (claim === this.#claim) {
                this.#set({ ...this.#view, listState: 'failed', listError: messageOf(error) });
            }
        }
    }

    /**
     * Shows a stored conversation. While the gateway still holds its last
     * exchange as streaming and no answer is read here, another page is asking
     * in it, so it is read again until that exchange ends.
     */
    #show(stored: StoredConversation): void {
        const turns = turnsOf(stored, this.#next);
        this.#next += turns.length;
        this.#set({ ...this.#view, conversation: stored.id });
        this.#dispatch({ type: 'restore', turns });
        if (turns.at(-1)?.end !== null) {
            return;
        }
        const claim = this.#claim;
        this.#poll = setTimeout(() => {
            this.#poll = null;
            void this.#backend.read(stored.id).then(
                (again) => {
                    if (
                        claim === this.#claim &&
                        this.#running === null &&
                        this.#view.conversation === stored.id
                    ) {
                        this.#show(again);
                    }
                },
                () => undefined,
            );
        }, this.#pollMs);
    }

    async #read(
        id: number,
        question: string,
        abort: AbortController,
        claim: number,
    ): Promise<void> {
        const giveUp = Date.now() + this.#wait.forMs;
        let pause = this.#wait.firstMs;
        try {
            let conversation = this.#view.conversation;
            if (conversation === null) {
                conversation = await this.#backend.create();
                if (abort.signal.aborted || claim !== this.#claim) {
                    return;
                }
                this.#set({ ...this.#view, conversation });
            }
            let last: AssistantEvent['event'] | undefined;
            for (;;) {
                try {
                    for await (const event of this.#backend.ask(
                        conversation,
                        question,
                        abort.signal,
                    )) {
                        if (abort.signal.aborted) {
                            return;
                        }
                        this.#dispatch({ type: 'event', id, event });
                        last = event.event;
                    }
                    break;
                } catch (error) {
                    const held = error instanceof AssistantRefusal && error.status === HELD;
                    if (!held || abort.signal.aborted || Date.now() >= giveUp) {
                        throw error;
                    }
                    this.#dispatch({ type: 'held', id, held: true });
                    await new Promise((resolve) => setTimeout(resolve, pause));
                    pause = Math.min(pause * 2, this.#wait.mostMs);
                    if (abort.signal.aborted) {
                        return;
                    }
                    this.#dispatch({ type: 'held', id, held: false });
                }
            }
            if (!abort.signal.aborted && last !== 'done' && last !== 'failure') {
                this.#dispatch({ type: 'end', id, end: { kind: 'cut' } });
            }
        } catch (error) {
            if (!abort.signal.aborted) {
                this.#dispatch({
                    type: 'end',
                    id,
                    end: {
                        kind: 'error',
                        message: error instanceof Error ? error.message : String(error),
                        ...(error instanceof AssistantRefusal
                            ? { refusal: error.kind, status: error.status }
                            : {}),
                    },
                });
            }
        } finally {
            if (this.#running?.id === id) {
                this.#running = null;
                this.#set({ ...this.#view, busy: false });
            }
        }
    }

    #abort(): void {
        this.#running?.abort.abort();
        this.#running = null;
        if (this.#poll !== null) {
            clearTimeout(this.#poll);
            this.#poll = null;
        }
    }

    #dispatch(action: ConversationAction): void {
        this.#set({
            ...this.#view,
            busy: this.#running !== null,
            turns: conversationReducer(this.#view.turns, action),
        });
    }

    #set(view: ConversationView): void {
        this.#view = view;
        for (const listener of this.#listeners) {
            listener();
        }
    }
}
