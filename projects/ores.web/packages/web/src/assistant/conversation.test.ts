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
import {
    AssistantRefusal,
    type AssistantBackend,
    type AssistantEvent,
    type DoneEvent,
    type StoredConversation,
} from '../api/assistant.js';
import {
    answerBlocks,
    AssistantConversation,
    citedOperation,
    clipQuestion,
    contextUsageOf,
    conversationReducer,
    sources,
    turnsOf,
    type Turn,
} from './conversation.js';

const done: DoneEvent = {
    cited: [1],
    dropped: [3],
    answered: true,
    truncated: false,
    finishReason: 'stop',
    firstTokenMs: 900,
    totalMs: 4000,
    promptTokens: 700,
    generatedTokens: 120,
    tokensPerSecond: 23.5,
    contextTokens: 524288,
    historyTurns: 2,
    droppedTurns: 3,
};

const passages: AssistantEvent = {
    event: 'passages',
    data: {
        queries: ['roles'],
        retrievalMs: 2,
        passages: [
            {
                number: 1,
                tool: 'list_roles',
                area: 'access',
                entity: 'roles',
                summary: 'Lists roles.',
                writes: false,
            },
        ],
    },
};

function turn(over: Partial<Turn> = {}): Turn {
    return {
        id: 1,
        question: 'q',
        asked: 0,
        retrieval: null,
        text: '',
        thought: '',
        held: false,
        end: null,
        ...over,
    };
}

/** A stream a test feeds by hand, which ends when the test or an abort says so. */
function handFed(): {
    readonly ask: (question: string, signal: AbortSignal) => AsyncIterable<AssistantEvent>;
    readonly send: (event: AssistantEvent) => Promise<void>;
    readonly close: () => Promise<void>;
    readonly fail: (message: string) => Promise<void>;
    readonly signals: AbortSignal[];
    readonly questions: string[];
} {
    type Item = { event: AssistantEvent } | { close: true } | { error: string };
    let waiting: ((item: Item) => void) | undefined;
    const queued: Item[] = [];
    const signals: AbortSignal[] = [];
    const questions: string[] = [];
    const push = async (item: Item): Promise<void> => {
        if (waiting !== undefined) {
            const give = waiting;
            waiting = undefined;
            give(item);
        } else {
            queued.push(item);
        }
        await new Promise((resolve) => setTimeout(resolve, 0));
    };
    return {
        signals,
        questions,
        send: (event) => push({ event }),
        close: () => push({ close: true }),
        fail: (error) => push({ error }),
        async *ask(question, signal) {
            signals.push(signal);
            questions.push(question);
            for (;;) {
                const item =
                    queued.shift() ??
                    (await new Promise<Item>((resolve) => {
                        waiting = resolve;
                        signal.addEventListener('abort', () => resolve({ close: true }));
                    }));
                if ('close' in item) return;
                if ('error' in item) throw new Error(item.error);
                yield item.event;
            }
        },
    };
}

type Ask = (question: string, signal: AbortSignal) => AsyncIterable<AssistantEvent>;

/** A gateway that keeps nothing, around the stream a test gives it. */
function backendOf(ask: Ask, over: Partial<AssistantBackend> = {}): AssistantBackend {
    return {
        ask: (_conversation, question, signal) => ask(question, signal),
        create: () => Promise.resolve('c-1'),
        list: () => Promise.resolve([]),
        read: () => Promise.reject(new Error('No such conversation.')),
        remove: () => Promise.resolve(),
        ...over,
    };
}

function stored(over: Partial<StoredConversation> = {}): StoredConversation {
    return {
        id: 'c-7',
        title: 'What can I do?',
        createdAt: '2026-12-08T10:00:00.000Z',
        updatedAt: '2026-12-08T10:05:00.000Z',
        turns: [
            {
                id: 't-1',
                question: 'What can I do?',
                askedAt: '2026-12-08T10:00:00.000Z',
                retrieval: passages.data,
                answer: 'Use [1].',
                thought: 'Roles.',
                status: 'done',
                done,
                failure: null,
            },
        ],
        ...over,
    };
}

const tick = (ms = 0): Promise<void> => new Promise((resolve) => setTimeout(resolve, ms));

describe('a turn', () => {
    it('grows by the tokens of its stream and keeps the thinking apart', () => {
        let turns = conversationReducer([], { type: 'ask', turn: turn() });
        for (const event of [
            { event: 'thought', data: { text: 'hm' } },
            { event: 'token', data: { text: 'Use ' } },
            { event: 'token', data: { text: '[1].' } },
        ] as const) {
            turns = conversationReducer(turns, { type: 'event', id: 1, event });
        }
        expect(turns[0]).toMatchObject({ text: 'Use [1].', thought: 'hm', end: null });
    });

    it('takes nothing more once it ended', () => {
        const ended = [turn({ text: 'a', end: { kind: 'stopped' } })];
        const after = conversationReducer(ended, {
            type: 'event',
            id: 1,
            event: { event: 'token', data: { text: 'b' } },
        });
        expect(after[0]?.text).toBe('a');
    });

    it('names a cited operation, and nothing for a number the model was not given', () => {
        const answered = turn({
            retrieval: passages.event === 'passages' ? passages.data : null,
            end: { kind: 'done', done },
        });
        expect(citedOperation(answered, 1)?.tool).toBe('list_roles');
        expect(citedOperation(answered, 3)).toBeUndefined();
        expect(sources(answered).map((o) => o.tool)).toEqual(['list_roles']);
    });
});

describe('the text of an answer', () => {
    it('marks citations, code and emphasis, and groups list items', () => {
        expect(answerBlocks('Call `list_roles` [1, 2].\n\n- **one**\n- two')).toEqual([
            {
                kind: 'paragraph',
                lines: [
                    [
                        { kind: 'text', text: 'Call ' },
                        { kind: 'code', text: 'list_roles' },
                        { kind: 'text', text: ' ' },
                        { kind: 'cite', number: 1 },
                        { kind: 'cite', number: 2 },
                        { kind: 'text', text: '.' },
                    ],
                ],
            },
            {
                kind: 'list',
                ordered: false,
                start: 1,
                items: [[{ kind: 'strong', text: 'one' }], [{ kind: 'text', text: 'two' }]],
            },
        ]);
    });

    it('leaves the index of an array as text', () => {
        expect(answerBlocks('Read rows[0] and [1].')).toEqual([
            {
                kind: 'paragraph',
                lines: [
                    [
                        { kind: 'text', text: 'Read rows[0] and ' },
                        { kind: 'cite', number: 1 },
                        { kind: 'text', text: '.' },
                    ],
                ],
            },
        ]);
    });

    it('keeps the count of a numbered list that a blank line split', () => {
        const blocks = answerBlocks('1. one\n\n2. two\n3. three');
        expect(blocks.map((b) => (b.kind === 'list' ? [b.start, b.items.length] : null))).toEqual([
            [1, 1],
            [2, 2],
        ]);
    });

    it('cuts a question at the bytes the gateway takes, on a whole character', () => {
        expect(clipQuestion('a'.repeat(2001))).toHaveLength(2000);
        const clipped = clipQuestion('é'.repeat(1001));
        expect(clipped).toBe('é'.repeat(1000));
        expect(clipQuestion('short')).toBe('short');
    });
});

describe('the context a conversation used', () => {
    it('is the last answered turn, whatever came after it', () => {
        const usage = contextUsageOf([
            turn({ id: 1, end: { kind: 'done', done } }),
            turn({ id: 2, end: { kind: 'cut' } }),
        ]);
        expect(usage).toEqual({
            contextTokens: 524288,
            promptTokens: 700,
            generatedTokens: 120,
            usedTokens: 820,
            leftTokens: 523468,
            droppedTurns: 3,
        });
    });

    it('is nothing before an answer', () => {
        expect(contextUsageOf([turn()])).toBeNull();
    });
});

describe('the conversation a person holds', () => {
    it('builds a turn from the stream and is free again when it ends', async () => {
        const stream = handFed();
        const conversation = new AssistantConversation(backendOf(stream.ask));
        conversation.claim('ana');
        conversation.ask('What can I do?');
        expect(conversation.view().busy).toBe(true);
        await stream.send(passages);
        await stream.send({ event: 'token', data: { text: 'Use [1].' } });
        await stream.send({ event: 'done', data: done });
        await stream.close();
        const view = conversation.view();
        expect(view.busy).toBe(false);
        expect(view.turns).toHaveLength(1);
        expect(view.turns[0]).toMatchObject({
            question: 'What can I do?',
            text: 'Use [1].',
            end: { kind: 'done' },
        });
    });

    it('asks nothing while an answer is being written', async () => {
        const stream = handFed();
        const conversation = new AssistantConversation(backendOf(stream.ask));
        conversation.ask('first');
        conversation.ask('second');
        await stream.close();
        expect(stream.questions).toEqual(['first']);
    });

    it('stops an answer, keeps what arrived, and takes the next question', async () => {
        const stream = handFed();
        const conversation = new AssistantConversation(backendOf(stream.ask));
        conversation.ask('first');
        await stream.send({ event: 'token', data: { text: 'Half' } });
        conversation.stop();
        expect(stream.signals[0]?.aborted).toBe(true);
        expect(conversation.view().turns[0]).toMatchObject({
            text: 'Half',
            end: { kind: 'stopped' },
        });
        expect(conversation.view().busy).toBe(false);
        conversation.ask('second');
        expect(conversation.view().turns).toHaveLength(2);
    });

    it('says an answer was cut when the stream ends without its last event', async () => {
        const stream = handFed();
        const conversation = new AssistantConversation(backendOf(stream.ask));
        conversation.ask('q');
        await stream.send({ event: 'token', data: { text: 'Half' } });
        await stream.close();
        expect(conversation.view().turns[0]?.end).toEqual({ kind: 'cut' });
    });

    it('keeps the words of a stream that failed', async () => {
        const stream = handFed();
        const conversation = new AssistantConversation(backendOf(stream.ask));
        conversation.ask('q');
        await stream.fail('The assistant is answering other questions. Ask again soon.');
        expect(conversation.view().turns[0]?.end).toEqual({
            kind: 'error',
            message: 'The assistant is answering other questions. Ask again soon.',
        });
        expect(conversation.view().busy).toBe(false);
    });

    it('asks again while the server still holds the place of a stopped answer', async () => {
        let asked = 0;
        const conversation = new AssistantConversation(
            backendOf(async function* () {
                asked += 1;
                if (asked < 3) {
                    throw new AssistantRefusal(429, 'stated', 'The assistant is still answering.');
                }
                yield { event: 'token', data: { text: 'Now' } } as const;
                yield { event: 'done', data: done } as const;
            }),
            { firstMs: 1, mostMs: 2, forMs: 1000 },
        );
        conversation.ask('q');
        await new Promise((resolve) => setTimeout(resolve, 50));
        expect(asked).toBe(3);
        expect(conversation.view().turns[0]).toMatchObject({ text: 'Now', end: { kind: 'done' } });
        expect(conversation.view().turns).toHaveLength(1);
    });

    it('states the refusal once the place stayed held for the whole wait', async () => {
        const conversation = new AssistantConversation(
            backendOf(async function* () {
                throw new AssistantRefusal(429, 'stated', 'The assistant is still answering.');
            }),
            { firstMs: 1, mostMs: 2, forMs: 10 },
        );
        conversation.ask('q');
        await new Promise((resolve) => setTimeout(resolve, 80));
        expect(conversation.view().turns[0]?.end).toEqual({
            kind: 'error',
            message: 'The assistant is still answering.',
            refusal: 'stated',
            status: 429,
        });
        expect(conversation.view().busy).toBe(false);
    });

    it('does not ask again for a refusal that is not a held place', async () => {
        let asked = 0;
        const conversation = new AssistantConversation(
            backendOf(async function* () {
                asked += 1;
                throw new AssistantRefusal(503, 'stated', 'Ask again soon.');
            }),
            { firstMs: 1, mostMs: 2, forMs: 1000 },
        );
        conversation.ask('q');
        await new Promise((resolve) => setTimeout(resolve, 30));
        expect(asked).toBe(1);
        expect(conversation.view().turns[0]?.end).toMatchObject({ kind: 'error' });
    });

    it('says a turn waits while the place is held, and no longer once it is free', async () => {
        let asked = 0;
        let release: (() => void) | undefined;
        const conversation = new AssistantConversation(
            backendOf(async function* () {
                asked += 1;
                if (asked === 1) {
                    throw new AssistantRefusal(429, 'stated', 'Still answering.');
                }
                await new Promise<void>((resolve) => {
                    release = resolve;
                });
                yield { event: 'done', data: done } as const;
            }),
            { firstMs: 20, mostMs: 20, forMs: 1000 },
        );
        conversation.ask('q');
        await new Promise((resolve) => setTimeout(resolve, 5));
        expect(conversation.view().turns[0]?.held).toBe(true);
        await new Promise((resolve) => setTimeout(resolve, 40));
        expect(conversation.view().turns[0]?.held).toBe(false);
        release?.();
        await new Promise((resolve) => setTimeout(resolve, 5));
        expect(conversation.view().turns[0]?.end).toMatchObject({ kind: 'done' });
    });

    it('keeps a typed question while the panel is closed, and not for the next person', () => {
        const conversation = new AssistantConversation(backendOf(async function* () {}));
        conversation.claim('ana');
        conversation.setDraft('How do I');
        conversation.setOpen(false);
        conversation.setOpen(true);
        expect(conversation.view().draft).toBe('How do I');
        conversation.claim('rui');
        expect(conversation.view().draft).toBe('');
    });

    it('gives the next person an empty, closed conversation and ends the stream', async () => {
        const stream = handFed();
        const conversation = new AssistantConversation(backendOf(stream.ask));
        conversation.claim('ana');
        conversation.setOpen(true);
        conversation.ask('q');
        await stream.send({ event: 'token', data: { text: 'For Ana' } });
        conversation.claim('rui');
        expect(stream.signals[0]?.aborted).toBe(true);
        expect(conversation.view()).toEqual({
            owner: 'rui',
            open: false,
            busy: false,
            draft: '',
            conversation: null,
            turns: [],
            listing: false,
            listState: 'unread',
            conversations: [],
            listError: null,
        });
        conversation.claim('rui');
        conversation.setOpen(true);
        expect(conversation.view().open).toBe(true);
    });

    it('tells a listener of each change, and no longer once it left', async () => {
        const stream = handFed();
        const conversation = new AssistantConversation(backendOf(stream.ask));
        let told = 0;
        const leave = conversation.subscribe(() => {
            told += 1;
        });
        conversation.setOpen(true);
        expect(told).toBe(1);
        leave();
        conversation.setOpen(false);
        expect(told).toBe(1);
        await stream.close();
    });

    it('opens a conversation at the gateway with the first question and asks the next in it', async () => {
        let made = 0;
        const asked: string[] = [];
        const conversation = new AssistantConversation(
            backendOf(async function* () {}, {
                create: () => Promise.resolve(`c-${++made}`),
                async *ask(id, question) {
                    asked.push(`${id}: ${question}`);
                    yield { event: 'done', data: done } as const;
                },
            }),
        );
        conversation.ask('first');
        await tick(5);
        conversation.ask('second');
        await tick(5);
        expect(asked).toEqual(['c-1: first', 'c-1: second']);
        expect(conversation.view().conversation).toBe('c-1');
        conversation.clear();
        expect(conversation.view().conversation).toBeNull();
        conversation.ask('third');
        await tick(5);
        expect(asked[2]).toBe('c-2: third');
    });

    it('ends the turn with the words of a gateway that opened no conversation', async () => {
        const conversation = new AssistantConversation(
            backendOf(async function* () {}, {
                create: () => Promise.reject(new Error('Sign in to a tenant.')),
            }),
        );
        conversation.ask('q');
        await tick(5);
        expect(conversation.view().turns[0]?.end).toEqual({
            kind: 'error',
            message: 'Sign in to a tenant.',
        });
        expect(conversation.view().busy).toBe(false);
    });

    it('lists the conversations each time the list is shown', async () => {
        let reads = 0;
        const conversation = new AssistantConversation(
            backendOf(async function* () {}, {
                list: () => {
                    reads += 1;
                    return Promise.resolve([stored()]);
                },
            }),
        );
        conversation.setListing(true);
        expect(conversation.view().listState).toBe('reading');
        await tick();
        expect(conversation.view()).toMatchObject({ listing: true, listState: 'read' });
        expect(conversation.view().conversations).toHaveLength(1);
        conversation.setListing(false);
        conversation.setListing(true);
        await tick();
        expect(reads).toBe(2);
    });

    it('restores a stored conversation and asks the next question in it', async () => {
        const asked: string[] = [];
        const conversation = new AssistantConversation(
            backendOf(async function* () {}, {
                read: () => Promise.resolve(stored()),
                async *ask(id) {
                    asked.push(id);
                    yield { event: 'done', data: done } as const;
                },
            }),
        );
        conversation.setListing(true);
        await conversation.open('c-7');
        const view = conversation.view();
        expect(view).toMatchObject({ conversation: 'c-7', listing: false });
        expect(view.turns[0]).toMatchObject({
            question: 'What can I do?',
            text: 'Use [1].',
            thought: 'Roles.',
            end: { kind: 'done', done },
        });
        conversation.ask('and then?');
        await tick(5);
        expect(asked).toEqual(['c-7']);
        expect(conversation.view().turns).toHaveLength(2);
        expect(new Set(conversation.view().turns.map((turn) => turn.id)).size).toBe(2);
    });

    it('keeps the conversation shown and states why another was not opened', async () => {
        const stream = handFed();
        const conversation = new AssistantConversation(backendOf(stream.ask));
        conversation.ask('q');
        await stream.send({ event: 'done', data: done });
        await stream.close();
        await conversation.open('gone');
        expect(conversation.view().listError).toBe('No such conversation.');
        expect(conversation.view().turns).toHaveLength(1);
        expect(conversation.view().conversation).toBe('c-1');
    });

    it('reads again a conversation that another page is still asking in', async () => {
        const streaming = stored();
        const states: StoredConversation[] = [
            { ...streaming, turns: [{ ...streaming.turns[0]!, status: 'streaming', done: null }] },
            streaming,
        ];
        let reads = 0;
        const conversation = new AssistantConversation(
            backendOf(async function* () {}, {
                read: () => Promise.resolve(states[Math.min(reads++, 1)]!),
            }),
            undefined,
            5,
        );
        await conversation.open('c-7');
        expect(conversation.view().turns[0]?.end).toBeNull();
        await tick(30);
        expect(conversation.view().turns[0]?.end).toMatchObject({ kind: 'done' });
        expect(reads).toBe(2);
    });

    it('deletes a conversation, and empties the panel when it was the one shown', async () => {
        const removed: string[] = [];
        const kept = [stored(), stored({ id: 'c-8' })];
        const conversation = new AssistantConversation(
            backendOf(async function* () {}, {
                list: () => Promise.resolve(kept),
                read: () => Promise.resolve(stored()),
                remove: (id) => {
                    removed.push(id);
                    return Promise.resolve();
                },
            }),
        );
        conversation.setListing(true);
        await conversation.open('c-7');
        await conversation.remove('c-8');
        expect(conversation.view().turns).toHaveLength(1);
        await conversation.remove('c-7');
        expect(removed).toEqual(['c-8', 'c-7']);
        expect(conversation.view()).toMatchObject({ conversation: null, turns: [] });
        expect(conversation.view().conversations).toEqual([]);
    });

    it('keeps a conversation the gateway did not delete, and states why', async () => {
        const conversation = new AssistantConversation(
            backendOf(async function* () {}, {
                list: () => Promise.resolve([stored()]),
                remove: () => Promise.reject(new Error('You have no such conversation.')),
            }),
        );
        conversation.setListing(true);
        await tick();
        await conversation.remove('c-7');
        expect(conversation.view().conversations).toHaveLength(1);
        expect(conversation.view().listError).toBe('You have no such conversation.');
    });

    it('drops for the next person a conversation that was still being read', async () => {
        let give: ((value: StoredConversation) => void) | undefined;
        const conversation = new AssistantConversation(
            backendOf(async function* () {}, {
                read: () =>
                    new Promise((resolve) => {
                        give = resolve;
                    }),
            }),
        );
        conversation.claim('ana');
        const opening = conversation.open('c-7');
        conversation.claim('rui');
        give?.(stored());
        await opening;
        expect(conversation.view()).toMatchObject({ owner: 'rui', conversation: null, turns: [] });
    });
});

describe('a stored conversation', () => {
    it('restores each exchange with the end the gateway kept', () => {
        const one = stored().turns[0]!;
        const turns = turnsOf(
            stored({
                turns: [
                    one,
                    { ...one, status: 'failed', done: null, failure: { code: 'x', message: 'm' } },
                    { ...one, status: 'stopped', done: null },
                    { ...one, status: 'cut', done: null },
                    { ...one, status: 'streaming', done: null },
                    { ...one, status: 'done', done: null },
                ],
            }),
            4,
        );
        expect(turns.map((turn) => turn.id)).toEqual([4, 5, 6, 7, 8, 9]);
        expect(turns.map((turn) => turn.end?.kind ?? null)).toEqual([
            'done',
            'failure',
            'stopped',
            'cut',
            null,
            'cut',
        ]);
        expect(turns[0]?.asked).toBe(Date.parse('2026-12-08T10:00:00.000Z'));
        expect(turns[0]?.retrieval).toEqual(passages.data);
    });
});
