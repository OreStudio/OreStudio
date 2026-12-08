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
import { AssistantRefusal, type AssistantEvent, type DoneEvent } from '../api/assistant.js';
import {
    answerBlocks,
    AssistantConversation,
    citedOperation,
    clipQuestion,
    contextUsageOf,
    conversationReducer,
    sources,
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
        });
    });

    it('is nothing before an answer', () => {
        expect(contextUsageOf([turn()])).toBeNull();
    });
});

describe('the conversation a person holds', () => {
    it('builds a turn from the stream and is free again when it ends', async () => {
        const stream = handFed();
        const conversation = new AssistantConversation(stream.ask);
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
        const conversation = new AssistantConversation(stream.ask);
        conversation.ask('first');
        conversation.ask('second');
        await stream.close();
        expect(stream.questions).toEqual(['first']);
    });

    it('stops an answer, keeps what arrived, and takes the next question', async () => {
        const stream = handFed();
        const conversation = new AssistantConversation(stream.ask);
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
        const conversation = new AssistantConversation(stream.ask);
        conversation.ask('q');
        await stream.send({ event: 'token', data: { text: 'Half' } });
        await stream.close();
        expect(conversation.view().turns[0]?.end).toEqual({ kind: 'cut' });
    });

    it('keeps the words of a stream that failed', async () => {
        const stream = handFed();
        const conversation = new AssistantConversation(stream.ask);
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
            async function* () {
                asked += 1;
                if (asked < 3) {
                    throw new AssistantRefusal(429, 'stated', 'The assistant is still answering.');
                }
                yield { event: 'token', data: { text: 'Now' } } as const;
                yield { event: 'done', data: done } as const;
            },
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
            async function* () {
                throw new AssistantRefusal(429, 'stated', 'The assistant is still answering.');
            },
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
            async function* () {
                asked += 1;
                throw new AssistantRefusal(503, 'stated', 'Ask again soon.');
            },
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
            async function* () {
                asked += 1;
                if (asked === 1) {
                    throw new AssistantRefusal(429, 'stated', 'Still answering.');
                }
                await new Promise<void>((resolve) => {
                    release = resolve;
                });
                yield { event: 'done', data: done } as const;
            },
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
        const conversation = new AssistantConversation(async function* () {});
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
        const conversation = new AssistantConversation(stream.ask);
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
            turns: [],
        });
        conversation.claim('rui');
        conversation.setOpen(true);
        expect(conversation.view().open).toBe(true);
    });

    it('tells a listener of each change, and no longer once it left', async () => {
        const stream = handFed();
        const conversation = new AssistantConversation(stream.ask);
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
});
