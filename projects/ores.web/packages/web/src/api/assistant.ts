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

import { z } from 'zod';
import { request } from './transport.js';

/**
 * The assistant, as the gateway serves it: whether its model server answers,
 * the conversations the signed-in person holds, and one answer as a stream of
 * events.
 *
 * The stream is read with fetch and not with an EventSource, because the
 * question travels in the body of a POST.
 */

const statusSchema = z.object({
    health: z.enum(['ready', 'loading', 'not_running', 'failing']),
    model: z.string(),
    server: z.string(),
    start: z.string(),
    detail: z.string(),
    contextTokens: z.number(),
});

/** The model server's state. An account that does not run the deployment gets no address. */
export type AssistantStatus = z.infer<typeof statusSchema>;

const operationSchema = z.object({
    number: z.number().int(),
    tool: z.string(),
    area: z.string(),
    entity: z.string(),
    summary: z.string(),
    writes: z.boolean(),
});

/** An operation the model was given, under the number an answer cites it by. */
export type GivenOperation = z.infer<typeof operationSchema>;

const passagesSchema = z.object({
    queries: z.array(z.string()),
    retrievalMs: z.number(),
    passages: z.array(operationSchema),
});

export type PassagesEvent = z.infer<typeof passagesSchema>;

const doneSchema = z.object({
    cited: z.array(z.number().int()),
    dropped: z.array(z.number().int()),
    answered: z.boolean(),
    truncated: z.boolean(),
    finishReason: z.string(),
    firstTokenMs: z.number(),
    totalMs: z.number(),
    promptTokens: z.number(),
    generatedTokens: z.number(),
    tokensPerSecond: z.number(),
    contextTokens: z.number(),
    /** The earlier exchanges of the conversation that the model read with the question. */
    historyTurns: z.number().int(),
    /** The answered exchanges that did not fit and that the model did not read. */
    droppedTurns: z.number().int(),
});

export type DoneEvent = z.infer<typeof doneSchema>;

const failureSchema = z.object({ code: z.string(), message: z.string() });

export type FailureEvent = z.infer<typeof failureSchema>;

const textSchema = z.object({ text: z.string() });

const summarySchema = z.object({
    id: z.string(),
    title: z.string(),
    createdAt: z.string(),
    updatedAt: z.string(),
});

/** A conversation as a list names it. */
export type ConversationSummary = z.infer<typeof summarySchema>;

const storedTurnSchema = z.object({
    id: z.string(),
    question: z.string(),
    askedAt: z.string(),
    retrieval: passagesSchema.nullable(),
    answer: z.string(),
    thought: z.string(),
    status: z.enum(['streaming', 'done', 'failed', 'stopped', 'cut']),
    done: doneSchema.nullable(),
    failure: failureSchema.nullable(),
});

/** An exchange as the server keeps it: the events its stream sent, and how it ended. */
export type StoredTurn = z.infer<typeof storedTurnSchema>;

const storedConversationSchema = summarySchema.extend({ turns: z.array(storedTurnSchema) });

export type StoredConversation = z.infer<typeof storedConversationSchema>;

const eventSchema = z.discriminatedUnion('event', [
    z.object({ event: z.literal('passages'), data: passagesSchema }),
    z.object({ event: z.literal('thought'), data: textSchema }),
    z.object({ event: z.literal('token'), data: textSchema }),
    z.object({ event: z.literal('done'), data: doneSchema }),
    z.object({ event: z.literal('failure'), data: failureSchema }),
]);

export type AssistantEvent = z.infer<typeof eventSchema>;

const EVENTS: readonly string[] = ['passages', 'thought', 'token', 'done', 'failure'];

/** The bytes the gateway takes in one question. */
export const QUESTION_BYTES = 2000;

/**
 * Why the assistant did not answer. A refusal the server worded is shown in
 * its words; the other two have no words of the server's, so the panel states
 * them in the reader's language.
 */
export type RefusalKind = 'stated' | 'unstated' | 'unreadable';

export class AssistantRefusal extends Error {
    readonly status: number;
    readonly kind: RefusalKind;

    constructor(status: number, kind: RefusalKind, message: string) {
        super(message);
        this.name = 'AssistantRefusal';
        this.status = status;
        this.kind = kind;
    }
}

function unreadable(): AssistantRefusal {
    return new AssistantRefusal(200, 'unreadable', 'The answer is not in a shape this page reads.');
}

export interface SseFrame {
    readonly event: string;
    readonly data: string;
}

function frameOf(block: string): SseFrame | undefined {
    let event = 'message';
    const data: string[] = [];
    for (const line of block.split('\n')) {
        if (line === '' || line.startsWith(':')) {
            continue;
        }
        const colon = line.indexOf(':');
        const field = colon < 0 ? line : line.slice(0, colon);
        const value = colon < 0 ? '' : line.slice(colon + 1).replace(/^ /, '');
        if (field === 'event') {
            event = value;
        } else if (field === 'data') {
            data.push(value);
        }
    }
    return data.length === 0 ? undefined : { event, data: data.join('\n') };
}

/**
 * Splits text read in arbitrary pieces into server-sent frames. A frame ends
 * at a blank line; lines end in `\n`, `\r\n` or `\r`, so a `\r` that ends a
 * piece waits for the next one in case a `\n` follows it.
 */
export function createFrameReader(): (piece: string) => SseFrame[] {
    let pending = '';
    return (piece) => {
        let text = pending + piece;
        const held = text.endsWith('\r') ? '\r' : '';
        text = text.slice(0, text.length - held.length).replace(/\r\n?/g, '\n');
        const blocks = text.split('\n\n');
        pending = (blocks.pop() ?? '') + held;
        return blocks.map(frameOf).filter((frame) => frame !== undefined);
    };
}

/** The event a frame carries, or nothing for a frame of a name this page does not know. */
export function eventOf(frame: SseFrame): AssistantEvent | undefined {
    if (!EVENTS.includes(frame.event)) {
        return undefined;
    }
    let data: unknown;
    try {
        data = JSON.parse(frame.data);
    } catch {
        throw unreadable();
    }
    const event = eventSchema.safeParse({ event: frame.event, data });
    if (!event.success) {
        throw unreadable();
    }
    return event.data;
}

async function refusalOf(response: Response): Promise<AssistantRefusal> {
    const body: unknown = await response.json().catch(() => undefined);
    const stated = z.object({ message: z.string() }).safeParse(body);
    return stated.success
        ? new AssistantRefusal(response.status, 'stated', stated.data.message)
        : new AssistantRefusal(response.status, 'unstated', `HTTP ${response.status}`);
}

/** Whether the model server answers, and how to start it for an account that may. */
export async function assistantStatus(): Promise<AssistantStatus> {
    return statusSchema.parse(await request('/api/assistant', { method: 'GET' }));
}

const CONVERSATIONS = '/api/assistant/conversations';

function conversationPath(id: string): string {
    return `${CONVERSATIONS}/${encodeURIComponent(id)}`;
}

/** Opens an empty conversation and returns its id. */
export async function createConversation(): Promise<string> {
    const made = z.object({ id: z.string() });
    return made.parse(await request(CONVERSATIONS, { method: 'POST' })).id;
}

/** The person's conversations for the party they act for, the one last asked in first. */
export async function listConversations(): Promise<ConversationSummary[]> {
    const listed = z.object({ conversations: z.array(summarySchema) });
    return listed.parse(await request(CONVERSATIONS, { method: 'GET' })).conversations;
}

export async function readConversation(id: string): Promise<StoredConversation> {
    return storedConversationSchema.parse(await request(conversationPath(id), { method: 'GET' }));
}

export async function deleteConversation(id: string): Promise<void> {
    await request(conversationPath(id), { method: 'DELETE' });
}

/**
 * The events of one answer to a question asked in a conversation, as the model
 * writes it. A refusal is thrown before the first event.
 */
export async function* askAssistant(
    conversation: string,
    question: string,
    signal: AbortSignal,
    fetchImpl: typeof fetch = fetch,
): AsyncGenerator<AssistantEvent> {
    const response = await fetchImpl(`${conversationPath(conversation)}/answer`, {
        method: 'POST',
        credentials: 'same-origin',
        headers: {
            'content-type': 'application/json',
            accept: 'text/event-stream',
            'x-ores-request': '1',
        },
        body: JSON.stringify({ question }),
        signal,
    });
    if (!response.ok) {
        throw await refusalOf(response);
    }
    if (response.body === null) {
        throw unreadable();
    }
    const reader = response.body.pipeThrough(new TextDecoderStream()).getReader();
    const frames = createFrameReader();
    try {
        for (;;) {
            const { done, value } = await reader.read();
            if (done) {
                return;
            }
            for (const frame of frames(value)) {
                const event = eventOf(frame);
                if (event !== undefined) {
                    yield event;
                }
            }
        }
    } finally {
        // A caller that leaves the loop early must not leave the stream open.
        await reader.cancel().catch(() => undefined);
        reader.releaseLock();
    }
}

/** The calls a conversation makes, so a test can stand in for the gateway. */
export interface AssistantBackend {
    readonly ask: (
        conversation: string,
        question: string,
        signal: AbortSignal,
    ) => AsyncIterable<AssistantEvent>;
    readonly create: () => Promise<string>;
    readonly list: () => Promise<ConversationSummary[]>;
    readonly read: (id: string) => Promise<StoredConversation>;
    readonly remove: (id: string) => Promise<void>;
}

export const assistantBackend: AssistantBackend = {
    ask: (conversation, question, signal) => askAssistant(conversation, question, signal),
    create: createConversation,
    list: listConversations,
    read: readConversation,
    remove: deleteConversation,
};
